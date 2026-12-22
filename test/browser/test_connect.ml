(* Connecting and closing: bad servers fail connect typed, and a closed or dead transport fails fast. *)

let connect_with_message_cap ~max_message_size chrome =
  Cdp_lwt.Curl_transport.connect ~url:chrome.Cdp_lwt.Chrome.Port_launch.ws_url ~max_message_size ()

(* a reply over the cap fails the call typed and closes the connection *)
let fail_on_capped_reply connection =
  match%lwt Browser_helpers.get_failure (Browser_helpers.call connection Cdp.Browser.Get_version.command) with
  | Cdp_lwt.Curl_transport.Message_too_large 64 -> Lwt.return_unit
  | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)

(* closing after that is a safe no-op: the transport already freed its handle *)
let test_message_over_cap_then_close () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = connect_with_message_cap ~max_message_size:64 chrome in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = fail_on_capped_reply connection in
    Cdp_lwt.Connection.close connection)

(* an idle peer never sends a frame, so close itself must end the transfer *)
let test_close_idle_connection () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url () in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = Cdp_lwt.Connection.close connection in
    Browser_helpers.fail_after ~seconds:5.0 ~hang_message:"close on an idle connection did not resolve closed"
      (Cdp_lwt.Connection.closed connection))

let test_send_after_close () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url () in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = Cdp_lwt.Connection.close connection in
    try%lwt
      let%lwt () = transport.Cdp_lwt.Transport.send "too late" in
      Alcotest.fail "send after close succeeded"
    with Cdp_lwt.Transport.Closed -> Lwt.return_unit)

(* accepts TCP but never answers the handshake *)
let with_silent_server scenario =
  let silent = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt.finalize
    (fun () ->
      let%lwt () = Lwt_unix.bind silent (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
      Lwt_unix.listen silent 8;
      match Lwt_unix.getsockname silent with
      | Unix.ADDR_INET (_loopback, port) -> scenario silent (Printf.sprintf "ws://127.0.0.1:%d/" port)
      | Unix.ADDR_UNIX _impossible -> assert false)
    (fun () -> Lwt_unix.close silent)

(* reads the client's upgrade request, then fails unless the client closes the socket within 1 s *)
let expect_client_closes accepted =
  let buffer = Bytes.create 4096 in
  let rec read_until_end_of_file () =
    match%lwt Lwt_unix.read accepted buffer 0 (Bytes.length buffer) with
    | 0 -> Lwt.return_unit
    | _request_bytes -> read_until_end_of_file ()
    | exception Unix.Unix_error (Unix.ECONNRESET, _function, _argument) -> Lwt.return_unit
  in
  Browser_helpers.fail_after ~seconds:1.0 ~hang_message:"the cancelled connect left its socket open"
    (read_until_end_of_file ())

let expect_cancelled attempt =
  match%lwt Browser_helpers.get_failure attempt with
  | Lwt.Canceled -> Lwt.return_unit
  | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)

let test_silent_server () =
  with_silent_server (fun _silent url ->
    match%lwt Browser_helpers.get_failure (Cdp_lwt.Curl_transport.connect ~url ~connect_timeout:1.0 ()) with
    | Cdp_lwt.Curl_transport.Transport_failure { code = _; message = "no websocket handshake within 1s" } ->
      Lwt.return_unit
    | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure))

let test_cancel_during_handshake () =
  with_silent_server (fun silent url ->
    let attempt = Cdp_lwt.Curl_transport.connect ~url () in
    let%lwt accepted, _client_address = Lwt_unix.accept silent in
    Lwt.finalize
      (fun () ->
        let%lwt () = Lwt_unix.sleep 0.2 in
        Lwt.cancel attempt;
        let%lwt () = expect_cancelled attempt in
        expect_client_closes accepted)
      (fun () -> Lwt_unix.close accepted))

(* the transfer can end before it opens a socket; a socket it did open must close *)
let test_already_cancelled () =
  with_silent_server (fun silent url ->
    let attempt = Cdp_lwt.Curl_transport.connect ~url () in
    Lwt.cancel attempt;
    let%lwt () = expect_cancelled attempt in
    match%lwt Lwt_unix.with_timeout 1.0 (fun () -> Lwt_unix.accept silent) with
    | exception Lwt_unix.Timeout -> Lwt.return_unit
    | accepted, _client_address ->
      Lwt.finalize (fun () -> expect_client_closes accepted) (fun () -> Lwt_unix.close accepted))

(* nothing listens on port 1 *)
let test_dead_address () =
  match%lwt Browser_helpers.get_failure (Cdp_lwt.Curl_transport.connect ~url:"ws://127.0.0.1:1/" ()) with
  | Cdp_lwt.Curl_transport.Transport_failure _refused -> Lwt.return_unit
  | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)

(* Chrome's own /json/version answers 200 instead of accepting the upgrade *)
let test_refused_upgrade () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let version_url = "ws://" ^ Browser_helpers.get_devtools_authority chrome ^ "/json/version" in
    match%lwt Browser_helpers.get_failure (Cdp_lwt.Curl_transport.connect ~url:version_url ()) with
    | Cdp_lwt.Curl_transport.Transport_failure _not_an_upgrade -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure))

let () =
  Lwt_main.run
    (Alcotest_lwt.run "browser connect"
       [
         ( "connect",
           [
             Browser_helpers.define_test "a silent tcp server fails connect typed within the deadline"
               test_silent_server;
             Browser_helpers.define_test
               "a connect cancelled during the handshake fails with Lwt.Canceled and closes its socket"
               test_cancel_during_handshake;
             Browser_helpers.define_test "a connect cancelled at once fails with Lwt.Canceled and leaves no socket open"
               test_already_cancelled;
             Browser_helpers.define_test "connect to a dead address fails typed" test_dead_address;
             Browser_helpers.define_test "a refused websocket upgrade fails connect typed" test_refused_upgrade;
           ] );
         ( "close",
           [
             Browser_helpers.define_test "a message over max_message_size fails typed, and close after it is a no-op"
               test_message_over_cap_then_close;
             Browser_helpers.define_test "close on an idle connection resolves closed" test_close_idle_connection;
             Browser_helpers.define_test "send after close fails fast with Transport.Closed" test_send_after_close;
           ] );
       ])
