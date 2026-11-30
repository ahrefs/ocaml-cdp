(* Connecting and closing: bad servers fail connect typed, and a closed or dead transport fails fast. *)

let connect_with_message_cap ~max_message_size chrome =
  Cdp_lwt.Curl_transport.connect ~url:chrome.Cdp_lwt.Chrome.ws_url ~max_message_size ()

(* a reply over the cap fails the call typed and closes the connection *)
let fail_on_capped_reply connection =
  match%lwt Browser_helpers.get_failure (Browser_helpers.call connection Cdp.Browser.Get_version.command) with
  | Cdp_lwt.Curl_transport.Message_too_large 64 -> Lwt.return_unit
  | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)

(* closing after that is a safe no-op: the transport already freed its handle *)
let test_message_over_cap_then_close () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let%lwt transport = connect_with_message_cap ~max_message_size:64 chrome in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = fail_on_capped_reply connection in
    Cdp_lwt.Connection.close connection)

(* an idle peer never sends a frame, so close itself must end the transfer *)
let test_close_idle_connection () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url () in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = Cdp_lwt.Connection.close connection in
    Browser_helpers.fail_after ~seconds:5.0 ~hang_message:"close on an idle connection did not resolve closed"
      (Cdp_lwt.Connection.closed connection))

let test_send_after_close () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url () in
    let connection = Cdp_lwt.Connection.create transport in
    let%lwt () = Cdp_lwt.Connection.close connection in
    try%lwt
      let%lwt () = transport.Cdp_lwt.Transport.send "too late" in
      Alcotest.fail "send after close succeeded"
    with Cdp_lwt.Transport.Closed -> Lwt.return_unit)

(* accepts TCP but never answers the handshake *)
let test_silent_server () =
  let silent = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind silent (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen silent 8;
  let silent_port =
    match Unix.getsockname silent with
    | Unix.ADDR_INET (_loopback, port) -> port
    | Unix.ADDR_UNIX _impossible -> assert false
  in
  Lwt.finalize
    (fun () ->
      match%lwt
        Browser_helpers.get_failure
          (Cdp_lwt.Curl_transport.connect
             ~url:(Printf.sprintf "ws://127.0.0.1:%d/" silent_port)
             ~connect_timeout:1.0 ())
      with
      | Cdp_lwt.Curl_transport.Transport_failure { code = _; message = "no websocket handshake within 1s" } ->
        Lwt.return_unit
      | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure))
    (fun () ->
      Unix.close silent;
      Lwt.return_unit)

(* nothing listens on port 1 *)
let test_dead_address () =
  match%lwt Browser_helpers.get_failure (Cdp_lwt.Curl_transport.connect ~url:"ws://127.0.0.1:1/" ()) with
  | Cdp_lwt.Curl_transport.Transport_failure _refused -> Lwt.return_unit
  | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)

(* Chrome's own /json/version answers 200 instead of accepting the upgrade *)
let test_refused_upgrade () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let authority_end =
      match String.index_from_opt chrome.ws_url (String.length "ws://") '/' with
      | Some slash -> slash
      | None -> String.length chrome.ws_url
    in
    let version_url = String.sub chrome.ws_url 0 authority_end ^ "/json/version" in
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
