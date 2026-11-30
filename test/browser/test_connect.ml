(* Connecting and closing: bad servers fail connect typed, and a closed or dead transport fails fast. *)

let connect_with_message_cap ~max_message_size chrome =
  Cdp_lwt.Curl_transport.connect ~url:chrome.Cdp_lwt.Chrome.ws_url ~max_message_size ()

(* a reply over the cap fails the call typed and closes the connection *)
let fail_on_capped_reply connection =
  try%lwt
    let%lwt (_version : Cdp.Browser.Get_version.result) =
      Cdp_lwt.Connection.call connection ~timeout:Browser_helpers.call_timeout Cdp.Browser.Get_version.command
    in
    Alcotest.fail "the capped reply was delivered"
  with Cdp_lwt.Curl_transport.Message_too_large 64 -> Lwt.return_unit

let test_message_over_cap () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let%lwt transport = connect_with_message_cap ~max_message_size:64 chrome in
    let connection = Cdp_lwt.Connection.create transport in
    fail_on_capped_reply connection)

(* the transport already freed its handle *)
let test_close_after_transport_death () =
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
    Lwt.pick
      [
        Cdp_lwt.Connection.closed connection;
        (let%lwt () = Lwt_unix.sleep 5.0 in
         Alcotest.fail "close on an idle connection did not resolve closed");
      ])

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
      try%lwt
        let%lwt (_transport : Cdp_lwt.Transport.t) =
          Cdp_lwt.Curl_transport.connect ~url:(Printf.sprintf "ws://127.0.0.1:%d/" silent_port) ~connect_timeout:1.0 ()
        in
        Alcotest.fail "connect succeeded"
      with Cdp_lwt.Curl_transport.Transport_failure { code = _; message = "no websocket handshake within 1s" } ->
        Lwt.return_unit)
    (fun () ->
      Unix.close silent;
      Lwt.return_unit)

(* nothing listens on port 1 *)
let test_dead_address () =
  try%lwt
    let%lwt (_transport : Cdp_lwt.Transport.t) = Cdp_lwt.Curl_transport.connect ~url:"ws://127.0.0.1:1/" () in
    Alcotest.fail "connect succeeded"
  with Cdp_lwt.Curl_transport.Transport_failure _refused -> Lwt.return_unit

(* Chrome's own /json/version answers 200 instead of accepting the upgrade *)
let test_refused_upgrade () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let authority_end =
      match String.index_from_opt chrome.ws_url (String.length "ws://") '/' with
      | Some slash -> slash
      | None -> String.length chrome.ws_url
    in
    let version_url = String.sub chrome.ws_url 0 authority_end ^ "/json/version" in
    try%lwt
      let%lwt (_transport : Cdp_lwt.Transport.t) = Cdp_lwt.Curl_transport.connect ~url:version_url () in
      Alcotest.fail "connect succeeded"
    with Cdp_lwt.Curl_transport.Transport_failure _not_an_upgrade -> Lwt.return_unit)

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
             Browser_helpers.define_test "a message over max_message_size fails typed" test_message_over_cap;
             Browser_helpers.define_test "close after transport death is a safe no-op" test_close_after_transport_death;
             Browser_helpers.define_test "close on an idle connection resolves closed" test_close_idle_connection;
             Browser_helpers.define_test "send after close fails fast with Transport.Closed" test_send_after_close;
           ] );
       ])
