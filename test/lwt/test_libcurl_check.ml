(* libcurl check tests on made-up version records, never on the libcurl this program loaded. *)

open Cdp_lwt.Curl_transport.For_testing

(* the loaded libcurl's version_info with another version, number and protocols, e.g. 7.88.1 without "ws" *)
let make_version_info ~version ~number ~protocols = { (Curl.version_info ()) with version; number; protocols }

let record_8_13_0_with_ws = make_version_info ~version:"8.13.0" ~number:(8, 13, 0) ~protocols:[ "http"; "ws" ]
let record_8_14_1_with_ws = make_version_info ~version:"8.14.1" ~number:(8, 14, 1) ~protocols:[ "http"; "ws" ]
let record_8_12_1_with_ws = make_version_info ~version:"8.12.1" ~number:(8, 12, 1) ~protocols:[ "http"; "ws" ]
let record_8_14_1_without_ws = make_version_info ~version:"8.14.1" ~number:(8, 14, 1) ~protocols:[ "http"; "https" ]
let record_7_88_1_without_ws = make_version_info ~version:"7.88.1" ~number:(7, 88, 1) ~protocols:[ "http"; "https" ]

let get_check_failure record =
  match check_libcurl record with
  | exception failure -> failure
  | () -> Alcotest.fail "check_libcurl returned ()"

let assert_unsupported_libcurl ~version ~has_websockets failure =
  match failure with
  | Cdp_lwt.Curl_transport.Unsupported_libcurl { version = raised_version; has_websockets = raised_has_websockets } ->
    Alcotest.check Alcotest.string "version" version raised_version;
    Alcotest.check Alcotest.bool "has_websockets" has_websockets raised_has_websockets
  | other_exception -> other_exception |> Printexc.to_string |> Alcotest.fail

let test_8_13_0_with_ws () = check_libcurl record_8_13_0_with_ws
let test_8_14_1_with_ws () = check_libcurl record_8_14_1_with_ws

let test_8_12_1_with_ws () =
  record_8_12_1_with_ws |> get_check_failure |> assert_unsupported_libcurl ~version:"8.12.1" ~has_websockets:true

let test_8_14_1_without_ws () =
  record_8_14_1_without_ws |> get_check_failure |> assert_unsupported_libcurl ~version:"8.14.1" ~has_websockets:false

let test_7_88_1_without_ws () =
  record_7_88_1_without_ws |> get_check_failure |> assert_unsupported_libcurl ~version:"7.88.1" ~has_websockets:false

(* every failing record, each raising inside the call to check_libcurl *)
let test_check_raises_during_the_call () =
  test_8_12_1_with_ws ();
  test_8_14_1_without_ws ();
  test_7_88_1_without_ws ()

(* the promise has already failed when the call returns; nothing listens on port 9 *)
let test_connect_after_check_fails_at_once () =
  let connecting =
    connect_after_check ~check:(fun () -> check_libcurl record_7_88_1_without_ws) ~url:"ws://127.0.0.1:9/" ()
  in
  match Lwt.state connecting with
  | Lwt.Sleep -> Alcotest.fail "the promise is still pending"
  | Lwt.Return (_ : Cdp_lwt.Transport.t) -> Alcotest.fail "the promise connected"
  | Lwt.Fail failure -> assert_unsupported_libcurl ~version:"7.88.1" ~has_websockets:false failure

let test_7_88_1_message () =
  Alcotest.check Alcotest.string "message"
    "Cdp_lwt.Curl_transport.Unsupported_libcurl: cdp-lwt needs libcurl 8.13.0 or newer, built with WebSockets. The \
     loaded libcurl is 7.88.1, without WebSockets."
    (record_7_88_1_without_ws |> get_check_failure |> Printexc.to_string)

let test_8_12_1_message () =
  Alcotest.check Alcotest.string "message"
    "Cdp_lwt.Curl_transport.Unsupported_libcurl: cdp-lwt needs libcurl 8.13.0 or newer, built with WebSockets. The \
     loaded libcurl is 8.12.1, with WebSockets."
    (record_8_12_1_with_ws |> get_check_failure |> Printexc.to_string)

let () =
  Alcotest.run "cdp-lwt libcurl check"
    [
      ( "libcurl check",
        [
          Alcotest.test_case "8.13.0 with ws passes" `Quick test_8_13_0_with_ws;
          Alcotest.test_case "8.14.1 with ws passes" `Quick test_8_14_1_with_ws;
          Alcotest.test_case "8.12.1 with ws raises" `Quick test_8_12_1_with_ws;
          Alcotest.test_case "8.14.1 without ws raises" `Quick test_8_14_1_without_ws;
          Alcotest.test_case "7.88.1 without ws raises" `Quick test_7_88_1_without_ws;
          Alcotest.test_case "the check raises during the call" `Quick test_check_raises_during_the_call;
          Alcotest.test_case "connect_after_check fails at once" `Quick test_connect_after_check_fails_at_once;
          Alcotest.test_case "7.88.1 message" `Quick test_7_88_1_message;
          Alcotest.test_case "8.12.1 message" `Quick test_8_12_1_message;
        ] );
    ]
