(* Every kind of protocol exchange on a live Chrome, plus the payloads that once broke them: multi-megabyte messages,
   half an emoji, integers past 63 bits. Each case runs once over a pipe launch and once over a port launch. *)

let call = Browser_helpers.call
let with_connection = Browser_helpers.with_connection
let with_page = Browser_helpers.with_page
let evaluate = Browser_helpers.evaluate

let test_no_params_command ~transport_kind () =
  with_connection ~transport_kind ~extra_args:[] (fun connection ->
    let%lwt version = call connection Cdp.Browser.Get_version.command in
    Alcotest.(check bool) "product is named" true (String.length version.product > 0);
    Lwt.return_unit)

let test_zero_return_command ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    call connection ~session (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ())))

(* subscribe first, then trigger *)
let test_navigate_and_wait_for_load ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt fired = Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url in
    Alcotest.(check bool) "timestamp is set" true (Cdp.Network.Monotonic_time.to_float fired.timestamp > 0.0);
    let%lwt title = evaluate connection ~session ~await_promise:false "document.title" in
    match title.result.value with
    | Some (`String "smoke") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "the load event came from another page")

let test_params_and_typed_result ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt evaluated = evaluate connection ~session ~await_promise:false "'smo' + 'ke'" in
    match evaluated.result.value with
    | Some (`String "smoke") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the string smoke")

(* far larger than one write: a dropped piece would hang this call *)
let test_big_command ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let big_length = (3 * 1024 * 1024) + 12345 in
    let%lwt measured =
      evaluate connection ~session ~await_promise:false (Printf.sprintf "%S.length" (String.make big_length 'a'))
    in
    match measured.result.value with
    | Some (`Int reported_length) ->
      Alcotest.(check int) "length" big_length reported_length;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected an int")

(* evaluates 'x'.repeat(incoming_length) and checks the string that comes back *)
let check_repeated_x connection ~session ~incoming_length =
  let%lwt returned =
    evaluate connection ~session ~await_promise:false (Printf.sprintf "'x'.repeat(%d)" incoming_length)
  in
  match returned.result.value with
  | Some (`String text) ->
    Alcotest.(check int) "length" incoming_length (String.length text);
    Alcotest.(check bool) "only x" true (String.for_all (fun character -> character = 'x') text);
    Lwt.return_unit
  | _unexpected -> Alcotest.fail "expected a string"

(* arrives in dozens of chunks and must fit the default message cap *)
let test_big_response ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    check_repeated_x connection ~session ~incoming_length:((3 * 1024 * 1024) + 54321))

(* 64 MiB in one message, then a small call on the same session must still get its reply *)
let test_huge_response ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt () = check_repeated_x connection ~session ~incoming_length:(64 * 1024 * 1024) in
    let%lwt summed = evaluate connection ~session ~await_promise:false "1 + 2" in
    match summed.result.value with
    | Some (`Int 3) -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the int 3")

(* a rejected cookie fails the call; the deprecated [success] field is always true *)
let test_cookie_roundtrip ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt (_cookie_set : Cdp.Network.Set_cookie.result) =
      call connection ~session
        (Cdp.Network.Set_cookie.command
           (Cdp.Network.Set_cookie.make_params ~name:"cdp_smoke" ~value:"42" ~url:"https://example.com/" ()))
    in
    let%lwt cookies =
      call connection ~session
        (Cdp.Network.Get_cookies.command (Cdp.Network.Get_cookies.make_params ~urls:[ "https://example.com/" ] ()))
    in
    let smoke_cookie = List.find (fun (cookie : Cdp.Network.cookie) -> cookie.name = "cdp_smoke") cookies.cookies in
    Alcotest.(check string) "value" "42" smoke_cookie.value;
    Lwt.return_unit)

(* a pipe holds ~64KB; without draining, Chrome blocks on its own logging and the reply never comes *)
let test_stderr_flood ~transport_kind () =
  with_page ~transport_kind ~extra_args:[ "--enable-logging=stderr" ] (fun connection { session; target_id = _ } ->
    let%lwt logged =
      evaluate connection ~session ~await_promise:false
        "for (let i = 0; i < 4000; i++) console.log('drain'.repeat(30)); 'still alive'"
    in
    match logged.result.value with
    | Some (`String "still alive") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the string still alive")

(* JavaScript can split a two-unit character; Chrome sends the lone half as an unpaired \uXXXX escape *)
let test_high_half_of_emoji ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt half_emoji = evaluate connection ~session ~await_promise:false "'\240\159\152\128'.substring(0, 1)" in
    match half_emoji.result.value with
    | Some (`String "\239\191\189") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the replacement character")

(* a lone low half parses without error, so it is repaired before parsing *)
let test_low_half_of_emoji ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt low_half = evaluate connection ~session ~await_promise:false "'\240\159\152\128'.substring(1, 2)" in
    match low_half.result.value with
    | Some (`String repaired_value) ->
      Alcotest.(check bool) "valid utf-8" true (String.is_valid_utf_8 repaired_value);
      Alcotest.(check string) "replacement character" "\239\191\189" repaired_value;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected a string")

let test_integer_past_63_bits ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt huge_number = evaluate connection ~session ~await_promise:false "2**62" in
    match huge_number.result.value with
    | Some (`Float value) ->
      Alcotest.(check (float 0.)) "value" (2. ** 62.) value;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected a float")

(* the send lock keeps two big messages whole *)
let test_two_concurrent_big_sends ~transport_kind () =
  with_page ~transport_kind ~extra_args:[] (fun connection { session; target_id = _ } ->
    let big_length = 2 * 1024 * 1024 in
    let measure_big_string label =
      evaluate connection ~session ~await_promise:false (Printf.sprintf "%S.length" (String.make big_length label))
    in
    let%lwt first_big, second_big = Lwt.both (measure_big_string 'a') (measure_big_string 'b') in
    match first_big.result.value, second_big.result.value with
    | Some (`Int first_length), Some (`Int second_length) ->
      Alcotest.(check int) "first length" big_length first_length;
      Alcotest.(check int) "second length" big_length second_length;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected two ints")

let list_cases ~transport_kind =
  [
    Browser_helpers.define_test "no-params command with typed result" (test_no_params_command ~transport_kind);
    Browser_helpers.define_test "zero-return command through a session" (test_zero_return_command ~transport_kind);
    Browser_helpers.define_test "navigate and wait for the load event" (test_navigate_and_wait_for_load ~transport_kind);
    Browser_helpers.define_test "params and typed result" (test_params_and_typed_result ~transport_kind);
    Browser_helpers.define_test "cookie written and read back typed" (test_cookie_roundtrip ~transport_kind);
    Browser_helpers.define_test "a multi-megabyte command round-trips" (test_big_command ~transport_kind);
    Browser_helpers.define_test "a multi-megabyte response reassembles" (test_big_response ~transport_kind);
    Browser_helpers.define_test "a 64 MiB response arrives whole, and the connection works after it"
      (test_huge_response ~transport_kind);
    Browser_helpers.define_test "two concurrent multi-megabyte sends stay whole"
      (test_two_concurrent_big_sends ~transport_kind);
    Browser_helpers.define_test "chrome survives flooding its own stderr mid-call" (test_stderr_flood ~transport_kind);
    Browser_helpers.define_test "the high half of an emoji is repaired" (test_high_half_of_emoji ~transport_kind);
    Browser_helpers.define_test "the low half of an emoji is repaired" (test_low_half_of_emoji ~transport_kind);
    Browser_helpers.define_test "an integer past 63 bits arrives as a float" (test_integer_past_63_bits ~transport_kind);
  ]

let () =
  Lwt_main.run
    (Alcotest_lwt.run "browser calls"
       [
         "calls over the pipe", list_cases ~transport_kind:Pipe;
         "calls over the port", list_cases ~transport_kind:Websocket;
       ])
