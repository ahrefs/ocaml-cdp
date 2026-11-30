(* Every kind of protocol exchange on a live Chrome, plus the payloads that once broke them: multi-megabyte messages,
   half an emoji, integers past 63 bits. *)

let call = Browser_helpers.call
let with_connection = Browser_helpers.with_connection
let open_page = Browser_helpers.open_page

let evaluate connection ~session expression =
  call connection ~session (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression ()))

let test_no_params_command () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt version = call connection Cdp.Browser.Get_version.command in
    Alcotest.(check bool) "product is named" true (String.length version.product > 0);
    Lwt.return_unit)

let test_zero_return_command () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    call connection ~session (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ())))

(* subscribe first, then trigger *)
let test_navigate_and_wait_for_load () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt () = call connection ~session (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ())) in
    let loaded = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let%lwt (_navigated : Cdp.Page.Navigate.result) =
      call connection ~session
        (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url:Browser_helpers.page_url ()))
    in
    let%lwt fired = loaded in
    Alcotest.(check bool) "timestamp is set" true (Cdp.Network.Monotonic_time.to_float fired.timestamp > 0.0);
    Lwt.return_unit)

let test_params_and_typed_result () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt evaluated = evaluate connection ~session "'smo' + 'ke'" in
    match evaluated.result.value with
    | Some (`String "smoke") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the string smoke")

(* far larger than one socket write: a dropped piece would hang this call *)
let test_big_command () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let big_length = (3 * 1024 * 1024) + 12345 in
    let%lwt measured = evaluate connection ~session (Printf.sprintf "%S.length" (String.make big_length 'a')) in
    match measured.result.value with
    | Some (`Int reported_length) ->
      Alcotest.(check int) "length" big_length reported_length;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected an int")

(* arrives in dozens of socket chunks and must fit the default message cap *)
let test_big_response () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let incoming_length = (3 * 1024 * 1024) + 54321 in
    let%lwt returned = evaluate connection ~session (Printf.sprintf "'x'.repeat(%d)" incoming_length) in
    match returned.result.value with
    | Some (`String text) ->
      Alcotest.(check int) "length" incoming_length (String.length text);
      Alcotest.(check bool) "only x" true (String.for_all (fun character -> character = 'x') text);
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected a string")

(* a rejected cookie fails the call; the deprecated [success] field is always true *)
let test_cookie_roundtrip () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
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
let test_stderr_flood () =
  with_connection ~extra_args:[ "--enable-logging=stderr" ] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt logged =
      evaluate connection ~session "for (let i = 0; i < 4000; i++) console.log('drain'.repeat(30)); 'still alive'"
    in
    match logged.result.value with
    | Some (`String "still alive") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the string still alive")

(* JavaScript can split a two-unit character; Chrome sends the lone half as an unpaired \uXXXX escape *)
let test_high_half_of_emoji () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt half_emoji = evaluate connection ~session "'\240\159\152\128'.substring(0, 1)" in
    match half_emoji.result.value with
    | Some (`String "\239\191\189") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected the replacement character")

(* a lone low half parses without error, so it is repaired before parsing *)
let test_low_half_of_emoji () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt low_half = evaluate connection ~session "'\240\159\152\128'.substring(1, 2)" in
    match low_half.result.value with
    | Some (`String repaired_value) ->
      Alcotest.(check bool) "valid utf-8" true (String.is_valid_utf_8 repaired_value);
      Alcotest.(check string) "replacement character" "\239\191\189" repaired_value;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected a string")

let test_integer_past_63_bits () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let%lwt huge_number = evaluate connection ~session "2**62" in
    match huge_number.result.value with
    | Some (`Float value) ->
      Alcotest.(check (float 0.)) "value" (2. ** 62.) value;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected a float")

(* the send mutex keeps two big frames whole *)
let test_two_concurrent_big_sends () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { session; target_id = _ } = open_page connection in
    let big_length = 2 * 1024 * 1024 in
    let measure_big_string label =
      evaluate connection ~session (Printf.sprintf "%S.length" (String.make big_length label))
    in
    let%lwt first_big, second_big = Lwt.both (measure_big_string 'a') (measure_big_string 'b') in
    match first_big.result.value, second_big.result.value with
    | Some (`Int first_length), Some (`Int second_length) ->
      Alcotest.(check int) "first length" big_length first_length;
      Alcotest.(check int) "second length" big_length second_length;
      Lwt.return_unit
    | _unexpected -> Alcotest.fail "expected two ints")

let () =
  Lwt_main.run
    (Alcotest_lwt.run "browser calls"
       [
         ( "calls",
           [
             Browser_helpers.define_test "no-params command with typed result" test_no_params_command;
             Browser_helpers.define_test "zero-return command through a session" test_zero_return_command;
             Browser_helpers.define_test "navigate and wait for the load event" test_navigate_and_wait_for_load;
             Browser_helpers.define_test "params and typed result" test_params_and_typed_result;
             Browser_helpers.define_test "cookie written and read back typed" test_cookie_roundtrip;
           ] );
         ( "payloads",
           [
             Browser_helpers.define_test "a multi-megabyte command round-trips" test_big_command;
             Browser_helpers.define_test "a multi-megabyte response reassembles" test_big_response;
             Browser_helpers.define_test "two concurrent multi-megabyte sends stay whole" test_two_concurrent_big_sends;
             Browser_helpers.define_test "chrome survives flooding its own stderr mid-call" test_stderr_flood;
             Browser_helpers.define_test "the high half of an emoji is repaired" test_high_half_of_emoji;
             Browser_helpers.define_test "the low half of an emoji is repaired" test_low_half_of_emoji;
             Browser_helpers.define_test "an integer past 63 bits arrives as a float" test_integer_past_63_bits;
           ] );
       ])
