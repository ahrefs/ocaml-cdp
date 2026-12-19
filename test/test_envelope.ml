(* Unit tests for the CDP wire envelope: request encoding and incoming
   message classification. *)

let pass name = Printf.printf "PASS %s\n" name

let () =
  let json = Cdp.Envelope.request ~id:7 ~name:"Page.enable" ~params:None () in
  assert (json = `Assoc [ "id", `Int 7; "method", `String "Page.enable" ]);
  let json =
    Cdp.Envelope.request ~id:8 ~session:"SESSION1" ~name:"Page.navigate"
      ~params:(Some (`Assoc [ "url", `String "https://example.com" ]))
      ()
  in
  assert (
    json
    = `Assoc
        [
          "id", `Int 8;
          "method", `String "Page.navigate";
          "params", `Assoc [ "url", `String "https://example.com" ];
          "sessionId", `String "SESSION1";
        ]);
  pass "request encoding, with and without params and session"

let () =
  let params = Cdp.Network.Get_response_body.make_params ~request_id:(Cdp.Network.Request_id.of_string "R1") in
  let command = Cdp.Network.Get_response_body.command params in
  let json = Cdp.Envelope.build_request ~id:9 ~session:"SESSION1" command in
  assert (
    Yojson.Basic.to_string json
    = {|{"id":9,"method":"Network.getResponseBody","params":{"requestId":"R1"},"sessionId":"SESSION1"}|});
  let bare = Cdp.Envelope.build_request ~id:10 Cdp.Runtime.Enable.command in
  assert (Yojson.Basic.to_string bare = {|{"id":10,"method":"Runtime.enable"}|});
  pass "build_request takes a typed command apart"

let () =
  (match Cdp.Envelope.parse (Yojson.Basic.from_string {|{"id":7,"result":{"ok":true}}|}) with
  | Ok (Response { id = 7; outcome = Ok (`Assoc [ ("ok", `Bool true) ]); session = None }) -> ()
  | _unexpected -> assert false);
  (match Cdp.Envelope.parse (Yojson.Basic.from_string {|{"id":0,"result":{},"sessionId":"S9"}|}) with
  | Ok (Response { id = 0; outcome = Ok (`Assoc []); session = Some "S9" }) -> ()
  | _unexpected -> assert false);
  (match Cdp.Envelope.parse (Yojson.Basic.from_string {|{"id":3}|}) with
  | Ok (Response { id = 3; outcome = Ok `Null; session = None }) -> ()
  | _unexpected -> assert false);
  pass "responses: result, id zero, session carried, missing result is Null"

let () =
  (match Cdp.Envelope.parse (Yojson.Basic.from_string {|{"id":9,"error":{"code":-32000,"message":"boom"}}|}) with
  | Ok (Response { id = 9; outcome = Error { code = -32000; message = "boom"; data = None }; session = None }) -> ()
  | _unexpected -> assert false);
  (match
     Cdp.Envelope.parse
       (Yojson.Basic.from_string {|{"id":10,"error":{"code":-32000.0,"message":"boom","data":{"why":"y"}}}|})
   with
  | Ok (Response { id = 10; outcome = Error { code = -32000; data = Some (`Assoc [ ("why", `String "y") ]); _ }; _ }) ->
    ()
  | _unexpected -> assert false);
  pass "response errors: plain, and float code with a data payload"

let () =
  (match
     Cdp.Envelope.parse
       (Yojson.Basic.from_string {|{"method":"Page.loadEventFired","params":{"timestamp":1.5},"sessionId":"S1"}|})
   with
  | Ok (Event { name = "Page.loadEventFired"; params = `Assoc [ ("timestamp", `Float 1.5) ]; session = Some "S1" }) ->
    ()
  | _unexpected -> assert false);
  (match Cdp.Envelope.parse (Yojson.Basic.from_string {|{"method":"Target.ping"}|}) with
  | Ok (Event { name = "Target.ping"; params = `Null; session = None }) -> ()
  | _unexpected -> assert false);
  pass "events, with and without params and session"

let () =
  let is_error raw =
    match Cdp.Envelope.parse (Yojson.Basic.from_string raw) with
    | Error _reason -> true
    | Ok _classified -> false
  in
  assert (is_error {|"just a string"|});
  assert (is_error {|{"neither":"nor"}|});
  assert (is_error {|{"id":1,"method":"Page.enable"}|});
  pass "garbage and malformed messages are rejected, not raised"

let () =
  (match Cdp.Envelope.parse_string {|{"method":"Demo.ping","params":{"title":"\ud83d half"}}|} with
  | Ok (Event { name = "Demo.ping"; params = `Assoc [ ("title", `String title) ]; session = None }) ->
    assert (String.equal title "\u{FFFD} half")
  | _other -> failwith "half an emoji must arrive as the replacement character");
  pass "parse_string repairs half an emoji before parsing"

let () =
  (match Cdp.Envelope.parse_string {|{"id":1,"result":{"size":9223372036854775808}}|} with
  | Ok (Response { id = 1; outcome = Ok (`Assoc [ ("size", `Float size) ]); session = None }) ->
    assert (Float.equal size 9223372036854775808.)
  | _other -> failwith "an integer past 63 bits must arrive as a float");
  pass "parse_string turns an integer past 63 bits into a float"

let () =
  (match Cdp.Envelope.parse_string "not json" with
  | Error _not_json -> ()
  | Ok _message -> failwith "text that is not JSON must be an Error");
  (match Cdp.Envelope.parse_string "{}" with
  | Error _not_a_message -> ()
  | Ok _message -> failwith "{} is JSON but not a CDP message");
  pass "parse_string refuses text that is not JSON, and JSON that is not a message"

let () =
  (match Cdp.Envelope.parse_string "1e400" with
  | Error _not_a_message -> ()
  | Ok _message -> failwith "a bare infinite number is not a message");
  (match Cdp.Envelope.parse_string {|{"id":1e400}|} with
  | Error _not_a_message -> ()
  | Ok _message -> failwith "an infinite id is not a message");
  pass "parse_string returns an Error, never raises, when the message holds infinity"

let () =
  let expect_malformed ~raw ~raw_error =
    match Cdp.Envelope.parse_string raw with
    | Ok (Malformed_response { id = 1; session = None; reason = _; raw_error = actual_raw_error }) ->
      assert (Cdp.Json.equal actual_raw_error raw_error)
    | _other -> failwith ("a reply to call 1 with a broken error must be a Malformed_response: " ^ raw)
  in
  expect_malformed ~raw:{|{"id":1,"error":"not an object"}|} ~raw_error:(`String "not an object");
  expect_malformed ~raw:{|{"id":1,"error":{"code":-32000}}|} ~raw_error:(`Assoc [ "code", `Int (-32000) ]);
  expect_malformed ~raw:{|{"id":1,"error":{"code":-32000.5,"message":"x"}}|}
    ~raw_error:(`Assoc [ "code", `Float (-32000.5); "message", `String "x" ]);
  pass "a reply with a broken error is a Malformed_response for its call, not dropped"

let () =
  let is_deeper_than_2 raw =
    match Cdp_json.scan_before_parsing ~depth_limit:2 raw with
    | Too_deep -> true
    | Fits { has_lone_surrogate = _; longest_string = _ } -> false
  in
  assert (not (is_deeper_than_2 {|[[1]]|}));
  assert (is_deeper_than_2 {|[[[1]]]|});
  assert (is_deeper_than_2 {|{"a":{"b":[1]}}|});
  assert (not (is_deeper_than_2 {|["[[[["]|}));
  assert (not (is_deeper_than_2 {|["\"[[[["]|}));
  assert (not (is_deeper_than_2 "/* [[[ */ []"));
  assert (is_deeper_than_2 {|/* " */ [[[1]]]|});
  assert (is_deeper_than_2 "// \"\n[[[1]]]");
  assert (is_deeper_than_2 "/* ]]] */ [[[1]]]");
  pass "the nesting scan counts brackets only outside strings and comments"

let () =
  let has_lone_surrogate raw =
    match Cdp_json.scan_before_parsing ~depth_limit:10 raw with
    | Too_deep -> failwith "these texts are shallow"
    | Fits { has_lone_surrogate; longest_string = _ } -> has_lone_surrogate
  in
  assert (has_lone_surrogate {|["\ud83d"]|});
  assert (has_lone_surrogate {|["ok","\uDC00"]|});
  assert (has_lone_surrogate {|["\ude00\ud83d"]|});
  assert (not (has_lone_surrogate {|["\ud83d\ude00"]|}));
  assert (not (has_lone_surrogate {|["\uD83D\uDE00 and \ud83c\udf89"]|}));
  assert (not (has_lone_surrogate {|["\\ud83d"]|}));
  assert (not (has_lone_surrogate {|["\u00e9"]|}));
  assert (not (has_lone_surrogate {|["plain"]|}));
  assert (not (has_lone_surrogate {|/* "\ud83d" */ []|}));
  assert (has_lone_surrogate {|["\ud83d\udc"]|});
  let is_deeper_than_1 raw =
    match Cdp_json.scan_before_parsing ~depth_limit:1 raw with
    | Too_deep -> true
    | Fits { has_lone_surrogate = _; longest_string = _ } -> false
  in
  assert (not (is_deeper_than_1 {|["\ud83d\udc","[[["]|}));
  let expect_repaired ~padding ~escape =
    let raw = Printf.sprintf {|{"method":"Demo.ping","params":{"pad":"%s","title":"%s half"}}|} padding escape in
    match Cdp.Envelope.parse_string raw with
    | Ok (Event { name = "Demo.ping"; params = `Assoc [ _pad; ("title", `String title) ]; session = None }) ->
      assert (String.equal title "\u{FFFD} half")
    | _other -> failwith ("half an emoji must arrive repaired: " ^ escape)
  in
  List.iter
    (fun padding ->
      expect_repaired ~padding ~escape:{|\ud83d|};
      expect_repaired ~padding ~escape:{|\udc00|})
    [ ""; String.make 20_000 'A' ];
  pass "one scan also notices surrogate escapes in strings; short and long messages are repaired alike"

let () =
  let make_nested_arrays depth = String.make depth '[' ^ String.make depth ']' in
  let nested_too_deeply = Error "cdp: message is nested too deeply" in
  let is_nested_too_deeply raw = Cdp.Envelope.parse_string raw = nested_too_deeply in
  assert (is_nested_too_deeply (make_nested_arrays (Cdp.Envelope.max_nesting_depth + 1)));
  assert (is_nested_too_deeply ("[9223372036854775808," ^ make_nested_arrays 1_000_000 ^ "]"));
  assert (is_nested_too_deeply (String.make 20_000 '{' ^ String.make 20_000 '}'));
  assert (is_nested_too_deeply ({|/* " */|} ^ make_nested_arrays 1_000_000));
  pass "parse_string refuses text nested deeper than the limit before parsing it"

let () =
  let find_longest_string raw =
    match Cdp_json.scan_before_parsing ~depth_limit:10 raw with
    | Too_deep -> failwith "these texts are shallow"
    | Fits { has_lone_surrogate = _; longest_string } -> longest_string
  in
  assert (Int.equal (find_longest_string {|["","abc","ab"]|}) 3);
  assert (Int.equal (find_longest_string {|{"long_key":"v"}|}) 8);
  assert (Int.equal (find_longest_string {|["\u00e9"]|}) 6);
  assert (Int.equal (find_longest_string {|["a\"b"]|}) 4);
  assert (Int.equal (find_longest_string {|["\ud83d\ude00"]|}) 12);
  assert (Int.equal (find_longest_string {|["\ud83d"]|}) 6);
  assert (Int.equal (find_longest_string {|/* "a long string in a comment" */ ["ab"]|}) 2);
  assert (Int.equal (find_longest_string "// \"a long string in a comment\"\n[\"ab\"]") 2);
  assert (Int.equal (find_longest_string {|[""]|}) 0);
  assert (Int.equal (find_longest_string {|[1, 2]|}) 0);
  pass "the scan counts the longest string before decoding"

let () =
  let data_length = (8 * 1024 * 1024) + 1_000 in
  let raw = {|{"id":1,"result":{"data":"|} ^ String.make data_length 'A' ^ {|"}}|} in
  let allocated_before = Gc.allocated_bytes () in
  let parse_result = Cdp.Envelope.parse_string raw in
  let allocated = Gc.allocated_bytes () -. allocated_before in
  (match parse_result with
  | Ok (Response { id = 1; outcome = Ok (`Assoc [ ("data", `String data) ]); session = None }) ->
    assert (Int.equal (String.length data) data_length)
  | _other -> failwith "a reply with a long data string must parse");
  assert (allocated <= float_of_int ((2 * String.length raw) + (64 * 1024)));
  pass "a reply of 8 MiB plus 1,000 bytes allocates at most 2 times its size to parse"

let () =
  List.iter
    (fun raw ->
      match Cdp.Envelope.parse_string raw with
      | Error "cdp: message is not JSON: Blank input data" -> ()
      | _other -> failwith (Printf.sprintf "blank input %S must keep Yojson's reason" raw))
    [ ""; "   " ];
  pass "blank input keeps its reason"

let () =
  let every_kind_of_token =
    String.concat ""
      [
        {|"plain":"text","escaped":"line\nbreak and \"quotes\"","unicode":"\u00e9 and \ud83d\ude00",|};
        {|"integer":-42,"float":1.5e3,"yes":true,"no":false,"nothing":null,|};
        {|"nested":{"list":[1,[2.5,{"deep":[]}],{}]},"run":"|};
        String.make (64 * 1024) 'A';
        {|"|};
      ]
  in
  let expect_unchanged ~id raw =
    let digest_before = Digest.string raw in
    (match Cdp.Envelope.parse_string raw with
    | Ok (Response { id = actual_id; outcome = Ok (`Assoc _); session = None }) -> assert (Int.equal actual_id id)
    | _other -> failwith ("the message must parse: " ^ String.sub raw 0 40));
    assert (Digest.equal (Digest.string raw) digest_before)
  in
  expect_unchanged ~id:1 ({|{"id":1,"result":{|} ^ every_kind_of_token ^ "}}");
  expect_unchanged ~id:2 ({|{"id":2,"result":{"size":9223372036854775808,|} ^ every_kind_of_token ^ "}}");
  pass "parse_string leaves the message unchanged"

let () = print_endline "all envelope tests passed"
