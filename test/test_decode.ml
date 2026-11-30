let pass name = Printf.printf "PASS %s\n" name

(* 1. record decode incl. keyword field rename (type -> type_) and sealed id *)
let () =
  let json =
    Yojson.Basic.from_string
      {|{"targetId":"T1","type":"page","title":"Example","url":"https://example.com",
         "attached":true,"canAccessOpener":false}|}
  in
  let ti = Cdp.Target.target_info_of_json json in
  assert (Cdp.Target.Target_id.to_string ti.target_id = "T1");
  assert (Cdp.Target.Target_id.equal ti.target_id (Cdp.Target.Target_id.of_string "T1"));
  assert (ti.type_ = "page");
  assert (ti.attached = true);
  assert (ti.browser_context_id = None);
  pass "Target.TargetInfo decode with sealed Target_id"

(* 2. enum fallback: unknown value lands in Other, roundtrips as bare string *)
let () =
  (match Cdp.Security.security_state_of_json (`String "quantum-safe") with
  | Other { tag; payload = _ } -> assert (tag = "quantum-safe")
  | _unexpected -> assert false);
  (match Cdp.Security.security_state_of_json (`String "secure") with
  | Secure -> ()
  | _unexpected -> assert false);
  assert (Cdp.Security.security_state_to_json (Other { tag = "quantum-safe"; payload = None }) = `String "quantum-safe");
  assert (Cdp.Security.security_state_to_json Secure = `String "secure");
  pass "Security.SecurityState enum + Other fallback"

(* 3. recursive type: Runtime.StackTrace with a parent chain *)
let () =
  let json =
    Yojson.Basic.from_string
      {|{"callFrames":[{"functionName":"f","scriptId":"3","url":"https://example.com/a.js",
                        "lineNumber":10,"columnNumber":4}],
         "parent":{"callFrames":[],"description":"outer"}}|}
  in
  let st = Cdp.Runtime.stack_trace_of_json json in
  let frame = List.hd st.call_frames in
  assert (frame.function_name = "f");
  assert (Cdp.Runtime.Script_id.to_string frame.script_id = "3");
  (match st.parent with
  | Some p -> assert (p.description = Some "outer")
  | None -> assert false);
  pass "Runtime.StackTrace recursive decode"

(* 4. encode roundtrip: camelCase keys restored, None fields omitted,
      derived equal_/show_ work *)
let () =
  let ti : Cdp.Target.target_info =
    {
      target_id = Cdp.Target.Target_id.of_string "T1";
      type_ = "page";
      title = "t";
      url = "u";
      attached = true;
      can_access_opener = false;
      opener_id = None;
      opener_frame_id = None;
      browser_context_id = None;
      subtype = None;
      parent_id = None;
      parent_frame_id = None;
      embedder_data = None;
    }
  in
  let json = Cdp.Target.target_info_to_json ti in
  let keys =
    match json with
    | `Assoc kvs -> List.map fst kvs
    | _not_an_object -> []
  in
  assert (List.mem "targetId" keys);
  assert (List.mem "type" keys);
  assert (not (List.mem "browserContextId" keys));
  let ti2 = Cdp.Target.target_info_of_json json in
  assert (Cdp.Target.equal_target_info ti ti2);
  assert (String.length (Cdp.Target.show_target_info ti) > 0);
  pass "Target.TargetInfo encode roundtrip + derived equal/show"

(* 5. cross-domain ref: Network.Response carries Security.SecurityState *)
let () =
  let json =
    Yojson.Basic.from_string
      {|{"url":"https://example.com","status":200,"statusText":"OK",
         "headers":{"Content-Type":"text/html"},"mimeType":"text/html","charset":"utf-8",
         "connectionReused":false,"connectionId":12,"encodedDataLength":1234,
         "securityState":"secure"}|}
  in
  let response = Cdp.Network.response_of_json json in
  assert (response.status = 200);
  (match response.security_state with
  | Cdp.Security_types.Secure -> ()
  | _unexpected -> assert false);
  pass "Network.Response decode with cross-domain enum (int for float ok)"

(* 6. command submodule: generated make_params + params encode + wire name *)
let () =
  assert (Cdp.Network.Get_response_body.name = "Network.getResponseBody");
  let params = Cdp.Network.Get_response_body.make_params ~request_id:(Cdp.Network.Request_id.of_string "R1") in
  assert (Cdp.Network.Get_response_body.params_to_json params = `Assoc [ "requestId", `String "R1" ]);
  pass "Network.Get_response_body command submodule + make_params"

(* 7. zero-return command decodes {} to unit *)
let () =
  assert (Cdp.Network.Enable.result_of_json (`Assoc []) = ());
  assert (Cdp.Network.Enable.name = "Network.enable");
  pass "Network.Enable unit result"

(* 8. hoisted inline enum: RemoteObject.type is a variant now *)
let () =
  let json = Yojson.Basic.from_string {|{"type":"object","subtype":"null"}|} in
  let remote = Cdp.Runtime.remote_object_of_json json in
  (match remote.type_ with
  | Cdp.Runtime.Object -> ()
  | _unexpected -> assert false);
  pass "Runtime.RemoteObject hoisted inline enum"

(* 9. event submodule *)
let () =
  assert (Cdp.Page.Load_event_fired.name = "Page.loadEventFired");
  let json = Yojson.Basic.from_string {|{"timestamp":123.5}|} in
  let (ev : Cdp.Page.Load_event_fired.params) = Cdp.Page.Load_event_fired.params_of_json json in
  assert (Cdp.Network.Monotonic_time.to_float ev.timestamp = 123.5);
  pass "Page.Load_event_fired event submodule"

(* 10. typed command seam: generated modules build ready-to-send commands *)
let () =
  let params = Cdp.Network.Get_response_body.make_params ~request_id:(Cdp.Network.Request_id.of_string "R1") in
  let command = Cdp.Network.Get_response_body.command params in
  assert (command.Cdp.Command.name = "Network.getResponseBody");
  assert (command.Cdp.Command.params = Some (`Assoc [ "requestId", `String "R1" ]));
  let result = command.Cdp.Command.parse (Yojson.Basic.from_string {|{"body":"<html>","base64Encoded":false}|}) in
  assert (result.body = "<html>");
  pass "typed command seam (params, name, result parsing)"

(* 11. typed event seam, including a params-less event parsing to unit *)
let () =
  let event = Cdp.Page.Load_event_fired.event in
  assert (event.Cdp.Event.name = "Page.loadEventFired");
  let params = event.Cdp.Event.parse (Yojson.Basic.from_string {|{"timestamp":123.5}|}) in
  assert (Cdp.Network.Monotonic_time.to_float params.timestamp = 123.5);
  assert (Cdp.Page.Interstitial_shown.event.Cdp.Event.parse (`Assoc []) = ());
  pass "typed event seam (name, payload parsing, unit events)"

(* 12. unknown keys: a newer Chrome sends fields our snapshot does not know;
       records skip them instead of failing *)
let () =
  let json = Yojson.Basic.from_string {|{"x":1,"y":2,"width":3,"height":4,"fromANewerChrome":{"nested":true}}|} in
  let rect = Cdp.Dom.rect_of_json json in
  assert (rect.width = 3.0);
  let event = Cdp.Page.Load_event_fired.event in
  let params = event.Cdp.Event.parse (Yojson.Basic.from_string {|{"timestamp":1.5,"fromANewerChrome":"x"}|}) in
  assert (Cdp.Network.Monotonic_time.to_float params.timestamp = 1.5);
  pass "unknown JSON keys are skipped on types and event params"

(* 13. Chrome writes NaN and Infinity as null; a required number field
       decodes it as nan instead of failing the message, and encodes it back *)
let () =
  assert (Float.is_nan (Cdp_json.number_of_json `Null));
  assert (Cdp_json.number_to_json Float.nan = `Null);
  assert (Cdp_json.number_to_json Float.infinity = `Null);
  assert (Cdp_json.number_to_json 1.5 = `Float 1.5);
  let event = Cdp.Page.Load_event_fired.event in
  let params = event.Cdp.Event.parse (Yojson.Basic.from_string {|{"timestamp":null}|}) in
  assert (Float.is_nan (Cdp.Network.Monotonic_time.to_float params.timestamp));
  pass "null in a number field decodes as nan"

let () =
  assert (String.equal (Cdp.Json.show (`Float infinity)) {|"inf"|});
  assert (String.equal (Cdp.Json.show (`Float Float.nan)) {|"nan"|});
  assert (String.equal (Cdp.Json.show (`Float (0. /. 0.))) {|"nan"|});
  let long_array = `List (List.init 1_000_000 (fun index -> `Int index)) in
  assert (String.length (Cdp.Json.show long_array) > 1_000_000);
  assert (
    String.equal
      (Cdp.Json.show (`Assoc [ "size", `List [ `Float Float.neg_infinity; `Int 1 ] ]))
      {|{"size":["-inf",1]}|});
  pass "show prints infinite and NaN numbers as text instead of raising"

let () =
  let decode_remote_object raw = raw |> Yojson.Basic.from_string |> Cdp.Runtime.remote_object_of_json in
  let encode_remote_object remote = remote |> Cdp.Runtime.remote_object_to_json |> Yojson.Basic.to_string in
  let null_result = decode_remote_object {|{"type":"object","subtype":"null","value":null}|} in
  assert (null_result.value = Some `Null);
  assert (encode_remote_object null_result = {|{"type":"object","subtype":"null","value":null}|});
  let undefined_result = decode_remote_object {|{"type":"undefined"}|} in
  assert (undefined_result.value = None);
  assert (encode_remote_object undefined_result = {|{"type":"undefined"}|});
  pass "an optional JSON value keeps a present null apart from a missing key, both ways"

let () =
  let resource =
    Yojson.Basic.from_string
      {|{"url":"https://example.com/a.css","type":"Stylesheet","mimeType":"text/css",
         "lastModified":null,"contentSize":null,"failed":null}|}
    |> Cdp.Page.frame_resource_of_json
  in
  assert (resource.content_size |> Option.fold ~none:false ~some:Float.is_nan);
  assert (
    resource.last_modified
    |> Option.fold ~none:false ~some:(fun time -> time |> Cdp.Network.Time_since_epoch.to_float |> Float.is_nan));
  assert (resource.failed = None);
  (match
     Yojson.Basic.from_string {|{"url":"u","type":"Stylesheet","mimeType":"text/css","failed":"yes"}|}
     |> Cdp.Page.frame_resource_of_json
   with
  | _resource -> failwith "a wrong non-null value must still fail the message"
  | exception Jsonkit.Of_json_error _wrong_type -> ());
  pass "a present null on an optional number is nan; on a type that refuses null it is still None"

let () =
  let argument = Yojson.Basic.from_string {|{"value":null}|} |> Cdp.Runtime.call_argument_of_json in
  assert (argument.value = Some `Null);
  assert (argument |> Cdp.Runtime.call_argument_to_json |> Yojson.Basic.to_string = {|{"value":null}|});
  pass "a CallArgument with a null value writes the null back"

let () =
  assert (Cdp.Json.equal (`Float Float.nan) (`Float Float.nan));
  assert (Cdp.Json.equal (`Float 0.) (`Float (-0.)));
  assert (Cdp.Json.equal (`Assoc [ "a", `Int 1; "b", `Int 2 ]) (`Assoc [ "b", `Int 2; "a", `Int 1 ]));
  assert (Cdp.Json.equal (`List [ `Assoc [ "x", `Float Float.nan ] ]) (`List [ `Assoc [ "x", `Float Float.nan ] ]));
  assert (not (Cdp.Json.equal (`Int 1) (`Float 1.)));
  assert (not (Cdp.Json.equal (`Float 1.) (`Float 2.)));
  assert (not (Cdp.Json.equal (`Float Float.nan) (`Float 1.)));
  assert (not (Cdp.Json.equal (`Assoc [ "a", `Int 1 ]) (`Assoc [ "b", `Int 1 ])));
  assert (not (Cdp.Json.equal (`Assoc [ "a", `Int 1 ]) (`Assoc [ "a", `Int 1; "b", `Int 2 ])));
  assert (not (Cdp.Json.equal (`List [ `Int 1 ]) (`List [ `Int 1; `Int 2 ])));
  let remote =
    Yojson.Basic.from_string {|{"type":"number","description":"NaN"}|} |> Cdp.Runtime.remote_object_of_json
  in
  let remote_with_nan = { remote with value = Some (`Float Float.nan) } in
  assert (Cdp.Runtime.equal_remote_object remote_with_nan remote_with_nan);
  pass "Json.equal: nan equals nan, keys in any order, Int 1 is not Float 1"

let () =
  let negative_nan = Float.neg Float.nan in
  assert (Float.sign_bit negative_nan);
  let print_with_pp value = Format.asprintf "%a" Cdp_json.pp_number value in
  assert (String.equal (Cdp_json.show_number negative_nan) "nan");
  assert (String.equal (Cdp_json.show_number Float.nan) "nan");
  assert (String.equal (Cdp_json.show_number Float.infinity) "inf");
  assert (String.equal (Cdp_json.show_number Float.neg_infinity) "-inf");
  assert (String.equal (Cdp_json.show_number 1.5) "1.5");
  assert (String.equal (print_with_pp negative_nan) "nan");
  assert (String.equal (print_with_pp Float.neg_infinity) "-inf");
  let time = Cdp.Network.Monotonic_time.of_float negative_nan in
  assert (String.equal (Cdp.Network.Monotonic_time.show time) "nan");
  let resource =
    Yojson.Basic.from_string {|{"url":"u","type":"Stylesheet","mimeType":"text/css"}|}
    |> Cdp.Page.frame_resource_of_json
  in
  let shown = Cdp.Page.show_frame_resource { resource with content_size = Some negative_nan } in
  let contains_text text part =
    let part_length = String.length part in
    List.init (String.length text - part_length + 1) (fun start -> String.sub text start part_length)
    |> List.exists (String.equal part)
  in
  assert (contains_text shown "nan");
  assert (not (contains_text shown "-nan"));
  pass "number fields and number aliases print nan, inf and -inf, whatever the sign bit"

(* 14. a required list still takes []; an optional list defaults to None *)
let () =
  let encoded_cookies =
    Cdp.Network.Set_cookies.make_params ~cookies:[] ()
    |> Cdp.Network.Set_cookies.params_to_json
    |> Yojson.Basic.to_string
  in
  assert (String.equal encoded_cookies {|{"cookies":[]}|});
  let get_cookies_params = Cdp.Network.Get_cookies.make_params () in
  assert (get_cookies_params.urls = None);
  pass "make_params ~cookies:[] encodes {\"cookies\":[]}; an omitted optional list is None"

let () = print_endline "all tests passed"
