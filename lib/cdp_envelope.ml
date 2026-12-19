(* edit gen/glue/, not lib/: generate overwrites the lib/ copy *)

(* the generated files next to this one build with warnings off; this hand-written file keeps them on *)
[@@@ocaml.warning "+a-4-40-41-42-44-45-70"]

(* The CDP wire envelope. Outgoing requests are JSON objects
   {id, method, params?, sessionId?}; incoming messages are either responses
   {id, result | error, sessionId?} or events {method, params?, sessionId?}.
   Sessions are raw strings here so this file depends on no generated code;
   transports may expose them as Cdp.Target.Session_id.t at their boundary. *)

type error = {
  code : int;
  message : string;
  data : Cdp_json.t option;
}

(* an answer to call [id] whose "error" cannot be read; the transport fails that call with it *)
type malformed_response = {
  id : int;
  session : string option;
  reason : string; (* "the error is not a JSON object" *)
  raw_error : Cdp_json.t; (* exactly what came under "error" *)
}

type incoming =
  | Response of {
      id : int;
      outcome : (Cdp_json.t, error) result;
      session : string option;
    }
  | Malformed_response of malformed_response
  | Event of {
      name : string;
      params : Cdp_json.t;
      session : string option;
    }

let request ~id ?session ~name ~params () : Cdp_json.t =
  `Assoc
    (List.filter_map
       (fun field -> field)
       [
         Some ("id", `Int id);
         Some ("method", `String name);
         (match params with
         | None -> None
         | Some payload -> Some ("params", payload));
         (match session with
         | None -> None
         | Some session_id -> Some ("sessionId", `String session_id));
       ])

(* for a transport to not take the command apart itself *)
let build_request ~id ?session (command : _ Cdp_command.t) : Cdp_json.t =
  request ~id ?session ~name:command.name ~params:command.params ()

let parse (json : Cdp_json.t) : (incoming, string) result =
  let member = Yojson.Basic.Util.member in
  let session_of json =
    match member "sessionId" json with
    | `String session_id -> Some session_id
    | _absent -> None
  in
  (* the code is an integer; a server may write a whole number as a float, like -32000.0 *)
  let read_error error_json =
    let code =
      match member "code" error_json with
      | `Int code -> Some code
      | `Float code when Float.is_integer code && Float.of_int min_int <= code && code < -.Float.of_int min_int ->
        Some (int_of_float code)
      | _not_a_whole_number -> None
    in
    let data =
      match member "data" error_json with
      | `Null -> None
      | payload -> Some payload
    in
    match code, member "message" error_json with
    | Some code, `String message -> Some { code; message; data }
    | _unreadable -> None
  in
  match member "id" json, member "method" json with
  | exception Yojson.Basic.Util.Type_error (_reason, _value) ->
    Error ("cdp: message is not a JSON object: " ^ Cdp_json.show json)
  | `Int id, `Null ->
    let session = session_of json in
    (match member "error" json with
    | `Null -> Ok (Response { id; outcome = Ok (member "result" json); session })
    | (`Bool _ | `Float _ | `Int _ | `List _ | `String _) as raw_error ->
      Ok (Malformed_response { id; session; reason = "the error is not a JSON object"; raw_error })
    | `Assoc _ as error_json ->
    match read_error error_json with
    | Some error -> Ok (Response { id; outcome = Error error; session })
    | None ->
      let reason = "the error needs a whole-number code and a string message" in
      Ok (Malformed_response { id; session; reason; raw_error = error_json }))
  | `Null, `String name -> Ok (Event { name; params = member "params" json; session = session_of json })
  | _not_a_valid_message -> Error ("cdp: message is not a valid response or event: " ^ Cdp_json.show json)

(* raw websocket text to a message, Chrome's JSON quirks repaired first; a transport needs only this *)
(* Chromium's own JSON reader stops at 200 levels *)
let max_nesting_depth = 10_000

let parse_string raw : (incoming, string) result =
  let nested_too_deeply = Error "cdp: message is nested too deeply" in
  (* a lexer that reads [raw] in place, where Lexing.from_string copies it. Nothing writes to the buffer of a lexer
     that has nothing to refill: ocamllex and Yojson only read it *)
  let create_lexbuf_reading raw =
    let lexbuf = Lexing.from_string "" in
    lexbuf.lex_buffer <- Bytes.unsafe_of_string raw;
    lexbuf.lex_buffer_len <- String.length raw;
    lexbuf
  in
  (* Yojson's from_string, without its copy of the input; a fresh lexer per read keeps the line numbers of errors *)
  let read_json (from_lexbuf : Yojson.lexer_state -> ?stream:bool -> Lexing.lexbuf -> _) ~string_buffer raw =
    let lexer = Yojson.init_lexer ~buf:string_buffer () in
    let lexbuf = create_lexbuf_reading raw in
    match from_lexbuf lexer lexbuf with
    | json -> json
    | exception Yojson.End_of_input -> raise (Yojson.Json_error "Blank input data")
  in
  let read_and_classify ~longest_string repaired =
    (* one buffer the longest string fits, for both readers: Yojson clears it before each string *)
    let string_buffer = Buffer.create (max 256 longest_string) in
    let parsed =
      match read_json Yojson.Basic.from_lexbuf ~string_buffer repaired with
      | json -> Ok json
      | exception Yojson.Json_error _strict_parser_rejected ->
      (* integers past OCaml's 63 bits: the tolerant parser keeps them, basic_of_safe makes them floats *)
      match read_json Yojson.Safe.from_lexbuf ~string_buffer repaired with
      | json -> Ok (Cdp_json.basic_of_safe json)
      | exception Yojson.Json_error reason -> Error ("cdp: message is not JSON: " ^ reason)
    in
    Result.bind parsed parse
  in
  (* a small stack can still overflow below the limit; reading, checking and printing all recurse *)
  let read_and_classify_guarded ~longest_string repaired =
    match read_and_classify ~longest_string repaired with
    | result -> result
    | exception Stack_overflow -> nested_too_deeply
  in
  match Cdp_json.scan_before_parsing ~depth_limit:max_nesting_depth raw with
  | Too_deep -> nested_too_deeply
  | Fits { has_lone_surrogate = false; longest_string } -> read_and_classify_guarded ~longest_string raw
  | Fits { has_lone_surrogate = true; longest_string } ->
    raw |> Cdp_json.repair_all_surrogates |> read_and_classify_guarded ~longest_string
