(* Roundtrip tests over every generated type: decode a sample synthesized
   from the protocol schema, encode it back, decode again, and compare.
   The encoded JSON must also equal the input, keys sorted. *)

(* the only code that sees the failure count: checks call record, the last line calls report *)
module Check_failures : sig
  val record : name:string -> reason:string -> unit
  val report : unit -> unit
end = struct
  let failures = ref 0

  let record ~name ~reason =
    incr failures;
    Printf.printf "FAIL %s: %s\n" name reason

  (* once every check ran: fails the test run when any check failed *)
  let report () =
    match !failures with
    | 0 -> print_endline "all roundtrip tests passed"
    | count -> failwith (Printf.sprintf "%d roundtrip failures" count)
end

let rec sort_keys (json : Yojson.Basic.t) : Yojson.Basic.t =
  match json with
  | `Assoc fields ->
    `Assoc
      (fields
      |> List.sort (fun (left, _) (right, _) -> String.compare left right)
      |> List.map (fun (key, value) -> key, sort_keys value))
  | `List items -> `List (List.map sort_keys items)
  | scalar -> scalar

let check ~name ~of_json ~to_json ~equal ~raw =
  let json = Yojson.Basic.from_string raw in
  let decoded = of_json json in
  let encoded = to_json decoded in
  (match Yojson.Basic.equal (sort_keys encoded) (sort_keys json) with
  | true -> ()
  | false ->
    Check_failures.record ~name ~reason:("encoded JSON differs from the input: " ^ Yojson.Basic.to_string encoded));
  let redecoded = of_json encoded in
  match equal decoded redecoded with
  | true -> ()
  | false -> Check_failures.record ~name ~reason:"value changed after an encode/decode roundtrip"

(* every wire value of an enum decodes to its own constructor, never to
   the Other fallback, and encodes back to the same string *)
let check_enum ~name ~of_json ~to_json ~is_other ~values =
  List.iter
    (fun value ->
      let decoded = of_json (`String value) in
      (match is_other decoded with
      | false -> ()
      | true -> Check_failures.record ~name ~reason:("value " ^ value ^ " decodes to Other"));
      match to_json decoded with
      | `String encoded when String.equal encoded value -> ()
      | encoded ->
        Check_failures.record ~name ~reason:("value " ^ value ^ " encodes back as " ^ Yojson.Basic.to_string encoded))
    values
