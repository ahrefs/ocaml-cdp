(* Prints the roundtrip test: every generated type must survive decode, encode, decode.
   - one check per receipt line with a sample: types, params and result records
   - one check per receipt line with enum values, over every wire value
   - a type whose sample cannot be built (required-field cycle) is skipped and reported
   The names come from Emit's receipt, so this file never works a name out itself. *)

(* Demo.Chain: "cdp-gen: required-field cycle through Demo.Chain" *)
type skipped_check = {
  label : string;
  reason : string;
}

type output = {
  contents : string;
  emitted : int;
  enum_checks : int;
  skipped : skipped_check list;
}

type sample_check =
  | Check of string (* "let () = check \"Page.Frame\" ..." *)
  | Skipped of skipped_check

(* the helpers every check below calls: fail, sort_keys, check, check_enum *)
let prelude =
  "(* Roundtrip tests over every generated type: decode a sample synthesized\n\
  \   from the protocol schema, encode it back, decode again, and compare.\n\
  \   The encoded JSON must also equal the input, keys sorted. *)\n\n\
   let failures = ref 0\n\n\
   let fail name what =\n\
  \  incr failures;\n\
  \  Printf.printf \"FAIL %s: %s\\n\" name what\n\n\
   let rec sort_keys (json : Yojson.Basic.t) : Yojson.Basic.t =\n\
  \  match json with\n\
  \  | `Assoc fields ->\n\
  \    `Assoc\n\
  \      (fields\n\
  \      |> List.sort (fun (left, _) (right, _) -> String.compare left right)\n\
  \      |> List.map (fun (key, value) -> key, sort_keys value))\n\
  \  | `List items -> `List (List.map sort_keys items)\n\
  \  | scalar -> scalar\n\n\
   let check name of_json to_json equal raw =\n\
  \  let json = Yojson.Basic.from_string raw in\n\
  \  let decoded = of_json json in\n\
  \  let encoded = to_json decoded in\n\
  \  (match Yojson.Basic.equal (sort_keys encoded) (sort_keys json) with\n\
  \  | true -> ()\n\
  \  | false -> fail name (\"encoded JSON differs from the input: \" ^ Yojson.Basic.to_string encoded));\n\
  \  let redecoded = of_json encoded in\n\
  \  match equal decoded redecoded with\n\
  \  | true -> ()\n\
  \  | false -> fail name \"value changed after an encode/decode roundtrip\"\n\n\
   (* every wire value of an enum decodes to its own constructor, never to\n\
  \   the Other fallback, and encodes back to the same string *)\n\
   let check_enum name of_json to_json is_other values =\n\
  \  List.iter\n\
  \    (fun value ->\n\
  \      let decoded = of_json (`String value) in\n\
  \      (match is_other decoded with\n\
  \      | false -> ()\n\
  \      | true -> fail name (\"value \" ^ value ^ \" decodes to Other\"));\n\
  \      match to_json decoded with\n\
  \      | `String encoded when String.equal encoded value -> ()\n\
  \      | encoded -> fail name (\"value \" ^ value ^ \" encodes back as \" ^ Yojson.Basic.to_string encoded))\n\
  \    values\n\n"

(* fails the test run when any check failed *)
let footer =
  "\n\
   let () =\n\
  \  match !failures with\n\
  \  | 0 -> print_endline \"all roundtrip tests passed\"\n\
  \  | count -> failwith (Printf.sprintf \"%d roundtrip failures\" count)\n"

let render_enum_check (codec : Model.Codec.t) =
  match codec.enum_values with
  | [] -> None
  | enum_values ->
    let quoted_values = String.concat "; " (List.map (Printf.sprintf "%S") enum_values) in
    let of_json = Model.Codec.of_json_path codec in
    let to_json = Model.Codec.to_json_path codec in
    let is_other =
      Printf.sprintf "(fun (value : %s.%s) -> match value with %s.Other _ -> true | _known -> false)" codec.module_path
        codec.type_name codec.module_path
    in
    Some
      (Printf.sprintf "let () =\n  check_enum %S %s %s\n    %s\n    [ %s ]\n" codec.label of_json to_json is_other
         quoted_values)

let render_check (codec : Model.Codec.t) sample =
  let raw = Yojson.Safe.to_string sample in
  let of_json = Model.Codec.of_json_path codec in
  let to_json = Model.Codec.to_json_path codec in
  let equal = Model.Codec.equal_path codec in
  Printf.sprintf "let () = check %S %s %s %s %S\n" codec.label of_json to_json equal raw

let render_sample_check ~type_index (codec : Model.Codec.t) =
  match codec.sample with
  | None -> None
  | Some source ->
  match Sample.of_source ~type_index source with
  | exception Failure reason -> Some (Skipped { label = codec.label; reason })
  | sample -> Some (Check (render_check codec sample))

let split_sample_check sample_check =
  match sample_check with
  | Check text -> Either.Left text
  | Skipped skipped_check -> Either.Right skipped_check

let emit ~revision ~type_index ~(codecs : Model.Codec.t list) =
  let enum_check_texts = List.filter_map render_enum_check codecs in
  let sample_checks = List.filter_map (render_sample_check ~type_index) codecs in
  let check_texts, skipped = List.partition_map split_sample_check sample_checks in
  (* all enum checks first, then all roundtrip checks *)
  let parts = [ Emit.render_header ~revision; prelude ] @ enum_check_texts @ check_texts @ [ footer ] in
  {
    contents = String.concat "" parts;
    emitted = List.length check_texts;
    enum_checks = List.length enum_check_texts;
    skipped;
  }
