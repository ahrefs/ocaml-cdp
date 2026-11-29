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
  roundtrip_check_count : int;
  enum_check_count : int;
  skipped : skipped_check list;
}

type sample_check =
  | Check of string (* "let () = check \"Page.Frame\" ..." *)
  | Skipped of skipped_check

let footer = "\nlet () = Check_failures.report ()\n"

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
      (Printf.sprintf "let () =\n  check_enum ~name:%S ~of_json:%s ~to_json:%s\n    ~is_other:%s\n    ~values:[ %s ]\n"
         codec.label of_json to_json is_other quoted_values)

let render_check (codec : Model.Codec.t) sample =
  let raw = Yojson.Safe.to_string sample in
  let of_json = Model.Codec.of_json_path codec in
  let to_json = Model.Codec.to_json_path codec in
  let equal = Model.Codec.equal_path codec in
  Printf.sprintf "let () = check ~name:%S ~of_json:%s ~to_json:%s ~equal:%s ~raw:%S\n" codec.label of_json to_json equal
    raw

let render_sample_check ~type_index (codec : Model.Codec.t) =
  match codec.sample with
  | None -> None
  | Some source ->
  match Sample.of_source ~type_index source with
  | exception Sample.Required_field_cycle reason -> Some (Skipped { label = codec.label; reason })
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
  let parts =
    [ Emit.render_header ~revision; Roundtrip_helpers.contents ] @ enum_check_texts @ check_texts @ [ footer ]
  in
  {
    contents = String.concat "" parts;
    roundtrip_check_count = List.length check_texts;
    enum_check_count = List.length enum_check_texts;
    skipped;
  }
