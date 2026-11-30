(* edit gen/glue/, not lib/: generate overwrites the lib/ copy *)

(* the generated files next to this one build with warnings off; this hand-written file keeps them on *)
[@@@ocaml.warning "+a-4-40-41-42-44-45-70"]

(* Hand-written JSON glue for the generated code.
   - raw JSON type
   - payload of the Other enum constructor
   - message repairs: lone surrogates, big integers *)

(** A raw JSON value. Used for protocol fields typed "any" or bare "object". *)
type t = Jsonkit.t

(* identity codecs: lets [@@deriving json] work on fields typed [Cdp_json.t] *)
let of_json (json : Jsonkit.t) : t = json
let to_json (value : t) : Jsonkit.t = value

(* [@@deriving eq] uses this: like Yojson's equal, but nan equals nan; object keys in any order *)
let rec equal (left : t) (right : t) =
  match left, right with
  | `Null, `Null -> true
  | `Bool left_bool, `Bool right_bool -> Bool.equal left_bool right_bool
  | `Int left_int, `Int right_int -> Int.equal left_int right_int
  | `Float left_number, `Float right_number -> Float.equal left_number right_number
  | `String left_string, `String right_string -> String.equal left_string right_string
  | `List left_items, `List right_items -> List.equal equal left_items right_items
  | `Assoc left_fields, `Assoc right_fields -> equal_fields left_fields right_fields
  | (`Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ | `Assoc _), _different_kind -> false

(* a key that repeats keeps its order *)
and equal_fields left_fields right_fields =
  let sort_by_key fields =
    List.stable_sort (fun (left_key, _) (right_key, _) -> String.compare left_key right_key) fields
  in
  let equal_field (left_key, left_value) (right_key, right_value) =
    String.equal left_key right_key && equal left_value right_value
  in
  let sorted_left_fields = left_fields |> sort_by_key in
  let sorted_right_fields = right_fields |> sort_by_key in
  List.equal equal_field sorted_left_fields sorted_right_fields

(* "nan", "inf" or "-inf"; Float.to_string can write "-nan" *)
let describe_non_finite number =
  match Float.is_nan number, Float.sign_bit number with
  | true, _any_sign -> "nan"
  | false, false -> "inf"
  | false, true -> "-inf"

(* infinity and NaN as text, since Yojson 3 refuses to print them as numbers; rev_map keeps long arrays off the stack *)
let rec replace_non_finite (json : t) : t =
  match json with
  | `Float number when not (Float.is_finite number) -> `String (describe_non_finite number)
  | (`Null | `Bool _ | `Int _ | `Float _ | `String _) as scalar -> scalar
  | `List items -> `List (items |> List.rev_map replace_non_finite |> List.rev)
  | `Assoc fields -> `Assoc (fields |> List.rev_map (fun (key, value) -> key, replace_non_finite value) |> List.rev)

(* the plain printer first: copying the tree is only needed when a number is infinite or NaN *)
let show (value : t) : string =
  match Yojson.Basic.to_string value with
  | text -> text
  | exception Yojson.Json_error _non_finite_number -> value |> replace_non_finite |> Yojson.Basic.to_string
let pp fmt (value : t) = Format.pp_print_string fmt (show value)

(** A protocol [number]. JavaScript has NaN and the infinities, JSON does not, so Chrome writes them as [null].
    Decoding [null] gives [nan] instead of failing the whole message; encoding a non-finite float gives [null] back. *)
type number = float

let number_of_json (json : t) : number =
  match json with
  | `Null -> Float.nan
  | finite -> Jsonkit.Primitives.float_of_json finite

let number_to_json (value : number) : t =
  match Float.is_finite value with
  | true -> Jsonkit.Primitives.float_to_json value
  | false -> `Null

let equal_number : number -> number -> bool = Float.equal

(* "nan", "inf" or "-inf" for the non-finite ones, whatever sign bit the nan carries *)
let show_number (value : number) : string =
  match Float.is_finite value with
  | true -> Float.to_string value
  | false -> describe_non_finite value

let pp_number fmt (value : number) = Format.pp_print_string fmt (show_number value)

(** opened by generated files: a present null goes to the field's decoder, [{"value":null}] gives [Some `Null] *)
module Optional_fields = struct
  let option_of_json value_of_json (json : t) =
    match value_of_json json with
    | value -> Some value
    | exception Jsonkit.Of_json_error _refuses_null when equal json `Null -> None
end

(** Payload of catch-all [Other] constructors: an enum value this protocol revision does not know. [tag] is the raw wire
    string. Same type as [Jsonkit.unknown_variant_case], re-exported under a name the derive layer can find helpers for.
*)
type unknown = Jsonkit.unknown_variant_case = {
  tag : string;
  payload : t list option;
}

let equal_unknown (left : unknown) (right : unknown) : bool =
  String.equal left.tag right.tag
  &&
  match left.payload, right.payload with
  | None, None -> true
  | Some left_items, Some right_items -> List.equal equal left_items right_items
  | None, Some _ | Some _, None -> false

let show_unknown (case : unknown) : string = Printf.sprintf "Unknown %S" case.tag
let pp_unknown fmt (case : unknown) = Format.pp_print_string fmt (show_unknown case)

let hex_value ch =
  match ch with
  | '0' .. '9' -> Some (Char.code ch - Char.code '0')
  | 'a' .. 'f' -> Some (Char.code ch - Char.code 'a' + 10)
  | 'A' .. 'F' -> Some (Char.code ch - Char.code 'A' + 10)
  | _not_hex -> None

(* the UTF-16 code unit of a [\uXXXX] escape starting at [position], if one is there *)
let unicode_escape_at raw position =
  match String.length raw >= position + 6 && raw.[position] = '\\' && raw.[position + 1] = 'u' with
  | false -> None
  | true ->
    let digit offset = hex_value raw.[position + 2 + offset] in
    (match digit 0, digit 1, digit 2, digit 3 with
    | Some d0, Some d1, Some d2, Some d3 -> Some ((((((d0 * 16) + d1) * 16) + d2) * 16) + d3)
    | _some_digit_not_hex -> None)

let is_high_surrogate code = code >= 0xD800 && code <= 0xDBFF
let is_low_surrogate code = code >= 0xDC00 && code <= 0xDFFF

(* every surrogate escape's first hex digit is d/D (U+D800..U+DFFF), so a
   backslash-u-d scan gates the repair; memchr makes it cheap on the huge
   backslash-free payloads (base64 screenshots) *)
let rec contains_surrogate_escape raw position =
  match String.index_from_opt raw position '\\' with
  | None -> false
  | Some backslash ->
    backslash + 2 < String.length raw
    && raw.[backslash + 1] = 'u'
    && (raw.[backslash + 2] = 'd' || raw.[backslash + 2] = 'D')
    || contains_surrogate_escape raw (backslash + 1)

let repair_all_surrogates raw =
  let length = String.length raw in
  let buf = Buffer.create length in
  let rec copy_from position =
    match position >= length with
    | true -> ()
    | false ->
    match raw.[position] with
    | '\\' when position + 1 < length && raw.[position + 1] = '\\' ->
      (* escaped backslash: what follows is literal text, not an escape *)
      Buffer.add_string buf "\\\\";
      copy_from (position + 2)
    | '\\' ->
      (match unicode_escape_at raw position with
      | Some code when is_high_surrogate code ->
        (match unicode_escape_at raw (position + 6) with
        | Some next when is_low_surrogate next ->
          Buffer.add_string buf (String.sub raw position 12);
          copy_from (position + 12)
        | _unpaired_high ->
          Buffer.add_string buf "\\ufffd";
          copy_from (position + 6))
      | Some code when is_low_surrogate code ->
        (* a low surrogate first: any paired one was consumed above *)
        Buffer.add_string buf "\\ufffd";
        copy_from (position + 6)
      | _not_a_surrogate_escape ->
        let step = min 2 (length - position) in
        Buffer.add_string buf (String.sub raw position step);
        copy_from (position + step))
    | plain ->
      Buffer.add_char buf plain;
      copy_from (position + 1)
  in
  copy_from 0;
  Buffer.contents buf

(* true when [ and { nest more than limit deep in raw JSON text; brackets in strings and comments do not count *)
let is_nested_deeper_than ~limit raw =
  let length = String.length raw in
  let is_at position character = position < length && Char.equal raw.[position] character in
  let rec scan_outside ~position ~depth =
    match position >= length with
    | true -> false
    | false ->
    match raw.[position] with
    | '"' -> scan_string ~position:(position + 1) ~depth
    | '/' when is_at (position + 1) '/' -> scan_line_comment ~position:(position + 2) ~depth
    | '/' when is_at (position + 1) '*' -> scan_block_comment ~position:(position + 2) ~depth
    | '[' | '{' ->
      (match depth >= limit with
      | true -> true
      | false -> scan_outside ~position:(position + 1) ~depth:(depth + 1))
    | ']' | '}' -> scan_outside ~position:(position + 1) ~depth:(depth - 1)
    | _other -> scan_outside ~position:(position + 1) ~depth
  and scan_string ~position ~depth =
    match position >= length with
    | true -> false
    | false ->
    match raw.[position] with
    | '\\' -> scan_string ~position:(position + 2) ~depth
    | '"' -> scan_outside ~position:(position + 1) ~depth
    | _inside_string -> scan_string ~position:(position + 1) ~depth
  and scan_line_comment ~position ~depth =
    match String.index_from_opt raw position '\n' with
    | None -> false
    | Some line_end -> scan_outside ~position:(line_end + 1) ~depth
  and scan_block_comment ~position ~depth =
    match position + 1 >= length with
    | true -> false
    | false ->
    match is_at position '*' && is_at (position + 1) '/' with
    | true -> scan_outside ~position:(position + 2) ~depth
    | false -> scan_block_comment ~position:(position + 1) ~depth
  in
  scan_outside ~position:0 ~depth:0

(** Chrome escapes every non-ASCII UTF-16 code unit as [\uXXXX] without checking surrogate pairing, and JavaScript
    strings may hold unpaired surrogates (an emoji cut in half by [substring], a truncated title). A lone HIGH surrogate
    makes a strict parser reject the whole message; a lone LOW surrogate is worse — Yojson accepts it and produces
    invalid UTF-8 bytes. So this must run BEFORE parsing, on every message: it replaces each unpaired surrogate escape
    with [�] (the replacement character). Literal text like [\\ud800] (an escaped backslash) is left untouched, and
    input without surrogate escapes is returned as-is, without a copy. *)
let repair_lone_surrogates raw =
  match contains_surrogate_escape raw 0 with
  | false -> raw
  | true -> repair_all_surrogates raw

(** Convert a [Yojson.Safe] tree to [Yojson.Basic], turning integers past OCaml's 63 bits ([`Intlit]) into floats —
    which is what they were in JavaScript, where every number is a float. The strict [Basic] parser rejects such
    integers outright, dropping the whole message; parsing with [Safe] and converting keeps it. *)
let rec basic_of_safe (json : Yojson.Safe.t) : t =
  match json with
  | `Intlit big_integer -> `Float (float_of_string big_integer)
  | `Assoc fields -> `Assoc (fields |> List.rev_map (fun (key, value) -> key, basic_of_safe value) |> List.rev)
  | `List items -> `List (items |> List.rev_map basic_of_safe |> List.rev)
  | `Null -> `Null
  | `Bool flag -> `Bool flag
  | `Int number -> `Int number
  | `Float number -> `Float number
  | `String text -> `String text
