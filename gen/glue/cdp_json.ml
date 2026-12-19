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

let parse_hex_digit character =
  match character with
  | '0' .. '9' -> Some (Char.code character - Char.code '0')
  | 'a' .. 'f' -> Some (Char.code character - Char.code 'a' + 10)
  | 'A' .. 'F' -> Some (Char.code character - Char.code 'A' + 10)
  | _not_hex -> None

(* the UTF-16 code unit of a [\uXXXX] escape starting at [position], if one is there *)
let read_unicode_escape_at raw position =
  match String.length raw >= position + 6 && Char.equal raw.[position] '\\' && Char.equal raw.[position + 1] 'u' with
  | false -> None
  | true ->
    let read_hex_digit_at offset = parse_hex_digit raw.[position + 2 + offset] in
    (match read_hex_digit_at 0, read_hex_digit_at 1, read_hex_digit_at 2, read_hex_digit_at 3 with
    | Some first, Some second, Some third, Some fourth -> Some ((((((first * 16) + second) * 16) + third) * 16) + fourth)
    | _some_digit_not_hex -> None)

let is_high_surrogate code = code >= 0xD800 && code <= 0xDBFF
let is_low_surrogate code = code >= 0xDC00 && code <= 0xDFFF

(* true when a \uD... escape appears anywhere, U+D800..U+DFFF all start with d or D *)
let rec contains_surrogate_escape raw position =
  match String.index_from_opt raw position '\\' with
  | None -> false
  | Some backslash ->
    backslash + 2 < String.length raw
    && Char.equal raw.[backslash + 1] 'u'
    && (Char.equal raw.[backslash + 2] 'd' || Char.equal raw.[backslash + 2] 'D')
    || contains_surrogate_escape raw (backslash + 1)

let repair_all_surrogates raw =
  let length = String.length raw in
  let buffer = Buffer.create length in
  let rec copy_from position =
    match position >= length with
    | true -> ()
    | false ->
    match raw.[position] with
    | '\\' when position + 1 < length && Char.equal raw.[position + 1] '\\' ->
      (* escaped backslash: what follows is literal text, not an escape *)
      Buffer.add_string buffer "\\\\";
      copy_from (position + 2)
    | '\\' ->
      (match read_unicode_escape_at raw position with
      | Some code when is_high_surrogate code ->
        (match read_unicode_escape_at raw (position + 6) with
        | Some next when is_low_surrogate next ->
          Buffer.add_string buffer (String.sub raw position 12);
          copy_from (position + 12)
        | _unpaired_high ->
          Buffer.add_string buffer "\\ufffd";
          copy_from (position + 6))
      | Some code when is_low_surrogate code ->
        (* a low surrogate first: any paired one was consumed above *)
        Buffer.add_string buffer "\\ufffd";
        copy_from (position + 6)
      | _not_a_surrogate_escape ->
        let step = min 2 (length - position) in
        Buffer.add_string buffer (String.sub raw position step);
        copy_from (position + step))
    | plain ->
      Buffer.add_char buffer plain;
      copy_from (position + 1)
  in
  copy_from 0;
  Buffer.contents buffer

type surrogate_half =
  | High_half
  | Low_half
  | Not_surrogate

type pre_parse_scan =
  | Too_deep (* [ and { nest deeper than the limit; the scan stopped there *)
  | Fits of {
      has_lone_surrogate : bool; (* a \uD800-\uDFFF escape in a string that is not half of a pair *)
      longest_string : int; (* bytes between the quotes of the longest string, escapes not decoded *)
    }

(* finds whether [ and { nest deeper than depth_limit, whether a string holds a lone surrogate escape, and the
   longest string; strings and comments hold no brackets *)
let scan_before_parsing ~depth_limit raw =
  let length = String.length raw in
  let is_at position character = position < length && Char.equal raw.[position] character in
  let is_hex_digit_in position digits = position < length && String.contains digits raw.[position] in
  let any_hex_digit = "0123456789abcdefABCDEF" in
  (* which half of a pair a \uXXXX escape at position is, all four hex digits checked *)
  let find_surrogate_half position =
    match
      is_at (position + 1) 'u'
      && is_hex_digit_in (position + 2) "dD"
      && is_hex_digit_in (position + 4) any_hex_digit
      && is_hex_digit_in (position + 5) any_hex_digit
    with
    | false -> Not_surrogate
    | true ->
    match is_hex_digit_in (position + 3) "89abAB", is_hex_digit_in (position + 3) "cdefCDEF" with
    | true, _low -> High_half
    | false, true -> Low_half
    | false, false -> Not_surrogate
  in
  let is_low_half_at position =
    match find_surrogate_half position with
    | Low_half -> true
    | High_half | Not_surrogate -> false
  in
  let rec scan_outside ~position ~depth ~has_lone_surrogate ~longest_string =
    match position >= length with
    | true -> Fits { has_lone_surrogate; longest_string }
    | false ->
    match raw.[position] with
    | '"' ->
      scan_string ~position:(position + 1) ~string_start:(position + 1) ~depth ~has_lone_surrogate ~longest_string
    | ']' | '}' -> scan_outside ~position:(position + 1) ~depth:(depth - 1) ~has_lone_surrogate ~longest_string
    | '/' when is_at (position + 1) '/' ->
      scan_line_comment ~position:(position + 2) ~depth ~has_lone_surrogate ~longest_string
    | '/' when is_at (position + 1) '*' ->
      scan_block_comment ~position:(position + 2) ~depth ~has_lone_surrogate ~longest_string
    | '[' | '{' ->
      (match depth >= depth_limit with
      | true -> Too_deep
      | false -> scan_outside ~position:(position + 1) ~depth:(depth + 1) ~has_lone_surrogate ~longest_string)
    | _other -> scan_outside ~position:(position + 1) ~depth ~has_lone_surrogate ~longest_string
  and scan_string ~position ~string_start ~depth ~has_lone_surrogate ~longest_string =
    match position >= length with
    | true -> Fits { has_lone_surrogate; longest_string }
    | false ->
    match raw.[position] with
    | '"' ->
      let longest_string = max longest_string (position - string_start) in
      scan_outside ~position:(position + 1) ~depth ~has_lone_surrogate ~longest_string
    | '\\' ->
      (match find_surrogate_half position with
      | Not_surrogate -> scan_string ~position:(position + 2) ~string_start ~depth ~has_lone_surrogate ~longest_string
      | Low_half -> scan_string ~position:(position + 6) ~string_start ~depth ~has_lone_surrogate:true ~longest_string
      | High_half ->
      match is_at (position + 6) '\\' && is_low_half_at (position + 6) with
      | true -> scan_string ~position:(position + 12) ~string_start ~depth ~has_lone_surrogate ~longest_string
      | false -> scan_string ~position:(position + 6) ~string_start ~depth ~has_lone_surrogate:true ~longest_string)
    | _inside_string -> scan_string ~position:(position + 1) ~string_start ~depth ~has_lone_surrogate ~longest_string
  and scan_line_comment ~position ~depth ~has_lone_surrogate ~longest_string =
    match String.index_from_opt raw position '\n' with
    | None -> Fits { has_lone_surrogate; longest_string }
    | Some line_end -> scan_outside ~position:(line_end + 1) ~depth ~has_lone_surrogate ~longest_string
  and scan_block_comment ~position ~depth ~has_lone_surrogate ~longest_string =
    match position + 1 >= length with
    | true -> Fits { has_lone_surrogate; longest_string }
    | false ->
    match is_at position '*' && is_at (position + 1) '/' with
    | true -> scan_outside ~position:(position + 2) ~depth ~has_lone_surrogate ~longest_string
    | false -> scan_block_comment ~position:(position + 1) ~depth ~has_lone_surrogate ~longest_string
  in
  scan_outside ~position:0 ~depth:0 ~has_lone_surrogate:false ~longest_string:0

(** Chrome escapes every non-ASCII UTF-16 code unit as [\uXXXX] without checking surrogate pairing, and JavaScript
    strings may hold unpaired surrogates (an emoji cut in half by [substring], a truncated title). A lone HIGH surrogate
    makes a strict parser reject the whole message; a lone LOW surrogate is worse — Yojson accepts it and produces
    invalid UTF-8 bytes. So [Envelope.parse_string] repairs before parsing when [scan_before_parsing] finds one; this
    is the stand-alone version for other callers: it replaces each unpaired surrogate escape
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
