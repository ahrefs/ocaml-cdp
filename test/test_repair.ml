(* repair_lone_surrogates: unpaired \uXXXX surrogate escapes become the
   replacement-character escape, everything else survives byte for byte.
   Escape sequences are built with [esc] so the source stays plain ASCII. *)

let pass name = Printf.printf "PASS %s\n" name
let repair = Cdp_json.repair_lone_surrogates

(* the six wire characters of a \uXXXX escape *)
let esc code = Printf.sprintf "\\u%04x" code
let high = esc 0xd83d
let low = esc 0xde00
let replacement = "\\ufffd"
let quoted text = "\"" ^ text ^ "\""

let () =
  (* untouched inputs *)
  assert (repair "" = "");
  assert (repair {|{"id":1,"result":{"value":"plain"}}|} = {|{"id":1,"result":{"value":"plain"}}|});
  assert (repair {|"tab\tquote\"backslash\\"|} = {|"tab\tquote\"backslash\\"|});
  assert (repair (quoted (esc 0x4e2d)) = quoted (esc 0x4e2d));
  assert (repair "\"raw utf8 \240\159\152\128\"" = "\"raw utf8 \240\159\152\128\"");
  pass "plain json, ordinary escapes, non-surrogate \\u escapes, and raw utf-8 survive";

  (* a valid surrogate pair survives, either hex case *)
  assert (repair (quoted (high ^ low)) = quoted (high ^ low));
  assert (repair (quoted "\\uD83D\\uDE00") = quoted "\\uD83D\\uDE00");
  pass "valid surrogate pairs survive";

  (* the reproduced Chrome message: a lone high surrogate *)
  let envelope value = {|{"id":1,"result":{"result":{"type":"string","value":"|} ^ value ^ {|"}}}|} in
  let broken = envelope high in
  let repaired = repair broken in
  assert (repaired = envelope replacement);
  (match Yojson.Basic.from_string broken with
  | exception Yojson.Json_error _rejected -> ()
  | _parsed -> assert false);
  let module Util = Yojson.Basic.Util in
  let value =
    Yojson.Basic.from_string repaired |> Util.member "result" |> Util.member "result" |> Util.member "value"
  in
  assert (value = `String "\239\191\189");
  pass "the lone high surrogate Chrome really sends parses after repair";

  (* lone low surrogate, unpaired escape at the end of input, two lone highs *)
  assert (repair (quoted low) = quoted replacement);
  assert (repair ("\"x" ^ high) = "\"x" ^ replacement);
  assert (repair (quoted (high ^ high ^ "x")) = quoted (replacement ^ replacement ^ "x"));
  pass "lone low, unpaired tail, and doubled high surrogates each become the replacement";

  (* literal backslash text is NOT an escape: backslash-backslash-ud83d is an
     escaped backslash followed by five plain characters *)
  let looks_like_surrogate = quoted "literal \\\\ud83d text" in
  assert (repair looks_like_surrogate = looks_like_surrogate);
  pass "escaped-backslash text that merely looks like a surrogate survives";

  (* the trap that makes pre-parse repair mandatory: Yojson ACCEPTS a lone
     low surrogate and produces invalid UTF-8 — it never reaches the
     on-failure fallback. Pin the hazard and the repaired outcome. *)
  (match Yojson.Basic.from_string (quoted low) with
  | `String accepted -> assert (not (String.is_valid_utf_8 accepted))
  | _unexpected -> assert false);
  (match Yojson.Basic.from_string (repair (quoted low)) with
  | `String repaired_value ->
    assert (String.is_valid_utf_8 repaired_value);
    assert (repaired_value = "\239\191\189")
  | _unexpected -> assert false);
  pass "a lone low surrogate parses into invalid utf-8 unless repaired first";

  (* neighbours of a lone half: only the lone half is replaced, everything around it survives *)
  let high_then_ordinary = quoted (high ^ esc 0x41) in
  let high_then_cut_low = "\"" ^ high ^ "\\udc" in
  let low_then_high = quoted (low ^ high) in
  let escaped_backslash_then_high = quoted ("\\\\" ^ high) in
  let cut_escape_at_end = "\"x\\ud8" in
  assert (repair high_then_ordinary = quoted (replacement ^ esc 0x41));
  assert (repair high_then_cut_low = "\"" ^ replacement ^ "\\udc");
  assert (repair low_then_high = quoted (replacement ^ replacement));
  assert (repair escaped_backslash_then_high = quoted ("\\\\" ^ replacement));
  assert (repair cut_escape_at_end = cut_escape_at_end);
  pass "a lone half next to an ordinary escape, a cut half, a reversed pair or an escaped backslash is replaced alone";

  (* the scan before parsing flags a lone half exactly when the repair changes the text *)
  let has_lone_surrogate raw =
    match Cdp_json.scan_before_parsing ~depth_limit:10 raw with
    | Too_deep -> failwith "these texts are shallow"
    | Fits { has_lone_surrogate; longest_string = _ } -> has_lone_surrogate
  in
  List.iter
    (fun raw -> assert (Bool.equal (has_lone_surrogate raw) (not (String.equal (repair raw) raw))))
    [
      high_then_ordinary;
      high_then_cut_low;
      low_then_high;
      escaped_backslash_then_high;
      cut_escape_at_end;
      quoted (high ^ low);
      quoted "\\uD83D\\uDE00";
      quoted low;
      "\"x" ^ high;
      quoted (high ^ high ^ "x");
      quoted "literal \\\\ud83d text";
      quoted (esc 0x4e2d);
    ];
  pass "the pre-parse scan and the repair agree on which texts hold a lone surrogate";

  (* clean input comes back without a copy — the repair is free to run on
     every message *)
  let untouched = {|{"id":1,"result":{"value":"plain"}}|} in
  assert (repair untouched == untouched);
  pass "input without surrogate escapes is returned physically unchanged";

  (* basic_of_safe: integers past OCaml's 63 bits become floats; everything
     that fits stays exactly what it was *)
  let convert text = Cdp_json.basic_of_safe (Yojson.Safe.from_string text) in
  assert (convert "4611686018427387904" = `Float (2. ** 62.));
  assert (convert "-4611686018427387905" = `Float (-.(2. ** 62.) -. 1.));
  assert (convert "4611686018427387903" = `Int max_int);
  assert (
    convert {|{"big":9007199254740993,"small":1,"text":"9223372036854775807"}|}
    = `Assoc [ "big", `Int 9007199254740993; "small", `Int 1; "text", `String "9223372036854775807" ]);
  (match Yojson.Basic.from_string "4611686018427387904" with
  | exception Yojson.Json_error _overflow -> ()
  | _parsed -> assert false);
  pass "integers past 63 bits convert to floats; smaller ones and strings are untouched";

  print_endline "all repair tests passed"
