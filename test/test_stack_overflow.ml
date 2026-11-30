(* Its own process: OCaml 5 never shrinks a stack, so a lower stack_limit only works before anything nested deeply. *)

let () =
  Gc.set { (Gc.get ()) with stack_limit = 4096 };
  let parse_result = Cdp.Envelope.parse_string (String.make 9_000 '[' ^ String.make 9_000 ']') in
  assert (parse_result = Error "cdp: message is nested too deeply");
  print_endline "PASS parse_string returns an Error, never raises, when the stack overflows below the depth limit"
