(* Sample.of_source: a cycle through a required field raises Required_field_cycle, an optional one is left out,
   and any other error stays a plain Failure, so it is never mistaken for a skipped check *)

let pass name = Printf.printf "PASS %s\n" name

let index_types raw =
  let domain = Cdp_gen.Model.Domain.of_string (Printf.sprintf {|{"domain":"Demo","types":[%s]}|} raw) in
  Cdp_gen.Model.Type_index.of_domains [ domain ]

let build_sample ~type_index id = Cdp_gen.Sample.of_source ~type_index (Type { domain = "Demo"; id })

let () =
  let type_index = index_types {|{"id":"Chain","type":"object","properties":[{"name":"next","$ref":"Chain"}]}|} in
  match build_sample ~type_index "Chain" with
  | exception Cdp_gen.Sample.Required_field_cycle _reason -> pass "a required cycle raises Required_field_cycle"
  | sample -> failwith ("a required cycle must not get a sample, got " ^ Yojson.Safe.to_string sample)

let () =
  let type_index =
    index_types {|{"id":"Node","type":"object","properties":[{"name":"parent","$ref":"Node","optional":true}]}|}
  in
  match build_sample ~type_index "Node" with
  | `Assoc [] -> pass "an optional cycle is left out of the sample"
  | sample -> failwith ("an optional cycle must give {}, got " ^ Yojson.Safe.to_string sample)

let () =
  let type_index =
    index_types {|{"id":"Holder","type":"object","properties":[{"name":"thing","$ref":"Missing","optional":true}]}|}
  in
  match build_sample ~type_index "Holder" with
  | exception Failure message when String.equal message "cdp-gen: sample synthesis: unknown type Demo.Missing" ->
    pass "an unknown type in an optional field is a plain Failure, not a left-out field"
  | exception Cdp_gen.Sample.Required_field_cycle _reason -> failwith "an unknown type must not look like a cycle"
  | sample -> failwith ("an unknown type must not get a sample, got " ^ Yojson.Safe.to_string sample)
