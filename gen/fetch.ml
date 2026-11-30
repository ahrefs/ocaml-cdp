(* downloads a protocol snapshot with curl and tar, which every OCaml setup has: opam itself downloads through them *)

let protocol_files = [ "browser_protocol.json"; "js_protocol.json" ]

(* the JSONs are BSD-3-Clause: shipping them means shipping this license next to them *)
let license_file = "LICENSE"

(* written by fetch, read by generate to stamp the revision into every header *)
let revision_filename = "REVISION"

let check_tool name =
  match Sys.command (Printf.sprintf "command -v %s > /dev/null 2>&1" name) with
  | 0 -> ()
  | _missing ->
    failwith
      (Printf.sprintf "cdp-gen: `%s` is required by fetch but was not found on this machine; please install it" name)

let run_command ~context command =
  Output_dir.stop_if_interrupted ();
  let exit_code = Sys.command command in
  Output_dir.stop_if_interrupted ();
  match exit_code with
  | 0 -> ()
  | exit_code -> failwith (Printf.sprintf "cdp-gen: %s failed (exit %d): %s" context exit_code command)

let download ~url ~destination =
  run_command ~context:(Printf.sprintf "downloading %s" url)
    (Printf.sprintf "curl -sfL --connect-timeout 15 --max-time 300 %s -o %s" (Filename.quote url)
       (Filename.quote destination))

module Revision : sig
  (* always digits like "1680125" *)
  type t = private string

  val of_string : string -> t
  val request_latest : unit -> t
  val to_string : t -> string
  val to_tarball_url : t -> string
end = struct
  type t = string

  let of_string text =
    let is_all_digits =
      match text with
      | "" -> false
      | _not_empty -> String.for_all Naming.is_digit text
    in
    match is_all_digits with
    | true -> text
    | false -> failwith (Printf.sprintf "cdp-gen: revision must be a number (like 1680125), got %S" text)

  (* npm publishes the protocol as devtools-protocol@0.0.<revision> *)
  let request_latest () =
    let registry_response = Filename.temp_file "cdp_gen_registry" ".json" in
    Fun.protect
      ~finally:(fun () -> Output_dir.remove_quietly registry_response)
      (fun () ->
        let latest_version_url = "https://registry.npmjs.org/devtools-protocol/latest" in
        download ~url:latest_version_url ~destination:registry_response;
        let version =
          Yojson.Safe.Util.member "version" (Yojson.Safe.from_file registry_response) |> Yojson.Safe.Util.to_string
        in
        match String.split_on_char '.' version with
        | [ "0"; "0"; revision ] -> of_string revision
        | _unexpected_format -> failwith ("cdp-gen: unexpected npm version: " ^ version))

  let to_string revision = revision

  let to_tarball_url revision =
    Printf.sprintf "https://registry.npmjs.org/devtools-protocol/-/devtools-protocol-0.0.%s.tgz" revision
end

(* "package/LICENSE", "package/json/browser_protocol.json", ... *)
let paths_in_tarball =
  Filename.concat "package" license_file :: List.map (Filename.concat "package/json") protocol_files

(* extracts one file next to its target under a unique name; a failed extraction leaves nothing *)
let extract ~outdir ~tarball path_in_tarball =
  let filename = Filename.basename path_in_tarball in
  let staged_file = Output_dir.Staged_file.create_empty ~target_path:(Filename.concat outdir filename) in
  match
    run_command
      ~context:(Printf.sprintf "extracting %s" filename)
      (Printf.sprintf "tar -xzOf %s %s >| %s" (Filename.quote tarball) (Filename.quote path_in_tarball)
         (Filename.quote staged_file.temporary_path))
  with
  | () -> staged_file
  | exception error ->
    Output_dir.Staged_file.remove staged_file;
    raise error

let is_protocol_file (staged_file : Output_dir.Staged_file.t) =
  let filename = staged_file.target_path |> Filename.basename in
  List.exists (String.equal filename) protocol_files

(* the extracted file must be a real protocol definition, not a truncated download or an error page *)
let check_protocol_json (staged_file : Output_dir.Staged_file.t) =
  let filename = Filename.basename staged_file.target_path in
  match Yojson.Safe.from_file staged_file.temporary_path with
  | exception Yojson.Json_error _parse_error ->
    failwith (Printf.sprintf "cdp-gen: downloaded %s is not valid JSON" filename)
  | json ->
  match Yojson.Safe.Util.member "domains" json with
  | `List (_ :: _) -> ()
  | _no_domains -> failwith (Printf.sprintf "cdp-gen: downloaded %s does not look like a protocol definition" filename)

let choose_revision ~requested_revision =
  match requested_revision with
  | None -> Revision.request_latest ()
  | Some given -> Revision.of_string given

let stage_revision ~outdir revision =
  let contents = Printf.sprintf "r%s\n" (Revision.to_string revision) in
  Output_dir.Staged_file.create ~target_path:(Filename.concat outdir revision_filename) contents

(* downloads the tarball, extracts and checks the files, then renames them and REVISION into place together *)
let download_and_publish ~outdir revision =
  let url = Revision.to_tarball_url revision in
  let tarball = Filename.temp_file "cdp_gen_protocol" ".tgz" in
  Fun.protect
    ~finally:(fun () -> Output_dir.remove_quietly tarball)
    (fun () ->
      download ~url ~destination:tarball;
      let extracted_files = Output_dir.stage_all ~stage:(extract ~outdir ~tarball) paths_in_tarball in
      let staged_files =
        match
          extracted_files |> List.filter is_protocol_file |> List.iter check_protocol_json;
          stage_revision ~outdir revision
        with
        | staged_revision -> extracted_files @ [ staged_revision ]
        | exception error ->
          Output_dir.remove_staged_files extracted_files;
          raise error
      in
      Output_dir.commit_all staged_files)

let fetch ~outdir ~requested_revision =
  check_tool "curl";
  check_tool "tar";
  let revision =
    Output_dir.run_deferring_interrupts (fun () ->
      let revision = choose_revision ~requested_revision in
      download_and_publish ~outdir revision;
      revision)
  in
  Printf.printf "fetched protocol r%s into %s/\n" (Revision.to_string revision) outdir
