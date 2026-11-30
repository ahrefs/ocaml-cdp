(* File writing for generate, roundtrip and fetch.
   - write next to the target, then rename
   - remove only files this generator wrote earlier *)

let read_file path =
  let input = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in input)
    (fun () -> String.trim (really_input_string input (in_channel_length input)))

let remove_if_exists path =
  match Sys.file_exists path with
  | false -> ()
  | true -> Sys.remove path

(* cleanup after a failure: a file that cannot be removed must not hide the first error *)
let remove_quietly path =
  match remove_if_exists path with
  | () -> ()
  | exception Sys_error _already_gone_or_unremovable -> ()

(* a file next to its target under a unique name, created by this run, not yet renamed into place *)
module Staged_file : sig
  type t = private {
    target_path : string; (* "lib/cdp_page.ml" *)
    temporary_path : string; (* "lib/cdp_page.ml.3fa9c1.tmp" *)
  }

  (* writes contents to a new temporary file; on failure nothing is left *)
  val create : target_path:string -> string -> t

  (* an empty temporary file for a command to write into *)
  val create_empty : target_path:string -> t

  (* renames the temporary file onto target_path; the error names target_path *)
  val commit : t -> unit

  (* removes the temporary file if it is still there; never raises *)
  val remove : t -> unit
end = struct
  type t = {
    target_path : string;
    temporary_path : string;
  }

  let random_state = lazy (Random.State.make_self_init ())

  type opened_temporary = {
    path : string;
    output : out_channel;
  }

  (* creates target_path.<random>.tmp with the usual permissions (0666 minus umask); a name already taken is retried *)
  let rec open_unique_temporary ~attempts_left target_path =
    let suffix = random_state |> Lazy.force |> Random.State.bits in
    let path = Printf.sprintf "%s.%06x.tmp" target_path suffix in
    match open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_text ] 0o666 path with
    | output -> { path; output }
    | exception Sys_error _ when attempts_left > 0 && Sys.file_exists path ->
      open_unique_temporary ~attempts_left:(attempts_left - 1) target_path

  let create ~target_path contents =
    let { path = temporary_path; output } = open_unique_temporary ~attempts_left:100 target_path in
    match
      output_string output contents;
      close_out output
    with
    | () -> { target_path; temporary_path }
    | exception error ->
      close_out_noerr output;
      remove_quietly temporary_path;
      raise error

  let create_empty ~target_path = create ~target_path ""

  let commit { target_path; temporary_path } =
    match Sys.rename temporary_path target_path with
    | () -> ()
    | exception Sys_error reason -> raise (Sys_error (target_path ^ ": " ^ reason))

  let remove { target_path = _; temporary_path } = remove_quietly temporary_path
end

let write_file path contents =
  let staged_file = Staged_file.create ~target_path:path contents in
  match Staged_file.commit staged_file with
  | () -> ()
  | exception error ->
    Staged_file.remove staged_file;
    raise error

let remove_staged_files staged = List.iter Staged_file.remove staged

(* set by the Ctrl-C and SIGTERM handlers of run_deferring_interrupts *)
let interrupted = Atomic.make false

let stop_if_interrupted () =
  match Atomic.get interrupted with
  | false -> ()
  | true -> raise Sys.Break

(* runs action with Ctrl-C and SIGTERM only noted, then raises Sys.Break if one came; a signal set to ignored stays ignored *)
let run_deferring_interrupts action =
  Atomic.set interrupted false;
  let note_interrupt = Sys.Signal_handle (fun _signal -> Atomic.set interrupted true) in
  let defer signal =
    let previous = Sys.signal signal note_interrupt in
    (match previous with
    | Sys.Signal_ignore -> Sys.set_signal signal Sys.Signal_ignore
    | Sys.Signal_default | Sys.Signal_handle _ -> ());
    previous
  in
  let previous_sigint = defer Sys.sigint in
  let previous_sigterm = defer Sys.sigterm in
  let restore () =
    Sys.set_signal Sys.sigint previous_sigint;
    Sys.set_signal Sys.sigterm previous_sigterm
  in
  match Fun.protect action ~finally:restore with
  | result ->
    stop_if_interrupted ();
    result
  | exception error ->
    stop_if_interrupted ();
    raise error

(* stages each item in order; a failure or an interrupt removes the files already staged *)
let stage_all ~stage items =
  let rec stage_remaining ~staged remaining =
    match remaining with
    | [] -> List.rev staged
    | item :: rest ->
    match
      stop_if_interrupted ();
      stage item
    with
    | staged_file -> stage_remaining ~staged:(staged_file :: staged) rest
    | exception error ->
      remove_staged_files staged;
      raise error
  in
  stage_remaining ~staged:[] items

(* renames each staged file into place; a failure removes only the ones not yet renamed *)
let rec commit_remaining staged =
  match staged with
  | [] -> ()
  | staged_file :: rest ->
  match Staged_file.commit staged_file with
  | () -> commit_remaining rest
  | exception error ->
    remove_staged_files staged;
    raise error

(* renames every staged file into place, or removes them all if an interrupt came first *)
let commit_all staged =
  match stop_if_interrupted () with
  | () -> commit_remaining staged
  | exception error ->
    remove_staged_files staged;
    raise error

let write_all ~outdir (files : Model.Output_file.t list) =
  files
  |> stage_all ~stage:(fun (file : Model.Output_file.t) ->
    Staged_file.create ~target_path:(Filename.concat outdir file.name) file.contents)
  |> commit_all

let generated_header_prefix = "(* Generated by cdp-gen"

(* a directory or a file that cannot be opened is not ours *)
let is_generated_file path =
  match Sys.is_directory path with
  | exception Sys_error _vanished -> false
  | true -> false
  | false ->
  match open_in path with
  | exception Sys_error _unreadable -> false
  | input ->
    Fun.protect
      ~finally:(fun () -> close_in_noerr input)
      (fun () ->
        match input_line input with
        | first_line -> String.starts_with ~prefix:generated_header_prefix first_line
        | exception End_of_file -> false)

(* names of the generated cdp_*.ml files in outdir that this run does not produce *)
let find_stale ~outdir ~(fresh : Model.Output_file.t list) =
  let fresh_names = List.map (fun (file : Model.Output_file.t) -> file.name) fresh in
  let is_stale name =
    String.starts_with ~prefix:"cdp_" name
    && Filename.check_suffix name ".ml"
    && (not (List.exists (String.equal name) fresh_names))
    && is_generated_file (Filename.concat outdir name)
  in
  Sys.readdir outdir |> Array.to_list |> List.filter is_stale |> List.sort String.compare

let remove_stale ~outdir stale_names = List.iter (fun name -> Sys.remove (Filename.concat outdir name)) stale_names
