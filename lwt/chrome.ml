(* Launching a local headless Chrome and finding its WebSocket address.
   Chrome announces "DevTools listening on ws://..." on stderr; we start it
   with --remote-debugging-port=0 (pick any free port) and read that line. *)

type t = {
  ws_url : string;
  kill : unit -> unit Lwt.t;
}

type launch_error =
  | Executable_not_found of string
  | Announce_timeout of {
      timeout : float;
      stderr : string list;
    }
  | Exited_early of { stderr : string list }

exception Launch_failed of launch_error

let stderr_hint stderr =
  match stderr with
  | [] -> ""
  | lines -> "; stderr: " ^ String.concat " | " lines

let () =
  Printexc.register_printer (function
    | Launch_failed (Executable_not_found executable) ->
      Some (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: executable %S not found" executable)
    | Launch_failed (Announce_timeout { timeout; stderr }) ->
      Some
        (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: no DevTools announcement within %gs%s" timeout
           (stderr_hint stderr))
    | Launch_failed (Exited_early { stderr }) ->
      Some
        (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: chrome exited before announcing a DevTools address%s"
           (stderr_hint stderr))
    | _other_exception -> None)

let default_executable =
  match Sys.getenv_opt "CDP_CHROME" with
  | Some path -> path
  | None -> "google-chrome"

(* the default executable is a PATH name, not a path: without this pre-spawn
   check a missing binary folds into Exited_early *)
let executable_exists executable =
  match String.contains executable '/' with
  | true -> Sys.file_exists executable
  | false ->
    let path_entries = String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH")) in
    List.exists (fun dir -> dir <> "" && Sys.file_exists (Filename.concat dir executable)) path_entries

let random_state = lazy (Random.State.make_self_init ())
let random_suffix_bound = 0x10000000
let owner_only_permissions = 0o700

(* atomic mkdir keeps the profile private on a shared temp dir and cannot be
   hijacked by a pre-created directory *)
let rec create_profile_dir ~attempts_left =
  let name = Printf.sprintf "cdp-chrome-%08x" (Random.State.int (Lazy.force random_state) random_suffix_bound) in
  let temp_dir =
    match Filename.is_relative (Filename.get_temp_dir_name ()) with
    | false -> Filename.get_temp_dir_name ()
    | true -> Filename.concat (Sys.getcwd ()) (Filename.get_temp_dir_name ())
  in
  let path = Filename.concat temp_dir name in
  try
    Unix.mkdir path owner_only_permissions;
    path
  with Unix.Unix_error (Unix.EEXIST, _mkdir, _path) ->
    (match attempts_left with
    | 0 -> failwith "cdp-lwt: could not create a fresh Chrome profile directory in the temp dir"
    | tries_remaining -> create_profile_dir ~attempts_left:(tries_remaining - 1))

let rec remove_tree path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
    Array.iter
      (fun entry ->
        try remove_tree (Filename.concat path entry) with Unix.Unix_error (Unix.ENOENT, _entry, _gone) -> ())
      (Sys.readdir path);
    Unix.rmdir path
  | _file_or_link -> Unix.unlink path

(* Chrome logs to its pipes for its whole life; a pipe holds ~64KB, and once
   it fills, Chrome's next write BLOCKS — the entire browser freezes. So both
   pipes must be read forever, and the output discarded. *)
let close_quietly channel = try%lwt Lwt_io.close channel with _already_closed -> Lwt.return_unit

let rec drain channel =
  match%lwt Lwt_io.read ~count:4096 channel with
  | "" -> close_quietly channel (* EOF: Chrome is gone, free the pipe *)
  | _discarded -> drain channel
  | exception _closed_by_kill -> Lwt.return_unit

let announcement_prefix = "DevTools listening on "
let stderr_tail_limit = 10

let rec read_announcement ~recent stderr_channel =
  let%lwt line = Lwt_io.read_line stderr_channel in
  match String.length line >= String.length announcement_prefix with
  | true when String.sub line 0 (String.length announcement_prefix) = announcement_prefix ->
    Lwt.return
      (String.sub line (String.length announcement_prefix) (String.length line - String.length announcement_prefix))
  | _not_the_announcement ->
    recent := line :: List.filteri (fun index _kept -> index < stderr_tail_limit - 1) !recent;
    read_announcement ~recent stderr_channel

(* whether [needle] occurs in [text], e.g. a profile path in a command line *)
let contains ~needle text =
  let needle_length = String.length needle in
  let rec matches_at ~start ~offset =
    match offset = needle_length with
    | true -> true
    | false ->
    match Char.equal text.[start + offset] needle.[offset] with
    | false -> false
    | true -> matches_at ~start ~offset:(offset + 1)
  in
  let rec search_from start =
    match start + needle_length > String.length text with
    | true -> false
    | false ->
    match matches_at ~start ~offset:0 with
    | true -> true
    | false -> search_from (start + 1)
  in
  search_from 0

(* pid and command line of every other process, from /proc on Linux, else from ps when it runs; none without either.
   The library never depends on ps: many Linux images have none *)
type running_process = {
  pid : int;
  (* arguments joined with spaces, with one more space at the end, e.g. "chrome --user-data-dir=/tmp/x " *)
  command_line : string;
}

let read_proc_command_line pid =
  match In_channel.with_open_bin (Filename.concat (Filename.concat "/proc" pid) "cmdline") In_channel.input_all with
  | exception Sys_error _gone -> None
  | command_line ->
    let spaced =
      String.map
        (fun character ->
          match character with
          | '\000' -> ' '
          | other -> other)
        command_line
    in
    Some { pid = int_of_string pid; command_line = spaced ^ " " }

let list_processes_from_proc () =
  Sys.readdir "/proc"
  |> Array.to_list
  |> List.filter (fun entry ->
    entry <> "" && String.for_all (fun character -> character >= '0' && character <= '9') entry)
  |> List.filter_map read_proc_command_line

let list_processes_from_ps () =
  match Unix.open_process_args_in "ps" [| "ps"; "-axww"; "-o"; "pid="; "-o"; "args=" |] with
  | exception Unix.Unix_error (_no_ps, _call, _argument) -> []
  | output ->
    let rec collect found =
      match input_line output with
      | exception End_of_file -> found
      | line ->
        let line = String.trim line in
        (match String.index_opt line ' ' with
        | None -> collect found
        | Some space ->
        match int_of_string_opt (String.sub line 0 space) with
        | None -> collect found
        | Some pid -> collect ({ pid; command_line = String.sub line space (String.length line - space) ^ " " } :: found))
    in
    let found = collect [] in
    (match Unix.close_process_in output with
    | Unix.WEXITED 0 -> found
    | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> [])

(* none when listing fails: teardown carries on without the leftover hunt *)
let list_other_processes () =
  let processes =
    match Sys.file_exists "/proc/self/cmdline" with
    | true -> (try list_processes_from_proc () with Sys_error _ | Unix.Unix_error _ | Failure _ -> [])
    | false -> list_processes_from_ps ()
  in
  let own_pid = Unix.getpid () in
  List.filter (fun { pid; command_line = _ } -> pid <> own_pid) processes

(* the Chrome processes still using [profile_dir]: Chrome's helpers carry it as a whole --user-data-dir argument, and the
   crash reporter as its dump folder; "/tmp/cdp-chrome-3fa9c1d2-backup" is not "/tmp/cdp-chrome-3fa9c1d2".
   chrome-headless-shell's helpers carry neither and are not found here; they exit within moments of the browser *)
let find_processes_using ~profile_dir =
  let needles = [ "--user-data-dir=" ^ profile_dir ^ " "; "--database=" ^ profile_dir ^ "/" ] in
  list_other_processes ()
  |> List.filter (fun { pid = _; command_line } -> List.exists (fun needle -> contains ~needle command_line) needles)

(* teardown never raises: a process already gone or not ours to signal is fine *)
let signal_quietly pid signal =
  match Unix.kill pid signal with
  | () -> ()
  | exception Unix.Unix_error (_error, _call, _argument) -> ()

let kill_processes_using ~profile_dir =
  let found = find_processes_using ~profile_dir in
  List.iter (fun { pid; command_line = _ } -> signal_quietly pid Sys.sigkill) found;
  List.length found

(* kills what is left of a stopped Chrome, like chromedp: again and again until three passes in a row find nothing, at
   most for 2s, so no helper can write into the profile after it is removed *)
let kill_leftovers ~profile_dir =
  let deadline = Unix.gettimeofday () +. 2.0 in
  let rec pass ~quiet_passes =
    match quiet_passes >= 3 || Unix.gettimeofday () >= deadline with
    | true -> Lwt.return_unit
    | false ->
      let killed = kill_processes_using ~profile_dir in
      let%lwt () = Lwt_unix.sleep 0.01 in
      pass
        ~quiet_passes:
          (match killed with
          | 0 -> quiet_passes + 1
          | _some_killed -> 0)
  in
  pass ~quiet_passes:0

(* Chrome writes crash dumps under the user's own Chrome folder unless told otherwise, e.g. ~/.config/google-chrome;
   this points them into the profile, removed with it. A location the program chose itself is kept *)
let environment_for ~profile_dir ~extra_args =
  let environment = Unix.environment () in
  let has_own_dump_location =
    Option.is_some (Sys.getenv_opt "BREAKPAD_DUMP_LOCATION")
    || List.exists (String.starts_with ~prefix:"--breakpad-dump-location") extra_args
  in
  match has_own_dump_location with
  | true -> environment
  | false -> Array.append [| "BREAKPAD_DUMP_LOCATION=" ^ Filename.concat profile_dir "Crash Reports" |] environment

(* a Chrome whose profile is not removed yet *)
type launched_browser = {
  process : Lwt_process.process_full;
  profile_dir : string;
  (* the process that launched it: a child the program forks later must never touch its parent's Chrome *)
  owner_pid : int;
}

(* launch number -> browser, until kill removed its profile; the exit hook cleans up the rest, e.g. when the program
   ends without calling kill *)
let launched_browsers : (int, launched_browser) Hashtbl.t = Hashtbl.create 4

let launch_count = ref 0

let kill_launched_browsers () =
  Hashtbl.iter
    (fun _launch_number { process; profile_dir; owner_pid } ->
      match owner_pid = Unix.getpid () with
      | false -> ()
      | true ->
        (try process#kill Sys.sigkill with Unix.Unix_error _ -> ());
        (* a few short passes, since a helper still dying can write into the folder while it is removed *)
        let rec clean_up ~attempts_left =
          let (_killed : int) = kill_processes_using ~profile_dir in
          match remove_tree profile_dir with
          | () -> ()
          | exception Unix.Unix_error (Unix.ENOENT, _call, _path) -> ()
          | exception (Unix.Unix_error _ | Sys_error _) ->
          match attempts_left with
          | 0 -> ()
          | tries_remaining ->
            Unix.sleepf 0.05;
            clean_up ~attempts_left:(tries_remaining - 1)
        in
        clean_up ~attempts_left:10)
    launched_browsers

(* at the first launch, so it runs before exit hooks the program registered earlier, e.g. one that removes the temp dir
   holding the profiles *)
let registering_exit_hook = lazy (at_exit kill_launched_browsers)

let launch ?(executable = default_executable) ?(no_sandbox = false) ?(headless = true) ?(timeout = 15.0) ?(port = 0)
  ?(extra_args = []) () : t Lwt.t =
  match executable_exists executable with
  | false -> Lwt.fail (Launch_failed (Executable_not_found executable))
  | true ->
    let profile_dir = create_profile_dir ~attempts_left:10 in
    let sandbox_arguments =
      match no_sandbox with
      | false -> []
      | true -> [ "--no-sandbox" ]
    in
    let headless_arguments =
      match headless with
      | false -> []
      | true -> [ "--headless" ]
    in
    let arguments =
      [ executable ]
      @ headless_arguments
      @ [ "--remote-debugging-port=" ^ string_of_int port ]
      @ sandbox_arguments
      (* no crash reporting where Chrome honors these, like Chrome for Testing; Chrome stable still writes dumps, into
         the profile through BREAKPAD_DUMP_LOCATION *)
      @ [ "--disable-breakpad"; "--disable-crash-reporter" ]
      @ [ "--user-data-dir=" ^ profile_dir; "about:blank" ]
      @ extra_args
    in
    let process =
      Lwt_process.open_process_full ~env:(environment_for ~profile_dir ~extra_args) ("", Array.of_list arguments)
    in
    Lazy.force registering_exit_hook;
    incr launch_count;
    let launch_number = !launch_count in
    let owner_pid = Unix.getpid () in
    Hashtbl.replace launched_browsers launch_number { process; profile_dir; owner_pid };
    (* stdin is never used; stdout is drained from the start, stderr after the announcement was read from it (below) *)
    Lwt.async (fun () -> close_quietly process#stdin);
    Lwt.async (fun () -> drain process#stdout);
    (* SIGTERM, SIGKILL if Chrome is still up after 2s, then any helper still using the profile, then the profile *)
    let stop_process_and_remove_profile () =
      match owner_pid = Unix.getpid () with
      | false -> Lwt.return_unit (* a child the program forked never touches its parent's Chrome *)
      | true ->
        (* process#kill signals only a browser that was not reaped yet, so never a reused pid *)
        (try process#kill Sys.sigterm with Unix.Unix_error _ -> ());
        let exited =
          let%lwt (_status : Unix.process_status) = Lwt.protected process#status in
          Lwt.return `Exited
        in
        let deadline =
          let%lwt () = Lwt_unix.sleep 2.0 in
          Lwt.return `Still_running
        in
        let%lwt outcome = Lwt.pick [ exited; deadline ] in
        (match outcome with
        | `Exited -> ()
        | `Still_running -> try process#kill Sys.sigkill with Unix.Unix_error _ -> ());
        (* a Chrome we may not signal could live on: stop waiting after 5s more and clean up what we can *)
        let%lwt () = Lwt.pick [ Lwt.map ignore (Lwt.protected process#close); Lwt_unix.sleep 5.0 ] in
        let%lwt () = kill_leftovers ~profile_dir in
        (* a file being written while the folder is removed can still fail it: retry briefly. Teardown must not
           raise; the worst case is a leftover private dir *)
        let rec remove_profile ~attempts_left =
          match remove_tree profile_dir with
          | () -> Lwt.return_unit
          (* already removed, e.g. by the exit hook *)
          | exception Unix.Unix_error (Unix.ENOENT, _call, _path) -> Lwt.return_unit
          | exception (Unix.Unix_error _ | Sys_error _) ->
          match attempts_left with
          | 0 -> Lwt.return_unit
          | tries_remaining ->
            let%lwt () = Lwt_unix.sleep 0.1 in
            remove_profile ~attempts_left:(tries_remaining - 1)
        in
        let%lwt () = remove_profile ~attempts_left:20 in
        Hashtbl.remove launched_browsers launch_number;
        Lwt.return_unit
    in
    (* a second kill, e.g. by with_launch after the callback already killed, waits for the first one *)
    let stopping = lazy (stop_process_and_remove_profile ()) in
    (* each caller gets its own protected promise, so cancelling one wait never stops the shared shutdown *)
    let kill () = Lwt.protected (Lazy.force stopping) in
    let recent_stderr = ref [] in
    let announcement =
      let%lwt ws_url = read_announcement ~recent:recent_stderr process#stderr in
      Lwt.return (`Announced ws_url)
    in
    let deadline =
      let%lwt () = Lwt_unix.sleep timeout in
      Lwt.return `Deadline
    in
    (match%lwt Lwt.pick [ announcement; deadline ] with
    | `Announced ws_url ->
      Lwt.async (fun () -> drain process#stderr);
      Lwt.return { ws_url; kill }
    | `Deadline ->
      let%lwt () = kill () in
      Lwt.fail (Launch_failed (Announce_timeout { timeout; stderr = List.rev !recent_stderr }))
    | exception End_of_file ->
      let%lwt () = kill () in
      Lwt.fail (Launch_failed (Exited_early { stderr = List.rev !recent_stderr }))
    | exception failure ->
      let%lwt () = kill () in
      Lwt.fail failure)

let with_launch ?executable ?no_sandbox ?headless ?timeout ?port ?extra_args callback =
  let%lwt chrome = launch ?executable ?no_sandbox ?headless ?timeout ?port ?extra_args () in
  Lwt.finalize (fun () -> callback chrome) (fun () -> chrome.kill ())
