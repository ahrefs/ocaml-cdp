(* Launching a local Chrome: launch talks to it over a pipe, launch_with_port reads its DevTools address from stderr *)

module Port_launch = struct
  type t = {
    ws_url : string;
    kill : unit -> unit Lwt.t;
  }
end

type t = {
  transport : Transport.t;
  kill : unit -> unit Lwt.t;
}

type launch_error =
  | Executable_not_found of string
  | Start_timeout of {
      timeout : float;
      stderr : string list;
    }
  | Exited_early of {
      stderr : string list;
      exit_status : Unix.process_status option;
    }

exception Launch_failed of launch_error

let stderr_hint stderr =
  match stderr with
  | [] -> ""
  | lines -> "; stderr: " ^ String.concat " | " lines

let () =
  Printexc.register_printer (function
    | Launch_failed (Executable_not_found executable) ->
      Some (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: executable %S not found" executable)
    | Launch_failed (Start_timeout { timeout; stderr }) ->
      Some
        (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: Chrome was not ready within %gs%s" timeout (stderr_hint stderr))
    | Launch_failed (Exited_early { stderr; exit_status = None | Some (Unix.WSIGNALED _ | Unix.WSTOPPED _) }) ->
      Some (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: Chrome exited before it was ready%s" (stderr_hint stderr))
    | Launch_failed (Exited_early { stderr; exit_status = Some (Unix.WEXITED code) }) ->
      Some
        (Printf.sprintf "Cdp_lwt.Chrome.Launch_failed: Chrome exited with code %d before it was ready%s" code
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

(* "a/b" -> "/srv/a/b" when the working folder is /srv; an absolute path stays as it is *)
let make_absolute_path path =
  match Filename.is_relative path with
  | false -> path
  | true -> Filename.concat (Sys.getcwd ()) path

(* atomic mkdir keeps the profile private on a shared temp dir and cannot be
   hijacked by a pre-created directory *)
let rec create_profile_dir ~attempts_left =
  let name = Printf.sprintf "cdp-chrome-%08x" (Random.State.int (Lazy.force random_state) random_suffix_bound) in
  let temp_dir = Filename.get_temp_dir_name () |> make_absolute_path in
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

(* "/tmp/./a//b/../c/" -> "/tmp/a/c"; a relative path starts at the working folder; links are not followed *)
let normalize_absolute_path path =
  let kept_names_last_first =
    make_absolute_path path
    |> String.split_on_char '/'
    |> List.fold_left
         (fun kept_names name ->
           match name with
           | "" | "." -> kept_names
           | ".." ->
             (match kept_names with
             | [] -> []
             | _last_name :: parent_names -> parent_names)
           | _other_name -> name :: kept_names)
         []
  in
  "/" ^ (kept_names_last_first |> List.rev |> String.concat "/")

module Stderr_follower = struct
  type t = {
    recent_lines : string list ref;
    announcement : string Lwt.t; (* the address after "DevTools listening on "; pending until that line comes *)
    ended : unit Lwt.t;
    mutable on_line : string -> unit; (* ignore once kill returned or was cancelled: later lines are read and dropped *)
  }

  let announcement_prefix = "DevTools listening on "
  let stderr_tail_limit = 10
  let stderr_end_wait_seconds = 1.0

  (* the bytes kept of one stderr line, e.g. of a huge console.log under --enable-logging=stderr; the rest is dropped *)
  let stderr_line_limit = 4096

  (* "a" for "a\r" *)
  let drop_trailing_carriage_return text =
    match String.ends_with ~suffix:"\r" text with
    | false -> text
    | true -> String.sub text 0 (String.length text - 1)

  (* an exception from [on_line] goes to Lwt.async_exception_hook, and one from that hook is dropped *)
  let call_on_line ~on_line text =
    match on_line text with
    | () -> ()
    | exception line_failure ->
    match !Lwt.async_exception_hook line_failure with
    | () -> ()
    | exception _hook_failure -> ()

  (* reads Chrome's stderr for its whole life, so a full pipe never blocks Chrome *)
  let start ~on_line stderr_fd =
    let recent_lines = ref [] in
    let announcement, resolve_announcement = Lwt.wait () in
    let ended, resolve_ended = Lwt.wait () in
    let stderr_follower = { recent_lines; announcement; ended; on_line } in
    let line_buffer = Buffer.create 256 in
    let take_line () =
      let text = Buffer.contents line_buffer |> drop_trailing_carriage_return in
      Buffer.clear line_buffer;
      recent_lines := text :: List.filteri (fun index _kept -> index < stderr_tail_limit - 1) !recent_lines;
      (match Lwt.is_sleeping announcement && String.starts_with ~prefix:announcement_prefix text with
      | false -> ()
      | true ->
        let prefix_length = String.length announcement_prefix in
        String.sub text prefix_length (String.length text - prefix_length) |> Lwt.wakeup_later resolve_announcement);
      call_on_line ~on_line:stderr_follower.on_line text
    in
    let chunk = Bytes.create 4096 in
    let rec read_chunks () =
      match%lwt Lwt_unix.read stderr_fd chunk 0 (Bytes.length chunk) with
      | 0 ->
        (match Buffer.length line_buffer with
        | 0 -> ()
        | _unfinished_line -> take_line ());
        Lwt.return_unit
      | count ->
        for index = 0 to count - 1 do
          match Bytes.get chunk index with
          | '\n' -> take_line ()
          | character ->
          match Buffer.length line_buffer < stderr_line_limit with
          | false -> ()
          | true -> Buffer.add_char line_buffer character
        done;
        (* other Lwt work runs between two chunks, also while Chrome keeps the pipe full *)
        let%lwt () = Lwt.pause () in
        read_chunks ()
    in
    (* a failed read or close, even a cancelled one, ends the stream: an exception out of Lwt.async exits the program *)
    Lwt.async (fun () ->
      let%lwt () = try%lwt read_chunks () with _read_failed -> Lwt.return_unit in
      let%lwt () = try%lwt Lwt_unix.close stderr_fd with _close_failed -> Lwt.return_unit in
      Lwt.wakeup_later resolve_ended ();
      Lwt.return_unit);
    stderr_follower

  (* the last lines Chrome wrote to stderr, oldest first *)
  let read_tail stderr_follower = List.rev !(stderr_follower.recent_lines)

  (* waits until stderr ended, at most [seconds] *)
  let wait_for_end stderr_follower ~seconds = Lwt.pick [ Lwt.protected stderr_follower.ended; Lwt_unix.sleep seconds ]

  (* the stderr tail, after waiting at most 1 s for stderr to end *)
  let read_tail_after_kill stderr_follower =
    let%lwt () = wait_for_end stderr_follower ~seconds:stderr_end_wait_seconds in
    stderr_follower |> read_tail |> Lwt.return

  let stop_calling_on_line stderr_follower = stderr_follower.on_line <- ignore
end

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

(* none when listing fails: teardown carries on without the search for helpers *)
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
   this points them into the profile folder. A location the program chose itself is kept *)
let environment_for ~profile_dir ~extra_args =
  let environment = Unix.environment () in
  let has_own_dump_location =
    Option.is_some (Sys.getenv_opt "BREAKPAD_DUMP_LOCATION")
    || List.exists (String.starts_with ~prefix:"--breakpad-dump-location") extra_args
  in
  match has_own_dump_location with
  | true -> environment
  | false -> Array.append [| "BREAKPAD_DUMP_LOCATION=" ^ Filename.concat profile_dir "Crash Reports" |] environment

module Spawned_process = struct
  (* a started process; it is signalled only while [exit_status] is pending, so never after its pid may be reused *)
  type t = {
    pid : int;
    exit_status : Unix.process_status Lwt.t;
  }

  (* the fds the child gets as its 0, 1 and 2; spawn closes none of them *)
  type child_fds = {
    child_stdin : Unix.file_descr;
    child_stdout : Unix.file_descr;
    child_stderr : Unix.file_descr;
  }

  let is_running process = Lwt.is_sleeping process.exit_status

  let signal_if_running process signal =
    match is_running process with
    | false -> ()
    | true -> signal_quietly process.pid signal

  (* resolves once the process was reaped, also when waitpid failed, e.g. because the program reaped it itself *)
  let wait_for_exit process =
    match%lwt Lwt.protected process.exit_status with
    | (_status : Unix.process_status) -> Lwt.return_unit
    | exception _not_reaped_here -> Lwt.return_unit

  (* how the process ended, if it exits within [seconds]; None when it still runs then, or waitpid failed *)
  let wait_for_exit_status process ~seconds =
    let exited =
      match%lwt Lwt.protected process.exit_status with
      | status -> Lwt.return_some status
      | exception _not_reaped_here -> Lwt.return_none
    in
    let deadline =
      let%lwt () = Lwt_unix.sleep seconds in
      Lwt.return_none
    in
    Lwt.pick [ exited; deadline ]

  (* e.g. a pipe on fd 0 after the program closed its stdin: create_process leaves it as is, close-on-exec included *)
  let keep_open_in_child ~child_number fd =
    match fd = child_number with
    | false -> ()
    | true -> Unix.clear_close_on_exec fd

  (* spawns without fork, so it works after Domain.spawn *)
  let spawn ~program ~arguments ~environment { child_stdin; child_stdout; child_stderr } =
    keep_open_in_child ~child_number:Unix.stdin child_stdin;
    keep_open_in_child ~child_number:Unix.stdout child_stdout;
    keep_open_in_child ~child_number:Unix.stderr child_stderr;
    let pid = Unix.create_process_env program arguments environment child_stdin child_stdout child_stderr in
    { pid; exit_status = Lwt_unix.waitpid [] pid |> Lwt.map snd }
end

let close_fd_quietly fd =
  match Unix.close fd with
  | () -> ()
  | exception Unix.Unix_error (_error, _call, _argument) -> ()

(* a process whose stdin and stdout are /dev/null, and our end of its stderr *)
type process_with_stderr = {
  spawned : Spawned_process.t;
  stderr_reader : Unix.file_descr;
}

(* when a step raises, every fd opened here is closed before the error goes on *)
let spawn_with_stderr_pipe ~program ~arguments ~environment =
  let dev_null = Unix.openfile "/dev/null" [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
  match Unix.pipe ~cloexec:true () with
  | exception pipe_failure ->
    close_fd_quietly dev_null;
    raise pipe_failure
  | stderr_reader, stderr_writer ->
    let child_fds = { Spawned_process.child_stdin = dev_null; child_stdout = dev_null; child_stderr = stderr_writer } in
    (match Spawned_process.spawn ~program ~arguments ~environment child_fds with
    | exception spawn_failure ->
      List.iter close_fd_quietly [ dev_null; stderr_reader; stderr_writer ];
      raise spawn_failure
    | spawned ->
      List.iter close_fd_quietly [ dev_null; stderr_writer ];
      { spawned; stderr_reader })

type pipe_ends = {
  reader : Unix.file_descr;
  writer : Unix.file_descr;
}

(* a Chrome started over the pipe, and our ends of its three pipes *)
type process_with_pipes = {
  piped_process : Spawned_process.t;
  command_writer : Unix.file_descr; (* Chrome reads it as its fd 3 *)
  reply_reader : Unix.file_descr; (* Chrome writes it as its fd 4 *)
  log_reader : Unix.file_descr; (* Chrome's stderr *)
}

(* sh moves the command pipe from 0 to 3 and the reply pipe from 1 to 4, then execs Chrome in the same pid *)
let pipe_script = {|exec "$0" "$@" 3<&0 4>&1 0</dev/null 1>/dev/null|}

(* sh execs Chrome in the same pid; like execvp, it runs an executable text file with no #! line as a shell script *)
let port_script = {|exec "$0" "$@"|}

(* runs [chrome_arguments] through sh and pipe_script; when a step raises, every fd opened here is closed first *)
let spawn_with_pipes ~chrome_arguments ~environment =
  let opened_fds = ref [] in
  let open_pipe () =
    let reader, writer = Unix.pipe ~cloexec:true () in
    opened_fds := reader :: writer :: !opened_fds;
    { reader; writer }
  in
  match
    let commands = open_pipe () in
    let replies = open_pipe () in
    let log = open_pipe () in
    let piped_process =
      Spawned_process.spawn ~program:"/bin/sh"
        ~arguments:(Array.of_list ("/bin/sh" :: "-c" :: pipe_script :: chrome_arguments))
        ~environment
        { child_stdin = commands.reader; child_stdout = replies.writer; child_stderr = log.writer }
    in
    List.iter close_fd_quietly [ commands.reader; replies.writer; log.writer ];
    { piped_process; command_writer = commands.writer; reply_reader = replies.reader; log_reader = log.reader }
  with
  | process_with_pipes -> process_with_pipes
  | exception spawn_failure ->
    List.iter close_fd_quietly !opened_fds;
    raise spawn_failure

let profile_removal_attempts = 20

(* a file being written while the folder is removed can still fail it: retry briefly. Teardown must not raise; the worst
   case is a leftover private dir *)
let rec remove_profile ~profile_dir ~attempts_left =
  match remove_tree profile_dir with
  | () -> Lwt.return_unit
  (* already removed, e.g. by the exit hook *)
  | exception Unix.Unix_error (Unix.ENOENT, _call, _path) -> Lwt.return_unit
  | exception (Unix.Unix_error _ | Sys_error _) ->
  match attempts_left with
  | 0 -> Lwt.return_unit
  | tries_remaining ->
    let%lwt () = Lwt_unix.sleep 0.1 in
    remove_profile ~profile_dir ~attempts_left:(tries_remaining - 1)

(* a few short passes, since a helper still dying can write into the folder while it is removed *)
let rec kill_helpers_and_remove_profile ~profile_dir ~attempts_left =
  let (_killed : int) = kill_processes_using ~profile_dir in
  match remove_tree profile_dir with
  | () -> ()
  | exception Unix.Unix_error (Unix.ENOENT, _call, _path) -> ()
  | exception (Unix.Unix_error _ | Sys_error _) ->
  match attempts_left with
  | 0 -> ()
  | tries_remaining ->
    Unix.sleepf 0.05;
    kill_helpers_and_remove_profile ~profile_dir ~attempts_left:(tries_remaining - 1)

(* where a launched Chrome keeps its profile *)
module Profile = struct
  type t =
    | Temporary of string (* made by the launch in the temp dir; kill and the exit hook remove it *)
    | Given of string (* the program's user_data_dir, absolute and normalized; kill and the exit hook keep it *)

  let get_path profile =
    match profile with
    | Temporary path | Given path -> path

  let kill_leftovers_if_temporary profile =
    match profile with
    | Given _folder -> Lwt.return_unit
    | Temporary profile_dir -> kill_leftovers ~profile_dir

  let remove_if_temporary profile =
    match profile with
    | Given _folder -> Lwt.return_unit
    | Temporary profile_dir -> remove_profile ~profile_dir ~attempts_left:profile_removal_attempts

  (* for the exit hook: no Lwt *)
  let kill_helpers_and_remove_if_temporary profile =
    match profile with
    | Given _folder -> ()
    | Temporary profile_dir -> kill_helpers_and_remove_profile ~profile_dir ~attempts_left:10
end

(* a Chrome that kill has not stopped yet *)
type launched_browser = {
  process : Spawned_process.t;
  profile : Profile.t;
  (* the process that launched it: a child the program forks later must never touch its parent's Chrome *)
  owner_pid : int;
}

(* launch number -> browser, until kill stopped it; the exit hook stops the rest, e.g. when the program ends without
   calling kill *)
let launched_browsers : (int, launched_browser) Hashtbl.t = Hashtbl.create 4

let launch_count = ref 0

(* the exit hook: SIGKILL to each Chrome of this process; a temporary profile also loses its helpers and its folder *)
let kill_launched_browsers () =
  Hashtbl.iter
    (fun _launch_number { process; profile; owner_pid } ->
      match owner_pid = Unix.getpid () with
      | false -> ()
      | true ->
        Spawned_process.signal_if_running process Sys.sigkill;
        Profile.kill_helpers_and_remove_if_temporary profile)
    launched_browsers

(* at the first launch, so it runs before exit hooks the program registered earlier, e.g. one that removes the temp dir
   holding the profiles *)
let registering_exit_hook = lazy (at_exit kill_launched_browsers)

(* registers the browser for the exit hook; returns its key in launched_browsers *)
let register_browser launched_browser =
  Lazy.force registering_exit_hook;
  incr launch_count;
  let launch_number = !launch_count in
  Hashtbl.replace launched_browsers launch_number launched_browser;
  launch_number

(* closes the pipe (nothing for a port), even if that fails, then SIGTERM, SIGKILL after 2s, the helpers of a temporary
   profile, at most 1s for the end of stderr, the temporary profile *)
let stop_browser ~process ~profile ~stderr_follower ~close_connection ~launch_number =
  let%lwt () = try%lwt close_connection () with _close_failed -> Lwt.return_unit in
  Spawned_process.signal_if_running process Sys.sigterm;
  let exited =
    let%lwt () = Spawned_process.wait_for_exit process in
    Lwt.return `Exited
  in
  let deadline =
    let%lwt () = Lwt_unix.sleep 2.0 in
    Lwt.return `Still_running
  in
  let%lwt outcome = Lwt.pick [ exited; deadline ] in
  (match outcome with
  | `Exited -> ()
  | `Still_running -> Spawned_process.signal_if_running process Sys.sigkill);
  (* a Chrome we may not signal could live on: stop waiting after 5s more and clean up what we can *)
  let%lwt () = Lwt.pick [ Spawned_process.wait_for_exit process; Lwt_unix.sleep 5.0 ] in
  let%lwt () = Profile.kill_leftovers_if_temporary profile in
  (* after the search for helpers, since a killed helper lets go of Chrome's stderr, e.g. the google-chrome
     wrapper's cat *)
  let%lwt () = Stderr_follower.wait_for_end stderr_follower ~seconds:Stderr_follower.stderr_end_wait_seconds in
  Stderr_follower.stop_calling_on_line stderr_follower;
  let%lwt () = Profile.remove_if_temporary profile in
  Hashtbl.remove launched_browsers launch_number;
  Lwt.return_unit

(* the first call stops Chrome, a later one waits for it; a child the program forked never touches its parent's Chrome *)
let make_kill ~launched_browser:{ process; profile; owner_pid } ~stderr_follower ~launch_number ~close_connection =
  let stop_once =
    Run_once.make (fun () ->
      match owner_pid = Unix.getpid () with
      | false -> Lwt.return_unit
      | true -> stop_browser ~process ~profile ~stderr_follower ~close_connection ~launch_number)
  in
  fun () ->
    let stopping = stop_once () in
    (* a cancelled call ends the calls of on_stderr_line at once; the stop goes on *)
    Lwt.on_cancel stopping (fun () -> Stderr_follower.stop_calling_on_line stderr_follower);
    stopping

(* the ASCII whitespace Chrome drops around each argument: tab, line feed, vertical tab, form feed, return, space *)
let is_ascii_whitespace character =
  match character with
  | '\t' | '\n' | '\011' | '\012' | '\r' | ' ' -> true
  | _other_character -> false

let drop_leading_whitespace text =
  let length = String.length text in
  let rec find_first_kept index =
    match index < length && is_ascii_whitespace text.[index] with
    | false -> index
    | true -> find_first_kept (index + 1)
  in
  let first_kept = find_first_kept 0 in
  String.sub text first_kept (length - first_kept)

let drop_trailing_whitespace text =
  let rec find_last_kept index =
    match index >= 0 && is_ascii_whitespace text.[index] with
    | false -> index
    | true -> find_last_kept (index - 1)
  in
  String.sub text 0 (find_last_kept (String.length text - 1) + 1)

(* "--user-data-dir=x", "-user-data-dir", " --user-data-dir=x", "--user-data-dir "; not "--user-data-directory=x" *)
let is_user_data_dir_flag argument =
  let trimmed_argument = argument |> drop_leading_whitespace |> drop_trailing_whitespace in
  List.exists
    (fun switch -> String.equal trimmed_argument switch || String.starts_with ~prefix:(switch ^ "=") trimmed_argument)
    [ "--user-data-dir"; "-user-data-dir" ]

(* "/tmp/job " -> true; Chrome drops ASCII whitespace from the end of a value, and keeps U+00A0 *)
let is_folder_ending_in_whitespace folder =
  match String.length folder with
  | 0 -> false
  | length -> is_ascii_whitespace folder.[length - 1]

(* "/tmp/a" and "/tmp/a/b" are in "/tmp/a", "/tmp/ab" is not, every folder is in "/"; both absolute and normalized *)
let is_folder_in ~parent folder =
  String.equal folder parent || String.starts_with ~prefix:(Filename.concat parent "") folder

(* where a folder that a new launch asks for lies, among the folders of the launches in the table *)
module Folder_use = struct
  type t =
    | In_temporary_profile (* until kill returned, since kill removes the profile *)
    | In_running_given_folder (* until Chrome's exit is seen *)

  (* temporary profiles of every launch, the parent's too in a forked child; given folders of own launches only *)
  let find ~folder =
    let own_pid = Unix.getpid () in
    let browsers = Hashtbl.to_seq_values launched_browsers |> List.of_seq in
    let is_in_temporary_profile { process = _; profile; owner_pid = _ } =
      match profile with
      | Profile.Given _given_folder -> false
      | Profile.Temporary profile_dir -> is_folder_in ~parent:(normalize_absolute_path profile_dir) folder
    in
    let is_in_own_running_given_folder { process; profile; owner_pid } =
      match profile with
      | Profile.Temporary _profile_dir -> false
      | Profile.Given given_folder ->
        owner_pid = own_pid && is_folder_in ~parent:given_folder folder && Spawned_process.is_running process
    in
    match List.exists is_in_temporary_profile browsers with
    | true -> Some In_temporary_profile
    | false ->
    match List.exists is_in_own_running_given_folder browsers with
    | true -> Some In_running_given_folder
    | false -> None

  let to_refusal_text ~function_name ~folder folder_use =
    match folder_use with
    | In_running_given_folder ->
      Printf.sprintf "%s: user_data_dir %s is in use by a Chrome this program launched, which still runs" function_name
        folder
    | In_temporary_profile ->
      Printf.sprintf
        "%s: user_data_dir %s is in the temporary profile of a Chrome this program launched, and kill removes that \
         profile"
        function_name folder
end

(* the refusals of both launches, in this order; Ok holds the given folder, absolute and normalized *)
let check_profile_options ~function_name ~user_data_dir ~extra_args =
  match List.find_opt is_user_data_dir_flag extra_args with
  | Some flag ->
    Error (Printf.sprintf "%s: extra_args has %s; pass the profile folder as ~user_data_dir" function_name flag)
  | None ->
  match user_data_dir with
  | None -> Ok None
  | Some "" -> Error (function_name ^ ": user_data_dir is empty; leave it out for a temporary profile")
  | Some path ->
    let folder = normalize_absolute_path path in
    (match is_folder_ending_in_whitespace folder with
    | true -> Error (Printf.sprintf "%s: user_data_dir %S ends in whitespace, which Chrome drops" function_name folder)
    | false ->
    match Folder_use.find ~folder with
    | None -> Ok (Some folder)
    | Some folder_use -> Error (Folder_use.to_refusal_text ~function_name ~folder folder_use))

(* mkdir with mode 0o700 for [folder] and each missing parent; Unix.EEXIST when something is at [folder] *)
let rec make_folder_with_parents folder =
  match Unix.mkdir folder owner_only_permissions with
  | () -> ()
  | exception Unix.Unix_error (Unix.ENOENT, _mkdir, _path) ->
    (match make_folder_with_parents (Filename.dirname folder) with
    | () -> ()
    | exception Unix.Unix_error (Unix.EEXIST, _mkdir, _parent) -> ());
    Unix.mkdir folder owner_only_permissions

(* makes a missing given folder; Error when something that is not a folder is at it, e.g. a file *)
let make_given_folder ~function_name folder =
  let refuse_not_a_folder () =
    Error (Invalid_argument (Printf.sprintf "%s: user_data_dir %s exists and is not a folder" function_name folder))
  in
  match make_folder_with_parents folder with
  | () -> Ok ()
  | exception Unix.Unix_error (Unix.EEXIST, _mkdir, _path) ->
    (match (Unix.stat folder).Unix.st_kind with
    | Unix.S_DIR -> Ok ()
    | Unix.S_REG | Unix.S_LNK | Unix.S_CHR | Unix.S_BLK | Unix.S_FIFO | Unix.S_SOCK -> refuse_not_a_folder ()
    (* a link that leads nowhere, a link loop, a link through a file *)
    | exception Unix.Unix_error ((Unix.ENOENT | Unix.ELOOP | Unix.ENOTDIR), _stat, _path) -> refuse_not_a_folder ()
    | exception (Unix.Unix_error (_error, _stat, _path) as stat_failure) -> Error stat_failure)
  | exception (Unix.Unix_error (_error, _mkdir, _path) as mkdir_failure) -> Error mkdir_failure

(* the refusals, then the executable, then the program's folder, made when missing, or a fresh one in the temp dir *)
let make_checked_profile ~function_name ~executable ~user_data_dir ~extra_args =
  match check_profile_options ~function_name ~user_data_dir ~extra_args with
  | Error refusal -> Error (Invalid_argument refusal)
  | Ok given_folder ->
  match executable_exists executable with
  | false -> Error (Launch_failed (Executable_not_found executable))
  | true ->
  match given_folder with
  | Some folder -> make_given_folder ~function_name folder |> Result.map (fun () -> Profile.Given folder)
  | None -> Ok (Profile.Temporary (create_profile_dir ~attempts_left:10))

(* the command line of both kinds of launch, executable first; [debugging_flag] is the pipe flag or the port flag *)
let build_chrome_arguments ~executable ~no_sandbox ~headless ~debugging_flag ~profile_dir ~extra_args =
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
  [ executable ]
  @ headless_arguments
  @ [ debugging_flag ]
  @ sandbox_arguments
  (* no crash reporting where Chrome honors these, like Chrome for Testing; Chrome stable still writes dumps, into the
     profile through BREAKPAD_DUMP_LOCATION *)
  @ [ "--disable-breakpad"; "--disable-crash-reporter" ]
  @ [ "--user-data-dir=" ^ profile_dir; "about:blank" ]
  @ extra_args

let own_exit_wait_seconds = 1.0

(* at most 1s for Chrome's own exit, then kill, which waits for the end of stderr, then the stderr tail *)
let fail_with_exited_early ~process ~stderr_follower ~kill =
  let%lwt exit_status =
    Lwt.finalize (fun () -> Spawned_process.wait_for_exit_status process ~seconds:own_exit_wait_seconds) kill
  in
  let%lwt stderr = Stderr_follower.read_tail_after_kill stderr_follower in
  Lwt.fail (Launch_failed (Exited_early { stderr; exit_status }))

let launch_with_port ?(executable = default_executable) ?(no_sandbox = false) ?(headless = true) ?(timeout = 15.0)
  ?(port = 0) ?user_data_dir ?(on_stderr_line = ignore) ?(extra_args = []) () : Port_launch.t Lwt.t =
  match
    make_checked_profile ~function_name:"Cdp_lwt.Chrome.launch_with_port" ~executable ~user_data_dir ~extra_args
  with
  | Error failure -> Lwt.fail failure
  | Ok profile ->
    let profile_dir = Profile.get_path profile in
    let arguments =
      build_chrome_arguments ~executable ~no_sandbox ~headless
        ~debugging_flag:("--remote-debugging-port=" ^ string_of_int port)
        ~profile_dir ~extra_args
    in
    (match
       spawn_with_stderr_pipe ~program:"/bin/sh"
         ~arguments:(Array.of_list ("/bin/sh" :: "-c" :: port_script :: arguments))
         ~environment:(environment_for ~profile_dir ~extra_args)
     with
    | exception spawn_failure ->
      let%lwt () = Profile.remove_if_temporary profile in
      Lwt.fail spawn_failure
    | { spawned = process; stderr_reader } ->
      let launched_browser = { process; profile; owner_pid = Unix.getpid () } in
      let launch_number = register_browser launched_browser in
      let stderr_follower =
        stderr_reader |> Lwt_unix.of_unix_file_descr ~blocking:false |> Stderr_follower.start ~on_line:on_stderr_line
      in
      let kill =
        make_kill ~launched_browser ~stderr_follower ~launch_number ~close_connection:(fun () -> Lwt.return_unit)
      in
      let announced =
        let%lwt ws_url = Lwt.protected stderr_follower.announcement in
        Lwt.return (`Announced ws_url)
      in
      let stderr_ended =
        let%lwt () = Lwt.protected stderr_follower.ended in
        Lwt.return `Stderr_ended
      in
      let deadline =
        let%lwt () = Lwt_unix.sleep timeout in
        Lwt.return `Deadline
      in
      (match%lwt Lwt.pick [ announced; stderr_ended; deadline ] with
      | `Announced ws_url -> Lwt.return { Port_launch.ws_url; kill }
      | `Stderr_ended -> fail_with_exited_early ~process ~stderr_follower ~kill
      | `Deadline ->
        let%lwt () = kill () in
        let%lwt stderr = Stderr_follower.read_tail_after_kill stderr_follower in
        Lwt.fail (Launch_failed (Start_timeout { timeout; stderr }))
      | exception failure ->
        let%lwt () = kill () in
        Lwt.fail failure))

let with_launch_with_port ?executable ?no_sandbox ?headless ?timeout ?port ?user_data_dir ?on_stderr_line ?extra_args
  callback =
  let%lwt chrome =
    launch_with_port ?executable ?no_sandbox ?headless ?timeout ?port ?user_data_dir ?on_stderr_line ?extra_args ()
  in
  Lwt.finalize (fun () -> callback chrome) (fun () -> chrome.Port_launch.kill ())

let readiness_request_id = 1

(* the pipe launch's own command, sent before the program's connection exists, so its id cannot collide *)
let readiness_request = Printf.sprintf {|{"id":%d,"method":"Browser.getVersion"}|} readiness_request_id

type readiness =
  | Ready
  | Ended (* the reply pipe ended, or the process exited *)
  | Timed_out

(* sends readiness_request and waits for any Response or Malformed_response to it, dropping anything else *)
let wait_until_ready ~transport ~process ~timeout =
  let rec read_until_reply () =
    match%lwt transport.Transport.receive () with
    | None -> Lwt.return Ended
    | Some message ->
    match Cdp.Envelope.parse_string message with
    | Ok (Cdp.Envelope.Response { id; outcome = _; session = _ })
    | Ok (Cdp.Envelope.Malformed_response { id; session = _; reason = _; raw_error = _ })
      when id = readiness_request_id ->
      Lwt.return Ready
    | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _ | Cdp.Envelope.Event _) | Error _ ->
      read_until_reply ()
  in
  let replied =
    match%lwt transport.Transport.send readiness_request with
    | () -> read_until_reply ()
    (* the process already exited and closed its end of the command pipe *)
    | exception Transport.Closed -> Lwt.return Ended
  in
  let exited =
    let%lwt () = Spawned_process.wait_for_exit process in
    Lwt.return Ended
  in
  let deadline =
    let%lwt () = Lwt_unix.sleep timeout in
    Lwt.return Timed_out
  in
  Lwt.pick [ replied; exited; deadline ]

(* "--remote-debugging-port=9222", also with one dash or after whitespace, e.g. " -remote-debugging-port=9222" *)
let is_debugging_flag argument =
  let trimmed_argument = drop_leading_whitespace argument in
  List.exists
    (fun prefix -> String.starts_with ~prefix trimmed_argument)
    [ "--remote-debugging-"; "-remote-debugging-" ]

let launch ?(executable = default_executable) ?(no_sandbox = false) ?(headless = true) ?(timeout = 15.0)
  ?(max_message_size = Transport.default_max_message_size) ?user_data_dir ?(on_stderr_line = ignore) ?(extra_args = [])
  () : t Lwt.t =
  match List.find_opt is_debugging_flag extra_args with
  | Some debugging_flag ->
    Printf.sprintf
      "Cdp_lwt.Chrome.launch: extra_args has %s, but launch talks to Chrome over a pipe and opens no debugging port; \
       use Chrome.launch_with_port for a port"
      debugging_flag
    |> Lwt.fail_invalid_arg
  | None ->
  match make_checked_profile ~function_name:"Cdp_lwt.Chrome.launch" ~executable ~user_data_dir ~extra_args with
  | Error failure -> Lwt.fail failure
  | Ok profile ->
    let profile_dir = Profile.get_path profile in
    let chrome_arguments =
      build_chrome_arguments ~executable ~no_sandbox ~headless ~debugging_flag:"--remote-debugging-pipe" ~profile_dir
        ~extra_args
    in
    (match spawn_with_pipes ~chrome_arguments ~environment:(environment_for ~profile_dir ~extra_args) with
    | exception spawn_failure ->
      let%lwt () = Profile.remove_if_temporary profile in
      Lwt.fail spawn_failure
    | { piped_process = process; command_writer; reply_reader; log_reader } ->
      let launched_browser = { process; profile; owner_pid = Unix.getpid () } in
      let launch_number = register_browser launched_browser in
      let stderr_follower =
        log_reader |> Lwt_unix.of_unix_file_descr ~blocking:false |> Stderr_follower.start ~on_line:on_stderr_line
      in
      let transport = Pipe_transport.create ~max_message_size ~read_from:reply_reader ~write_to:command_writer in
      let kill =
        make_kill ~launched_browser ~stderr_follower ~launch_number ~close_connection:transport.Transport.close
      in
      (match%lwt wait_until_ready ~transport ~process ~timeout with
      | Ready -> Lwt.return { transport; kill }
      | Timed_out ->
        let%lwt () = kill () in
        let%lwt stderr = Stderr_follower.read_tail_after_kill stderr_follower in
        Lwt.fail (Launch_failed (Start_timeout { timeout; stderr }))
      | exception failure ->
        let%lwt () = kill () in
        Lwt.fail failure
      | Ended -> fail_with_exited_early ~process ~stderr_follower ~kill))

let with_launch ?executable ?no_sandbox ?headless ?timeout ?max_message_size ?user_data_dir ?on_stderr_line ?extra_args
  callback =
  let%lwt chrome =
    launch ?executable ?no_sandbox ?headless ?timeout ?max_message_size ?user_data_dir ?on_stderr_line ?extra_args ()
  in
  Lwt.finalize (fun () -> callback chrome) (fun () -> chrome.kill ())

module For_testing = struct
  let create_pipe_transport = Pipe_transport.create
end
