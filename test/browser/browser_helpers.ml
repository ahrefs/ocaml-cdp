(* Shared setup for the browser tests: each test gets its own Chrome, and a test that hangs fails instead of blocking
   the run. *)

let call_timeout = 20.0
let test_time_limit = 60.0
let page_url = "data:text/html,<title>smoke</title><p>hello</p>"

(* only a crash or a close can end this call; kept on window so V8 never collects it *)
let never_settling_promise = "window.neverSettles = new Promise(() => {})"

(* whether [needle] occurs in [text], e.g. "--user-data-dir=" in a command line *)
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

(* this process's own temp dir, so Chromes and profiles of other runs don't change the counts below *)
let use_private_temp_dir () =
  let private_temp_dir =
    Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "cdp-test-temp-%d" (Unix.getpid ()))
  in
  Unix.mkdir private_temp_dir 0o700;
  at_exit (fun () ->
    match Sys.rmdir private_temp_dir with
    | () -> ()
    | exception Sys_error _not_empty -> ());
  Filename.set_temp_dir_name private_temp_dir

(* profile dirs named by this library in the temp dir: "cdp-chrome-" and 8 hex characters *)
let count_profile_dirs () =
  let prefix = "cdp-chrome-" in
  let is_hex character = (character >= '0' && character <= '9') || (character >= 'a' && character <= 'f') in
  Sys.readdir (Filename.get_temp_dir_name ())
  |> Array.to_list
  |> List.filter (fun entry ->
    String.starts_with ~prefix entry
    && String.length entry = String.length prefix + 8
    && String.for_all is_hex (String.sub entry (String.length prefix) 8))
  |> List.length

let read_to_end descriptor =
  let contents = Buffer.create 256 in
  let chunk = Bytes.create 4096 in
  let rec read_chunks () =
    match Unix.read descriptor chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents contents
    | count ->
      Buffer.add_subbytes contents chunk 0 count;
      read_chunks ()
  in
  read_chunks ()

(* the arguments of process [pid] joined with spaces; None once it exited or when /proc refuses it, as ps skips it *)
let read_proc_command_line pid =
  let cmdline_path = Printf.sprintf "/proc/%s/cmdline" pid in
  let read_command_line () =
    let descriptor = Unix.openfile cmdline_path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
    Fun.protect ~finally:(fun () -> Unix.close descriptor) (fun () -> read_to_end descriptor)
  in
  match read_command_line () with
  | exception Unix.Unix_error ((Unix.ENOENT | Unix.ESRCH | Unix.EACCES | Unix.EPERM), _call, _path) -> None
  | command_line ->
    command_line
    |> String.map (fun character ->
      match character with
      | '\000' -> ' '
      | other -> other)
    |> String.trim
    |> Option.some

(* a running process and its arguments joined with spaces *)
module Process = struct
  type t = {
    pid : int;
    command_line : string;
  }

  (* { pid = 123; command_line = "/path/to/chrome --headless" } for the ps line "  123 /path/to/chrome --headless" *)
  let of_ps_line line =
    let pid_and_command_line = String.trim line in
    match String.index_opt pid_and_command_line ' ' with
    | None -> None
    | Some space ->
      String.sub pid_and_command_line 0 space
      |> int_of_string_opt
      |> Option.map (fun pid ->
        let command_line =
          String.sub pid_and_command_line (space + 1) (String.length pid_and_command_line - space - 1) |> String.trim
        in
        { pid; command_line })
end

(* the running processes on Linux whose command line [keep] accepts *)
let list_processes_from_proc ~keep =
  let entries =
    match Sys.readdir "/proc" with
    | entries -> entries
    | exception Sys_error reason -> failwith ("cannot list /proc, so the Chrome processes are unknown: " ^ reason)
  in
  entries
  |> Array.to_list
  |> List.filter (fun entry ->
    entry <> "" && String.for_all (fun character -> character >= '0' && character <= '9') entry)
  |> List.filter_map (fun pid ->
    match read_proc_command_line pid with
    | None -> None
    | Some command_line ->
    match keep command_line with
    | false -> None
    | true -> Some { Process.pid = int_of_string pid; command_line })

(* the running processes whose command line [keep] accepts, from ps, where there is no /proc, e.g. macOS *)
let list_processes_from_ps ~keep =
  (* ww: no width limit, macOS truncates piped lines at 80 columns otherwise; pid= and args= print no header *)
  let output = Unix.open_process_in "ps -axww -o pid= -o args=" in
  let rec collect found =
    match input_line output with
    | exception End_of_file -> found
    | line ->
    match Process.of_ps_line line with
    | None -> collect found
    | Some process ->
    match keep process.command_line with
    | false -> collect found
    | true -> collect (process :: found)
  in
  let found = collect [] in
  match Unix.close_process_in output with
  | Unix.WEXITED 0 -> found
  | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> failwith "ps failed, so the Chrome processes are unknown"

(* the running processes whose command line [keep] accepts, from /proc where there is one, else from ps *)
let list_processes ~keep =
  match Sys.file_exists "/proc/self/cmdline" with
  | false -> list_processes_from_ps ~keep
  | true -> list_processes_from_proc ~keep

(* the running Chrome processes whose profile is in the temp dir, the crash reporter included *)
let find_chrome_processes () =
  let profile_prefix = Filename.concat (Filename.get_temp_dir_name ()) "cdp-chrome-" in
  let profile_flags = [ "--user-data-dir=" ^ profile_prefix; "--database=" ^ profile_prefix ] in
  let is_chrome_command_line command_line = List.exists (fun needle -> contains ~needle command_line) profile_flags in
  list_processes ~keep:is_chrome_command_line

let find_chrome_command_lines () =
  find_chrome_processes () |> List.map (fun { Process.pid = _; command_line } -> command_line)

let find_chrome_pids () = find_chrome_processes () |> List.map (fun { Process.pid; command_line = _ } -> pid)

(* the running processes whose arguments hold "--user-data-dir=FOLDER ", e.g. a Chrome given [folder] *)
let find_processes_using ~folder =
  let needle = "--user-data-dir=" ^ folder ^ " " in
  (* the listed command lines are trimmed, so a last argument has no space after it *)
  let is_using_folder command_line = contains ~needle (command_line ^ " ") in
  list_processes ~keep:is_using_folder

let find_command_lines_using ~folder =
  find_processes_using ~folder |> List.map (fun { Process.pid = _; command_line } -> command_line)

(* "A0E2" for "0100007F:A0E2", "9222" for "n[::1]:9222" *)
let get_text_after_last_colon text =
  match String.rindex_opt text ':' with
  | None -> None
  | Some colon -> Some (String.sub text (colon + 1) (String.length text - colon - 1))

(* the inodes of the "socket:[12345]" links of process [pid]; none once it exited or when /proc refuses it *)
let list_socket_inodes pid =
  let fd_dir = Printf.sprintf "/proc/%d/fd" pid in
  let socket_prefix = "socket:[" in
  match Sys.readdir fd_dir with
  | exception Sys_error _gone_or_refused -> []
  | fds ->
    fds
    |> Array.to_list
    |> List.filter_map (fun fd ->
      match Unix.readlink (Filename.concat fd_dir fd) with
      | exception Unix.Unix_error (_closed_or_refused, _call, _path) -> None
      | target ->
      match String.starts_with ~prefix:socket_prefix target with
      | false -> None
      | true ->
        Some (String.sub target (String.length socket_prefix) (String.length target - String.length socket_prefix - 1)))

(* the local ports of the listening rows (state 0A) of /proc/net/tcp or tcp6 whose socket inode is in [inodes] *)
let list_listening_ports_from_proc_net ~inodes table_path =
  match In_channel.with_open_text table_path In_channel.input_all with
  | exception Sys_error _no_ipv6 -> []
  | table ->
    table
    |> String.split_on_char '\n'
    |> List.filter_map (fun row ->
      (* "0: 0100007F:A0E2 00000000:0000 0A 00000000:00000000 00:00000000 00000000 1000 0 3565200699 ..." *)
      match String.split_on_char ' ' row |> List.filter (fun field -> field <> "") with
      | _slot
        :: local_address
        :: _remote_address
        :: "0A"
        :: _queues
        :: _timer
        :: _retransmits
        :: _uid
        :: _timeout
        :: inode
        :: _rest
        when List.mem inode inodes ->
        Option.bind (get_text_after_last_colon local_address) (fun port_in_hex ->
          int_of_string_opt ("0x" ^ port_in_hex))
      | _other_row -> None)

(* the ports lsof lists for [pids], e.g. macOS, where there is no /proc *)
let list_listening_ports_from_lsof ~pids =
  let pid_list = pids |> List.map string_of_int |> String.concat "," in
  let output = Unix.open_process_in ("lsof -nP -a -p " ^ pid_list ^ " -iTCP -sTCP:LISTEN -Fn") in
  let rec collect found =
    match input_line output with
    | exception End_of_file -> found
    | line ->
    (* "n127.0.0.1:9222", "n*:9222" or "n[::1]:9222"; the other lines name the process and the fd *)
    match String.starts_with ~prefix:"n" line with
    | false -> collect found
    | true ->
    match Option.bind (get_text_after_last_colon line) int_of_string_opt with
    | None -> collect found
    | Some port -> collect (port :: found)
  in
  let found = collect [] in
  match Unix.close_process_in output with
  (* 1: nothing listens *)
  | Unix.WEXITED (0 | 1) -> found
  | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> failwith "lsof failed, so the listening sockets are unknown"

(* the TCP ports processes [pids] listen on, sorted, each once; e.g. [ 41234 ] for a Chrome on DevTools port 41234 *)
let find_listening_tcp_ports ~pids =
  match pids with
  | [] -> []
  | _some_pids ->
  match Sys.file_exists "/proc/net/tcp" with
  | false -> list_listening_ports_from_lsof ~pids |> List.sort_uniq Int.compare
  | true ->
    let inodes = List.concat_map list_socket_inodes pids in
    [ "/proc/net/tcp"; "/proc/net/tcp6" ]
    |> List.concat_map (list_listening_ports_from_proc_net ~inodes)
    |> List.sort_uniq Int.compare

let call connection ?session command = Cdp_lwt.Connection.call connection ?session ~timeout:call_timeout command

let evaluate connection ~session ~await_promise expression =
  call connection ~session
    (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression ~await_promise ()))

(* "127.0.0.1:41234" for ws_url "ws://127.0.0.1:41234/devtools/browser/<id>"; fails the test when ws_url is not ws:// *)
let get_devtools_authority chrome =
  match String.split_on_char '/' chrome.Cdp_lwt.Chrome.Port_launch.ws_url with
  | "ws:" :: "" :: authority :: _path_parts -> authority
  | _other_parts -> Alcotest.failf "not a ws:// url: %s" chrome.ws_url

(* how a test talks to its Chrome: Pipe for Chrome.with_launch, Websocket for a port launch and Curl_transport *)
type transport_kind =
  | Pipe
  | Websocket

let with_connection ~transport_kind ~extra_args scenario =
  match transport_kind with
  | Pipe ->
    Cdp_lwt.Chrome.with_launch ~extra_args (fun chrome ->
      Cdp_lwt.Connection.with_connection chrome.Cdp_lwt.Chrome.transport scenario)
  | Websocket ->
    Cdp_lwt.Chrome.with_launch_with_port ~extra_args (fun chrome ->
      let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.Cdp_lwt.Chrome.Port_launch.ws_url () in
      Cdp_lwt.Connection.with_connection transport scenario)

type page = {
  target_id : Cdp.Target.Target_id.t;
  session : Cdp.Target.Session_id.t;
}

let open_page connection =
  let%lwt created =
    call connection (Cdp.Target.Create_target.command (Cdp.Target.Create_target.make_params ~url:"about:blank" ()))
  in
  let%lwt attached =
    call connection
      (Cdp.Target.Attach_to_target.command
         (Cdp.Target.Attach_to_target.make_params ~target_id:created.target_id ~flatten:true ()))
  in
  Lwt.return { target_id = created.target_id; session = attached.session_id }

let with_page ~transport_kind ~extra_args scenario =
  with_connection ~transport_kind ~extra_args (fun connection ->
    let%lwt page = open_page connection in
    scenario connection page)

let navigate_and_wait_for_load connection ~session ~url =
  let%lwt () = call connection ~session (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ())) in
  let loaded = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
  let%lwt (_navigated : Cdp.Page.Navigate.result) =
    call connection ~session (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url ()))
  in
  loaded

let fail_after ~seconds ~hang_message promise =
  Lwt.pick
    [
      promise;
      (let%lwt () = Lwt_unix.sleep seconds in
       Lwt.fail (Failure hang_message));
    ]

let get_failure promise =
  match%lwt Lwt.map ignore promise with
  | exception failure -> Lwt.return failure
  | () -> Lwt.fail (Failure "expected a failure, got a result")

let wait_for_failure ~seconds ~hang_message promise = fail_after ~seconds ~hang_message (get_failure promise)

let define_test_with_time_limit ~seconds name scenario =
  Alcotest_lwt.test_case name `Quick (fun _switch () ->
    fail_after ~seconds ~hang_message:(Printf.sprintf "still running after %.0fs" seconds) (scenario ()))

let define_test name scenario = define_test_with_time_limit ~seconds:test_time_limit name scenario
