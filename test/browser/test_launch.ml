(* Launching Chrome: each failure is typed and leaves no profile directory behind. *)

let count_profile_dirs = Browser_helpers.count_profile_dirs

let check_no_profile_left ~dirs_before = Alcotest.(check int) "profile dirs" dirs_before (count_profile_dirs ())

(* the two kinds of launch, for the failure cases both share *)
type launch_kind = {
  launch_name : string;
  (* a launch that unexpectedly started a Chrome kills it at once *)
  start_launch : executable:string -> timeout:float -> extra_args:string list -> unit Lwt.t;
}

(* names only the kill field, with no type, and is applied to what launch gives: it compiles only if that is Chrome.t *)
let stop_chrome chrome = chrome.Cdp_lwt.Chrome.kill ()

let launch_kinds =
  [
    {
      launch_name = "launch";
      start_launch =
        (fun ~executable ~timeout ~extra_args ->
          let%lwt chrome = Cdp_lwt.Chrome.launch ~executable ~timeout ~extra_args () in
          stop_chrome chrome);
    };
    {
      launch_name = "launch_with_port";
      start_launch =
        (fun ~executable ~timeout ~extra_args ->
          let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable ~timeout ~extra_args () in
          chrome.kill ());
    };
  ]

let default_timeout = 15.0

let fail_unexpected ~launch_name failure =
  Alcotest.fail (launch_name ^ ": unexpected failure: " ^ Printexc.to_string failure)

(* an executable file in the temp dir holding [text], given as the executable; removed after [scenario] *)
let with_executable_file ~name ~text scenario =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  Out_channel.with_open_bin path (fun channel -> output_string channel text);
  Unix.chmod path 0o755;
  Lwt.finalize
    (fun () -> scenario path)
    (fun () ->
      Sys.remove path;
      Lwt.return_unit)

(* a shell script that starts with a #!/bin/sh line *)
let with_script ~name ~body scenario = with_executable_file ~name ~text:("#!/bin/sh\n" ^ body ^ "\n") scenario

let test_silent_exit () =
  Lwt_list.iter_s
    (fun { launch_name; start_launch } ->
      let dirs_before = count_profile_dirs () in
      let%lwt () =
        match%lwt
          Browser_helpers.get_failure (start_launch ~executable:"false" ~timeout:default_timeout ~extra_args:[])
        with
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [] }) -> Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name other_failure
      in
      check_no_profile_left ~dirs_before;
      Lwt.return_unit)
    launch_kinds

let test_stderr_then_exit () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    with_script ~name:"cdp-test-boom-binary" ~body:"echo boom >&2; exit 1" (fun boom_binary ->
      match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:boom_binary ()) with
      | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [ "boom" ] }) -> Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure)
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

let test_missing_executable () =
  Lwt_list.iter_s
    (fun { launch_name; start_launch } ->
      let dirs_before = count_profile_dirs () in
      let%lwt () =
        match%lwt
          Browser_helpers.get_failure
            (start_launch ~executable:"not-a-chrome-anywhere" ~timeout:default_timeout ~extra_args:[])
        with
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Executable_not_found "not-a-chrome-anywhere") -> Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name other_failure
      in
      check_no_profile_left ~dirs_before;
      Lwt.return_unit)
    launch_kinds

(* the pid a script wrote to [pid_file]; the file is removed, so the next launch must write its own *)
let read_and_remove_pid ~launch_name pid_file =
  match In_channel.with_open_text pid_file In_channel.input_all |> String.trim |> int_of_string_opt with
  | exception Sys_error reason -> Alcotest.failf "%s: the script wrote no pid: %s" launch_name reason
  | None -> Alcotest.failf "%s: %s holds no pid" launch_name pid_file
  | Some pid ->
    Sys.remove pid_file;
    pid

(* signal 0 only checks that the pid exists *)
let check_process_gone ~launch_name pid =
  match Unix.kill pid 0 with
  | exception Unix.Unix_error (Unix.ESRCH, _call, _argument) -> ()
  | () -> Alcotest.failf "%s: process %d is still there" launch_name pid
  | exception Unix.Unix_error (error, _call, _argument) ->
    Alcotest.failf "%s: process %d is still there: %s" launch_name pid (Unix.error_message error)

(* a binary that stays alive but never answers: the timeout kills it and cleans up *)
let test_never_answers () =
  let pid_file = Filename.concat (Filename.get_temp_dir_name ()) "cdp-test-quiet-binary.pid" in
  with_script ~name:"cdp-test-quiet-binary"
    ~body:("echo $$ > " ^ Filename.quote pid_file ^ "\nexec sleep 30")
    (fun quiet_binary ->
      Lwt_list.iter_s
        (fun { launch_name; start_launch } ->
          let dirs_before = count_profile_dirs () in
          let%lwt () =
            match%lwt
              Browser_helpers.get_failure (start_launch ~executable:quiet_binary ~timeout:1.0 ~extra_args:[])
            with
            | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Start_timeout { timeout = waited; stderr = [] }) ->
              Alcotest.(check (float 0.)) (launch_name ^ ": timeout") 1.0 waited;
              Lwt.return_unit
            | other_failure -> fail_unexpected ~launch_name other_failure
          in
          read_and_remove_pid ~launch_name pid_file |> check_process_gone ~launch_name;
          check_no_profile_left ~dirs_before;
          Lwt.return_unit)
        launch_kinds)

(* sh runs an executable text file that has no #! line, as execvp does *)
let test_script_without_shebang () =
  with_executable_file ~name:"cdp-test-no-shebang"
    ~text:("exec " ^ Filename.quote Cdp_lwt.Chrome.default_executable ^ " \"$@\"\n")
    (fun script ->
      Lwt_list.iter_s
        (fun { launch_name; start_launch } ->
          let dirs_before = count_profile_dirs () in
          let%lwt () =
            match%lwt start_launch ~executable:script ~timeout:default_timeout ~extra_args:[] with
            | () -> Lwt.return_unit
            | exception failure -> fail_unexpected ~launch_name failure
          in
          check_no_profile_left ~dirs_before;
          Lwt.return_unit)
        launch_kinds)

(* a wrapper that relays Chrome's stderr through a terminal ends each line with CRLF *)
let test_crlf_announcement () =
  let address = "ws://127.0.0.1:9/devtools/browser/crlf" in
  with_script ~name:"cdp-test-crlf-announcement"
    ~body:(Printf.sprintf "printf 'DevTools listening on %s\\r\\n' >&2\nexec sleep 30" address) (fun script ->
    Cdp_lwt.Chrome.with_launch_with_port ~executable:script (fun chrome ->
      Alcotest.(check string) "ws_url" address chrome.ws_url;
      Lwt.return_unit))

(* e.g. a wrapper that starts Chrome on a port: the pipe never answers, and the stderr tail shows the address *)
let test_announcement_in_stderr_tail () =
  let announcement = "DevTools listening on ws://127.0.0.1:9/devtools/browser/tail" in
  with_script ~name:"cdp-test-port-announcement"
    ~body:("echo " ^ Filename.quote announcement ^ " >&2\nexec sleep 30")
    (fun script ->
      match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:script ~timeout:1.0 ()) with
      | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Start_timeout { timeout = _waited; stderr }) ->
        Alcotest.(check (list string)) "stderr" [ announcement ] stderr;
        Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure)

(* what reaches Lwt.async_exception_hook while [scenario] runs is recorded, instead of ending the program *)
let with_recorded_async_exceptions scenario =
  let recorded = ref [] in
  let previous_hook = !Lwt.async_exception_hook in
  (Lwt.async_exception_hook := fun failure -> recorded := Printexc.to_string failure :: !recorded);
  Lwt.finalize
    (fun () -> scenario recorded)
    (fun () ->
      Lwt.async_exception_hook := previous_hook;
      Lwt.return_unit)

(* Lwt_unix.cancel_jobs at each Lwt.pause while [scenario] runs, so a job such as a close is cancelled as it starts *)
let with_jobs_cancelled_at_each_pause scenario =
  Lwt.register_pause_notifier (fun (_paused_count : int) -> Lwt_unix.cancel_jobs ());
  Lwt.finalize scenario (fun () ->
    Lwt.register_pause_notifier ignore;
    Lwt.return_unit)

(* a wrapper closes its stderr and keeps running, and the program cancels Lwt_unix's jobs while that stderr closes *)
let test_cancelled_stderr_close () =
  with_script ~name:"cdp-test-closes-stderr" ~body:"exec 2>&-\nexec sleep 30" (fun script ->
    with_recorded_async_exceptions (fun recorded ->
      let%lwt failure =
        with_jobs_cancelled_at_each_pause (fun () ->
          Browser_helpers.get_failure (Cdp_lwt.Chrome.launch_with_port ~executable:script ~timeout:2.0 ()))
      in
      Alcotest.(check (list string)) "exceptions that reached Lwt.async_exception_hook" [] !recorded;
      match failure with
      | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [] }) -> Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch_with_port" other_failure))

(* the missing executable shows that the check runs before anything else *)
let test_debugging_flag_refused () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    Lwt_list.iter_s
      (fun debugging_flag ->
        match%lwt
          Browser_helpers.get_failure
            (Cdp_lwt.Chrome.launch ~executable:"not-a-chrome-anywhere" ~extra_args:[ "--mute-audio"; debugging_flag ] ())
        with
        | Invalid_argument text ->
          Alcotest.(check bool) ("names the flag: " ^ text) true (Browser_helpers.contains ~needle:debugging_flag text);
          Alcotest.(check bool)
            ("names launch_with_port: " ^ text) true
            (Browser_helpers.contains ~needle:"launch_with_port" text);
          Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name:"launch" other_failure)
      [
        "--remote-debugging-port=9222";
        "--remote-debugging-pipe";
        "--remote-debugging-address=127.0.0.1";
        "-remote-debugging-port=9222";
        " --remote-debugging-port=9222";
        "\t\011-remote-debugging-port=9222";
      ]
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

(* the fds this process has open; /dev/fd lists them on Linux and macOS *)
let count_open_fds () = Sys.readdir "/dev/fd" |> Array.length

(* an argument of 4 MiB is over the kernel's limit for one exec, so the spawn itself fails *)
let test_failed_spawn_leaves_no_profile () =
  Lwt_list.iter_s
    (fun { launch_name; start_launch } ->
      let dirs_before = count_profile_dirs () in
      let fds_before = count_open_fds () in
      let%lwt () =
        match%lwt
          Browser_helpers.get_failure
            (start_launch ~executable:Cdp_lwt.Chrome.default_executable ~timeout:default_timeout
               ~extra_args:[ String.make (4 * 1024 * 1024) 'x' ])
        with
        | Unix.Unix_error (Unix.E2BIG, _call, _argument) -> Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name other_failure
      in
      Alcotest.(check int) (launch_name ^ ": open fds") fds_before (count_open_fds ());
      check_no_profile_left ~dirs_before;
      Lwt.return_unit)
    launch_kinds

(* e.g. "HeadlessChrome/131.0.6778.85" *)
let test_pipe_launch_answers_call () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    Cdp_lwt.Connection.with_connection chrome.transport (fun connection ->
      let%lwt version = Browser_helpers.call connection Cdp.Browser.Get_version.command in
      Alcotest.(check bool) ("product, got " ^ version.product) true (String.length version.product > 0);
      Lwt.return_unit))

(* launch took the reply to its own Browser.getVersion, so the first message the program reads answers its id 7 *)
let test_launch_reads_own_first_reply () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    let transport = chrome.transport in
    let%lwt () = transport.send {|{"id":7,"method":"Browser.getVersion"}|} in
    match%lwt transport.receive () with
    | None -> Alcotest.fail "the pipe ended before any message"
    | Some message ->
    match Cdp.Envelope.parse_string message with
    | Ok (Cdp.Envelope.Response { id = 7; outcome = Ok _version; session = None }) -> Lwt.return_unit
    | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _ | Cdp.Envelope.Event _) | Error _ ->
      Alcotest.fail ("the first message is not the reply to id 7: " ^ message))

(* a reply over the cap fails the call typed and ends the connection *)
let test_pipe_reply_over_cap () =
  Cdp_lwt.Chrome.with_launch ~max_message_size:4096 (fun chrome ->
    let connection = Cdp_lwt.Connection.create chrome.transport in
    let%lwt { session; target_id = _ } = Browser_helpers.open_page connection in
    let%lwt () =
      match%lwt
        Browser_helpers.get_failure
          (Browser_helpers.evaluate connection ~session ~await_promise:false "'x'.repeat(10000)")
      with
      | Cdp_lwt.Transport.Message_too_large 4096 -> Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure
    in
    Browser_helpers.fail_after ~seconds:5.0 ~hang_message:"the connection did not close"
      (Cdp_lwt.Connection.closed connection))

(* Chrome's reply to launch's own Browser.getVersion is a few hundred bytes *)
let test_cap_below_first_reply () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~max_message_size:64 ()) with
    | Cdp_lwt.Transport.Message_too_large 64 -> Lwt.return_unit
    | other_failure -> fail_unexpected ~launch_name:"launch" other_failure
  in
  check_no_profile_left ~dirs_before;
  Alcotest.(check (list string)) "Chrome processes left" [] (Browser_helpers.find_chrome_command_lines ());
  Lwt.return_unit

(* e.g. a program that calls Lwt_unix.cancel_jobs at shutdown while kill closes the pipe *)
let test_kill_after_cancelled_close () =
  let dirs_before = count_profile_dirs () in
  let%lwt chrome = Cdp_lwt.Chrome.launch () in
  let killing = stop_chrome chrome in
  Lwt_unix.cancel_jobs ();
  let%lwt () =
    match%lwt killing with
    | () -> Lwt.return_unit
    | exception failure -> Alcotest.fail ("kill failed: " ^ Printexc.to_string failure)
  in
  check_no_profile_left ~dirs_before;
  Alcotest.(check (list string)) "Chrome processes left" [] (Browser_helpers.find_chrome_command_lines ());
  Lwt.return_unit

let test_with_launch_cleans_up_after_raise () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    try%lwt Cdp_lwt.Chrome.with_launch (fun (_chrome : Cdp_lwt.Chrome.t) -> Lwt.fail Exit)
    with Exit -> Lwt.return_unit
  in
  check_no_profile_left ~dirs_before;
  let%lwt () =
    try%lwt
      Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
        Alcotest.(check bool) "has an address" true (String.length chrome.ws_url > 0);
        Lwt.fail Exit)
    with Exit -> Lwt.return_unit
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

(* e.g. ws://127.0.0.1:41234/devtools/browser/<id> *)
let test_port_launch_address () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    Alcotest.(check bool)
      ("ws:// address, got " ^ chrome.ws_url) true
      (String.starts_with ~prefix:"ws://127.0.0.1:" chrome.ws_url);
    Lwt.return_unit)

(* ask the OS for a free port, launch on it, and the announced address carries that port *)
let test_fixed_port () =
  let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let chosen_port =
    match Unix.getsockname probe with
    | Unix.ADDR_INET (_loopback, port) -> port
    | Unix.ADDR_UNIX _impossible -> assert false
  in
  Unix.close probe;
  Cdp_lwt.Chrome.with_launch_with_port ~port:chosen_port (fun chrome ->
    let expected_prefix = Printf.sprintf "ws://127.0.0.1:%d/" chosen_port in
    Alcotest.(check bool) "port in address" true (String.starts_with ~prefix:expected_prefix chrome.ws_url);
    Lwt.return_unit)

(* 20 launch-and-kill cycles, each loading an http page so the network service writes its cache: 2s after the last
   kill, no Chrome process is left and no profile folder came back *)
let test_kill_leaves_no_process_or_profile () =
  let dirs_before = count_profile_dirs () in
  let pages : Page_server.page list =
    [ { path = "/cached"; response = Html "<title>cached</title><p>cache me</p>" } ]
  in
  let%lwt () =
    Page_server.with_server ~pages (fun base_url ->
      let rec run_cycles ~remaining =
        match remaining with
        | 0 -> Lwt.return_unit
        | _more ->
          let%lwt () =
            Browser_helpers.with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
              let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
                Browser_helpers.navigate_and_wait_for_load connection ~session ~url:(base_url ^ "/cached")
              in
              Lwt.return_unit)
          in
          run_cycles ~remaining:(remaining - 1)
      in
      run_cycles ~remaining:20)
  in
  let%lwt () = Lwt_unix.sleep 2.0 in
  check_no_profile_left ~dirs_before;
  Alcotest.(check (list string)) "Chrome processes left" [] (Browser_helpers.find_chrome_command_lines ());
  Lwt.return_unit

(* stderr before alcotest captures each test's output *)
let exit_time_report = Unix.dup ~cloexec:true Unix.stderr |> Unix.out_channel_of_descr

type chrome_exit = {
  chrome_command_lines_left : string list;
  seconds_waited : float;
}

(* polls every 0.1s until no Chrome process is left or [seconds] passed since [since] *)
let wait_for_chrome_exit ~since ~seconds =
  let rec poll () =
    let chrome_command_lines_left = Browser_helpers.find_chrome_command_lines () in
    let seconds_waited = Unix.gettimeofday () -. since in
    match chrome_command_lines_left with
    | [] -> Lwt.return { chrome_command_lines_left; seconds_waited }
    | _still_running when seconds_waited >= seconds -> Lwt.return { chrome_command_lines_left; seconds_waited }
    | _still_running ->
      let%lwt () = Lwt_unix.sleep 0.1 in
      poll ()
  in
  poll ()

let check_chrome_exits ~since ~seconds ~after =
  let%lwt { chrome_command_lines_left; seconds_waited } = wait_for_chrome_exit ~since ~seconds in
  (match chrome_command_lines_left with
  | [] -> Printf.fprintf exit_time_report "Chrome gone %.2fs after %s\n%!" seconds_waited after
  | _still_running -> Printf.fprintf exit_time_report "Chrome still running %.2fs after %s\n%!" seconds_waited after);
  Alcotest.(check (list string)) "Chrome processes left" [] chrome_command_lines_left;
  Lwt.return_unit

(* the TCP ports the running Chrome processes listen on; fails the test when there is no Chrome process to check *)
let list_chrome_listening_ports () =
  let chrome_pids = Browser_helpers.find_chrome_pids () in
  Alcotest.(check bool) "Chrome processes found" true (chrome_pids <> []);
  Browser_helpers.find_listening_tcp_ports ~pids:chrome_pids

(* 41234 for ws_url "ws://127.0.0.1:41234/devtools/browser/<id>" *)
let get_devtools_port chrome =
  let authority = Browser_helpers.get_devtools_authority chrome in
  match String.split_on_char ':' authority |> List.rev with
  | port :: _host -> int_of_string port
  | [] -> Alcotest.failf "no port in %s" authority

(* the port launch shows that the check sees a listening socket when there is one *)
let test_no_listening_socket () =
  let%lwt () =
    Cdp_lwt.Chrome.with_launch (fun (_chrome : Cdp_lwt.Chrome.t) ->
      Alcotest.(check (list int)) "pipe launch: listening TCP ports" [] (list_chrome_listening_ports ());
      Lwt.return_unit)
  in
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let devtools_port = get_devtools_port chrome in
    let listening_ports = list_chrome_listening_ports () in
    Alcotest.(check bool)
      (Printf.sprintf "port launch: port %d among the listening TCP ports [%s]" devtools_port
         (listening_ports |> List.map string_of_int |> String.concat "; "))
      true
      (List.mem devtools_port listening_ports);
    Lwt.return_unit)

(* closing the connection closes the pipe, and Chrome exits by itself; with_launch's kill then removes the profile *)
let test_closed_connection_ends_chrome () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    Cdp_lwt.Chrome.with_launch (fun chrome ->
      let connection = Cdp_lwt.Connection.create chrome.transport in
      let%lwt (_version : Cdp.Browser.Get_version.result) =
        Browser_helpers.call connection Cdp.Browser.Get_version.command
      in
      let closed_at = Unix.gettimeofday () in
      let%lwt () = Cdp_lwt.Connection.close connection in
      check_chrome_exits ~since:closed_at ~seconds:2.0 ~after:"the connection closed")
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

(* SIGKILL to every Chrome process, the crash reporter included, ends the reply pipe as Chrome ends a websocket *)
let test_call_after_chrome_died () =
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    Cdp_lwt.Connection.with_connection chrome.transport (fun connection ->
      let chrome_pids = Browser_helpers.find_chrome_pids () in
      Alcotest.(check bool) "Chrome processes found" true (chrome_pids <> []);
      List.iter
        (fun pid ->
          match Unix.kill pid Sys.sigkill with
          | () -> ()
          | exception Unix.Unix_error (Unix.ESRCH, _call, _argument) -> ())
        chrome_pids;
      match%lwt
        Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a call after Chrome died never failed"
          (Browser_helpers.call connection Cdp.Browser.Get_version.command)
      with
      | Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure))

(* the profile dirs in the temp dir, which a helper that died without cleanup leaves *)
let remove_profiles () =
  Sys.readdir (Filename.get_temp_dir_name ())
  |> Array.iter (fun entry ->
    match String.starts_with ~prefix:"cdp-chrome-" entry with
    | false -> ()
    | true -> Sys.command ("rm -rf " ^ Filename.quote (Filename.concat (Filename.get_temp_dir_name ()) entry)) |> ignore)

(* runs launch_and_wait.exe until it says "ready", then [scenario]; after, SIGKILLs its job and removes its profile *)
let with_ready_helper scenario =
  let helper = Filename.concat (Filename.dirname Sys.executable_name) "launch_and_wait.exe" in
  let environment = Array.append [| "TMPDIR=" ^ Filename.get_temp_dir_name () |] (Unix.environment ()) in
  let helper_process = Lwt_process.open_process_in ~env:environment ("", [| helper |]) in
  Lwt.finalize
    (fun () ->
      let%lwt ready =
        Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper never launched its Chrome"
          (Lwt_io.read_line helper_process#stdout)
      in
      Alcotest.(check string) "helper ready" "ready" ready;
      Alcotest.(check bool) "Chrome running" true (Browser_helpers.find_chrome_command_lines () <> []);
      scenario helper_process)
    (fun () ->
      (try Unix.kill (-helper_process#pid) Sys.sigkill with Unix.Unix_error _ -> ());
      remove_profiles ();
      Lwt.return_unit)

(* fails the test unless the helper ended from [signal] *)
let check_helper_signalled ~signal ~signal_name helper_process =
  let%lwt status =
    Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper did not exit" helper_process#status
  in
  match status with
  | Unix.WSIGNALED received when received = signal -> Lwt.return_unit
  | Unix.WSIGNALED _ | Unix.WEXITED _ | Unix.WSTOPPED _ -> Alcotest.fail ("the helper did not end from " ^ signal_name)

type signal_case = {
  signal : int;
  signal_name : string;
}

(* a program with no signal handling of its own launches a Chrome; Ctrl-C or SIGTERM to its whole job, as a terminal or
   systemd sends them, ends the program and its Chrome. The profile can stay, since the program dies without cleanup *)
let test_signal_stops_chrome () =
  Lwt_list.iter_s
    (fun { signal; signal_name } ->
      with_ready_helper (fun helper_process ->
        let signalled_at = Unix.gettimeofday () in
        Unix.kill (-helper_process#pid) signal;
        let%lwt () = check_helper_signalled ~signal ~signal_name helper_process in
        check_chrome_exits ~since:signalled_at ~seconds:10.0 ~after:signal_name))
    [ { signal = Sys.sigint; signal_name = "SIGINT" }; { signal = Sys.sigterm; signal_name = "SIGTERM" } ]

(* the helper dies with no cleanup and its Chrome gets no signal: Chrome exits once its command pipe ends *)
let test_owner_sigkill_ends_chrome () =
  with_ready_helper (fun helper_process ->
    let killed_at = Unix.gettimeofday () in
    Unix.kill helper_process#pid Sys.sigkill;
    let%lwt () = check_helper_signalled ~signal:Sys.sigkill ~signal_name:"SIGKILL" helper_process in
    check_chrome_exits ~since:killed_at ~seconds:2.0 ~after:"SIGKILL to the owner alone")

(* runs last: with stdin closed, the command pipe or /dev/null takes fd 0, which Chrome's shell must still get *)
let test_launch_after_stdin_closed () =
  Unix.close Unix.stdin;
  Lwt_list.iter_s
    (fun transport_kind ->
      Browser_helpers.with_connection ~transport_kind ~extra_args:[] (fun connection ->
        let%lwt (_version : Cdp.Browser.Get_version.result) =
          Browser_helpers.call connection Cdp.Browser.Get_version.command
        in
        Lwt.return_unit))
    [ Browser_helpers.Pipe; Browser_helpers.Websocket ]

let () =
  Browser_helpers.use_private_temp_dir ();
  Lwt_main.run
    (Alcotest_lwt.run "browser launch"
       [
         ( "launch",
           [
             Browser_helpers.define_test "a pipe launch answers a call" test_pipe_launch_answers_call;
             Browser_helpers.define_test "launch reads its own first reply" test_launch_reads_own_first_reply;
             Browser_helpers.define_test "a pipe launch has no listening TCP socket, and a port launch has its own"
               test_no_listening_socket;
             Browser_helpers.define_test "closing the connection ends Chrome, and kill still removes the profile"
               test_closed_connection_ends_chrome;
             Browser_helpers.define_test "a call after Chrome died fails with Connection_closed"
               test_call_after_chrome_died;
             Browser_helpers.define_test "a silently exiting binary fails typed and leaves no profile" test_silent_exit;
             Browser_helpers.define_test "a binary that writes to stderr and exits fails typed with its stderr"
               test_stderr_then_exit;
             Browser_helpers.define_test "a missing executable fails typed before spawning" test_missing_executable;
             Browser_helpers.define_test "a binary that never answers times out typed and cleans up" test_never_answers;
             Browser_helpers.define_test "a script with no #! line launches, over the pipe and over the port"
               test_script_without_shebang;
             Browser_helpers.define_test "a DevTools line that ends with CRLF gives a ws_url without the CR"
               test_crlf_announcement;
             Browser_helpers.define_test "a pipe launch that times out keeps a DevTools line in its stderr tail"
               test_announcement_in_stderr_tail;
             Browser_helpers.define_test
               "a cancelled close of Chrome's stderr reaches no async exception hook, and the port launch fails typed"
               test_cancelled_stderr_close;
             Browser_helpers.define_test
               "a --remote-debugging- or -remote-debugging- flag in extra_args, also after whitespace, fails launch \
                before anything starts"
               test_debugging_flag_refused;
             Browser_helpers.define_test "a spawn that fails leaves no profile" test_failed_spawn_leaves_no_profile;
             Browser_helpers.define_test "a reply over max_message_size fails typed on a pipe launch"
               test_pipe_reply_over_cap;
             Browser_helpers.define_test "a cap below Chrome's first reply fails launch" test_cap_below_first_reply;
             Browser_helpers.define_test
               "kill stops Chrome and removes the profile when Lwt_unix.cancel_jobs fails its close of the pipe"
               test_kill_after_cancelled_close;
             Browser_helpers.define_test "with_launch kills chrome and removes the profile when the callback raises"
               test_with_launch_cleans_up_after_raise;
             Browser_helpers.define_test "a port launch gives a ws:// address" test_port_launch_address;
             Browser_helpers.define_test "a fixed devtools port is honored in the announced address" test_fixed_port;
             Browser_helpers.define_test_with_time_limit ~seconds:150.0
               "Ctrl-C or SIGTERM ends a program and its Chrome" test_signal_stops_chrome;
             Browser_helpers.define_test_with_time_limit ~seconds:90.0
               "SIGKILL to the owner's pid alone ends its Chrome within 2 s" test_owner_sigkill_ends_chrome;
             Browser_helpers.define_test_with_time_limit ~seconds:180.0
               "20 launch-and-kill cycles leave no Chrome process and no profile" test_kill_leaves_no_process_or_profile;
             Browser_helpers.define_test "a program that closed its stdin can launch" test_launch_after_stdin_closed;
           ] );
       ])
