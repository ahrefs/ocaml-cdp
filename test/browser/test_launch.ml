(* Launching Chrome: each failure is typed and leaves no profile directory behind. *)

let count_profile_dirs = Browser_helpers.count_profile_dirs

let check_no_profile_left ~dirs_before = Alcotest.(check int) "profile dirs" dirs_before (count_profile_dirs ())

(* the two kinds of launch, for the failure cases both share *)
type launch_kind = {
  launch_name : string;
  (* a launch that unexpectedly started a Chrome kills it at once *)
  start_launch : executable:string -> timeout:float -> extra_args:string list -> unit Lwt.t;
}

let pipe_launch =
  {
    launch_name = "launch";
    start_launch =
      (fun ~executable ~timeout ~extra_args ->
        let%lwt chrome = Cdp_lwt.Chrome.launch ~executable ~timeout ~extra_args () in
        chrome.kill ());
  }

let port_launch =
  {
    launch_name = "launch_with_port";
    start_launch =
      (fun ~executable ~timeout ~extra_args ->
        let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable ~timeout ~extra_args () in
        chrome.kill ());
  }

let launch_kinds = [ pipe_launch; port_launch ]

let default_timeout = 15.0

(* how long a test waits for something before it fails *)
let wait_limit_seconds = 10.0

(* an executable that is on no PATH *)
let missing_executable = "not-a-chrome-anywhere"

(* the last command of a fake Chrome that keeps running: a sleep of 30 s in the same pid *)
let exec_sleep_command = "exec sleep 30"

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
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = []; exit_status = _ }) -> Lwt.return_unit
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
      | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [ "boom" ]; exit_status = _ }) ->
        Lwt.return_unit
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
            (start_launch ~executable:missing_executable ~timeout:default_timeout ~extra_args:[])
        with
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Executable_not_found executable)
          when String.equal executable missing_executable ->
          Lwt.return_unit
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

(* polls every 10 ms until [is_done ()]; fails the test after [seconds] *)
let wait_until ~seconds ~hang_message is_done =
  let rec poll () =
    match is_done () with
    | true -> Lwt.return_unit
    | false ->
      let%lwt () = Lwt_unix.sleep 0.01 in
      poll ()
  in
  Browser_helpers.fail_after ~seconds ~hang_message (poll ())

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
    ~body:(String.concat "\n" [ "echo $$ > " ^ Filename.quote pid_file; exec_sleep_command ])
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

(* e.g. "WEXITED 1" *)
let describe_exit_status status =
  match status with
  | Unix.WEXITED code -> Printf.sprintf "WEXITED %d" code
  | Unix.WSIGNALED signal -> Printf.sprintf "WSIGNALED %d" signal
  | Unix.WSTOPPED signal -> Printf.sprintf "WSTOPPED %d" signal

let exit_status_testable =
  Alcotest.of_pp (fun formatter status -> describe_exit_status status |> Format.pp_print_string formatter)

(* this launch of [executable] fails with Exited_early, these stderr lines and this exit status *)
let check_launch_exited_early ~launch_kind:{ launch_name; start_launch } ~executable ~expected_stderr
  ~expected_exit_status =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    match%lwt Browser_helpers.get_failure (start_launch ~executable ~timeout:default_timeout ~extra_args:[]) with
    | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr; exit_status }) ->
      Alcotest.(check (list string)) (launch_name ^ ": stderr") expected_stderr stderr;
      Alcotest.(check (option exit_status_testable))
        (launch_name ^ ": exit status") (Some expected_exit_status) exit_status;
      Lwt.return_unit
    | other_failure -> fail_unexpected ~launch_name other_failure
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

let check_exited_early ~executable ~expected_stderr ~expected_exit_status =
  Lwt_list.iter_s
    (fun launch_kind -> check_launch_exited_early ~launch_kind ~executable ~expected_stderr ~expected_exit_status)
    launch_kinds

let test_early_exit_gives_exit_status () =
  let%lwt () =
    with_script ~name:"cdp-test-exits-with-1" ~body:"exit 1" (fun script ->
      check_exited_early ~executable:script ~expected_stderr:[] ~expected_exit_status:(Unix.WEXITED 1))
  in
  let%lwt () =
    with_script ~name:"cdp-test-boom-binary" ~body:"echo boom >&2; exit 1" (fun boom_binary ->
      check_exited_early ~executable:boom_binary ~expected_stderr:[ "boom" ] ~expected_exit_status:(Unix.WEXITED 1))
  in
  with_script ~name:"cdp-test-kills-itself" ~body:"kill -9 $$" (fun script ->
    check_exited_early ~executable:script ~expected_stderr:[] ~expected_exit_status:(Unix.WSIGNALED Sys.sigkill))

type closed_end_case = {
  launch_kind : launch_kind;
  (* closes the end this launch waits on: the reply pipe is the script's fd 4 *)
  close_command : string;
}

let closed_end_cases =
  [
    { launch_kind = pipe_launch; close_command = "exec 4>&-" };
    { launch_kind = port_launch; close_command = "exec 2>&-" };
  ]

(* a script that writes its pid to [pid_file], runs [close_command], then sleeps 30 s *)
let with_closed_end_script ~pid_file ~close_command scenario =
  with_script ~name:"cdp-test-closed-end"
    ~body:(String.concat "\n" [ "echo $$ > " ^ Filename.quote pid_file; close_command; exec_sleep_command ])
    scenario

(* the launch sees that end and waits 1 s for the exit, which comes after 0.3 s *)
let test_closed_end_then_exit_gives_exit_status () =
  Lwt_list.iter_s
    (fun { launch_kind; close_command } ->
      with_script ~name:"cdp-test-closed-end-then-exit" ~body:(close_command ^ "\nsleep 0.3\nexit 3") (fun script ->
        check_launch_exited_early ~launch_kind ~executable:script ~expected_stderr:[]
          ~expected_exit_status:(Unix.WEXITED 3)))
    closed_end_cases

(* the launch sees that end, waits 1 s for an exit that does not come, then stops the script *)
let test_closed_end_gives_no_exit_status () =
  let pid_file = Filename.concat (Filename.get_temp_dir_name ()) "cdp-test-closed-end.pid" in
  Lwt_list.iter_s
    (fun { launch_kind = { launch_name; start_launch }; close_command } ->
      with_closed_end_script ~pid_file ~close_command (fun script ->
        let dirs_before = count_profile_dirs () in
        let%lwt () =
          match%lwt
            Browser_helpers.get_failure (start_launch ~executable:script ~timeout:default_timeout ~extra_args:[])
          with
          | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = _; exit_status = None }) ->
            Lwt.return_unit
          | other_failure -> fail_unexpected ~launch_name other_failure
        in
        read_and_remove_pid ~launch_name pid_file |> check_process_gone ~launch_name;
        check_no_profile_left ~dirs_before;
        Lwt.return_unit))
    closed_end_cases

let check_cancelled ~case_name promise =
  match%lwt Browser_helpers.get_failure promise with
  | Lwt.Canceled -> Lwt.return_unit
  | other_failure -> fail_unexpected ~launch_name:case_name other_failure

(* the launch is cancelled 0.5 s after the script wrote its pid, so inside its 1 s wait for the exit *)
let test_cancelled_exit_wait_stops_script () =
  let pid_file = Filename.concat (Filename.get_temp_dir_name ()) "cdp-test-closed-end.pid" in
  Lwt_list.iter_s
    (fun { launch_kind = { launch_name; start_launch }; close_command } ->
      with_closed_end_script ~pid_file ~close_command (fun script ->
        let dirs_before = count_profile_dirs () in
        let launching = start_launch ~executable:script ~timeout:default_timeout ~extra_args:[] in
        let%lwt () =
          wait_until ~seconds:wait_limit_seconds ~hang_message:(launch_name ^ ": the script wrote no pid") (fun () ->
            Sys.file_exists pid_file)
        in
        let%lwt () = Lwt_unix.sleep 0.5 in
        Lwt.cancel launching;
        let%lwt () = check_cancelled ~case_name:launch_name launching in
        read_and_remove_pid ~launch_name pid_file |> check_process_gone ~launch_name;
        check_no_profile_left ~dirs_before;
        Lwt.return_unit))
    closed_end_cases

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
    ~body:
      (String.concat "\n" [ Printf.sprintf "printf 'DevTools listening on %s\\r\\n' >&2" address; exec_sleep_command ])
    (fun script ->
      Cdp_lwt.Chrome.with_launch_with_port ~executable:script (fun chrome ->
        Alcotest.(check string) "ws_url" address chrome.ws_url;
        Lwt.return_unit))

(* e.g. a wrapper that starts Chrome on a port: the pipe never answers, and the stderr tail shows the address *)
let test_announcement_in_stderr_tail () =
  let announcement = "DevTools listening on ws://127.0.0.1:9/devtools/browser/tail" in
  with_script ~name:"cdp-test-port-announcement"
    ~body:(String.concat "\n" [ "echo " ^ Filename.quote announcement ^ " >&2"; exec_sleep_command ])
    (fun script ->
      match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:script ~timeout:1.0 ()) with
      | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Start_timeout { timeout = _waited; stderr }) ->
        Alcotest.(check (list string)) "stderr" [ announcement ] stderr;
        Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure)

(* [hook] is Lwt.async_exception_hook while [scenario] runs; the previous hook is put back after *)
let with_async_exception_hook ~hook scenario =
  let previous_hook = !Lwt.async_exception_hook in
  Lwt.async_exception_hook := hook;
  Lwt.finalize scenario (fun () ->
    Lwt.async_exception_hook := previous_hook;
    Lwt.return_unit)

(* what reaches Lwt.async_exception_hook while [scenario] runs is recorded, instead of ending the program *)
let with_recorded_async_exceptions scenario =
  let recorded = ref [] in
  with_async_exception_hook
    ~hook:(fun failure -> recorded := Printexc.to_string failure :: !recorded)
    (fun () -> scenario recorded)

(* Lwt_unix.cancel_jobs at each Lwt.pause while [scenario] runs, so a job such as a close is cancelled as it starts *)
let with_jobs_cancelled_at_each_pause scenario =
  Lwt.register_pause_notifier (fun (_paused_count : int) -> Lwt_unix.cancel_jobs ());
  Lwt.finalize scenario (fun () ->
    Lwt.register_pause_notifier ignore;
    Lwt.return_unit)

(* a wrapper closes its stderr and keeps running, and the program cancels Lwt_unix's jobs while that stderr closes *)
let test_cancelled_stderr_close () =
  with_script ~name:"cdp-test-closes-stderr"
    ~body:(String.concat "\n" [ "exec 2>&-"; exec_sleep_command ])
    (fun script ->
      with_recorded_async_exceptions (fun recorded ->
        let%lwt failure =
          with_jobs_cancelled_at_each_pause (fun () ->
            Browser_helpers.get_failure (Cdp_lwt.Chrome.launch_with_port ~executable:script ~timeout:2.0 ()))
        in
        Alcotest.(check (list string)) "exceptions that reached Lwt.async_exception_hook" [] !recorded;
        match failure with
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = []; exit_status = _ }) -> Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name:"launch_with_port" other_failure))

(* the missing executable shows that the check runs before anything else *)
let test_debugging_flag_refused () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    Lwt_list.iter_s
      (fun debugging_flag ->
        match%lwt
          Browser_helpers.get_failure
            (Cdp_lwt.Chrome.launch ~executable:missing_executable ~extra_args:[ "--mute-audio"; debugging_flag ] ())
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

(* 4 MiB, over the limit for one exec argument on Linux and macOS *)
let oversized_argument = String.make (4 * 1024 * 1024) 'x'

let test_failed_spawn_leaves_no_profile () =
  Lwt_list.iter_s
    (fun { launch_name; start_launch } ->
      let dirs_before = count_profile_dirs () in
      let fds_before = count_open_fds () in
      let%lwt () =
        match%lwt
          Browser_helpers.get_failure
            (start_launch ~executable:Cdp_lwt.Chrome.default_executable ~timeout:default_timeout
               ~extra_args:[ oversized_argument ])
        with
        | Unix.Unix_error (Unix.E2BIG, _call, _argument) -> Lwt.return_unit
        | other_failure -> fail_unexpected ~launch_name other_failure
      in
      Alcotest.(check int) (launch_name ^ ": open fds") fds_before (count_open_fds ());
      check_no_profile_left ~dirs_before;
      Lwt.return_unit)
    launch_kinds

(* a launch of a fake Chrome that becomes ready through [ready_command] *)
type ready_launch = {
  ready_launch_name : string;
  (* the reply to launch's own Browser.getVersion on fd 4, or a DevTools line on stderr *)
  ready_command : string;
  (* what on_stderr_line gets from [ready_command] *)
  ready_lines : string list;
  (* launches [executable] and returns its kill *)
  start_ready_launch : executable:string -> on_stderr_line:(string -> unit) option -> (unit -> unit Lwt.t) Lwt.t;
  (* runs [executable] through with_launch or with_launch_with_port; the callback gets the kill *)
  with_ready_launch :
    executable:string -> on_stderr_line:(string -> unit) -> ((unit -> unit Lwt.t) -> unit Lwt.t) -> unit Lwt.t;
}

let fake_announcement = "DevTools listening on ws://127.0.0.1:9/devtools/browser/fake"

(* the shell command that writes [fake_announcement] to stderr *)
let fake_announcement_command = "echo " ^ Filename.quote fake_announcement ^ " >&2"

let ready_launches =
  [
    {
      ready_launch_name = "launch";
      ready_command = {|printf '{"id":1,"result":{}}\000' >&4|};
      ready_lines = [];
      start_ready_launch =
        (fun ~executable ~on_stderr_line ->
          let%lwt chrome = Cdp_lwt.Chrome.launch ~executable ?on_stderr_line () in
          Lwt.return chrome.kill);
      with_ready_launch =
        (fun ~executable ~on_stderr_line callback ->
          Cdp_lwt.Chrome.with_launch ~executable ~on_stderr_line (fun chrome -> callback chrome.kill));
    };
    {
      ready_launch_name = "launch_with_port";
      ready_command = fake_announcement_command;
      ready_lines = [ fake_announcement ];
      start_ready_launch =
        (fun ~executable ~on_stderr_line ->
          let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable ?on_stderr_line () in
          Lwt.return chrome.kill);
      with_ready_launch =
        (fun ~executable ~on_stderr_line callback ->
          Cdp_lwt.Chrome.with_launch_with_port ~executable ~on_stderr_line (fun chrome -> callback chrome.kill));
    };
  ]

(* a shell command that waits until the file [quoted_path] exists, at most 10 s; [quoted_path] is a shell word *)
let wait_for_file_command quoted_path =
  Printf.sprintf "i=0; until [ -e %s ] || [ $i -ge 200 ]; do sleep 0.05; i=$((i + 1)); done" quoted_path

(* a path in the temp dir for a file the test creates to let a script go on; removed after [scenario] *)
let with_go_file ~name scenario =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  Lwt.finalize
    (fun () -> scenario path)
    (fun () ->
      (match Sys.remove path with
      | () -> ()
      | exception Sys_error _never_created -> ());
      Lwt.return_unit)

let create_go_file path = Out_channel.with_open_bin path ignore

(* an on_stderr_line that keeps each line it gets, and the lines kept so far, oldest first *)
module Line_recorder = struct
  type t = {
    record_line : string -> unit;
    get_lines : unit -> string list;
  }

  let make () =
    let lines = ref [] in
    { record_line = (fun line -> lines := line :: !lines); get_lines = (fun () -> List.rev !lines) }
end

(* an empty line, a line that ends with CRLF, one with two returns before its LF, and one of 5,000 bytes *)
let commands_before_ready =
  [
    {|printf '\n' >&2|};
    {|printf 'crlf\r\n' >&2|};
    {|printf 'two returns\r\r\n' >&2|};
    {|printf '%5000s\n' '' | tr ' ' x >&2|};
  ]

(* the script writes "after ready" once the test created the go file, which it does after the launch returned *)
let test_on_stderr_line_gets_every_line () =
  Lwt_list.iter_s
    (fun { ready_launch_name; ready_command; ready_lines; start_ready_launch; with_ready_launch = _ } ->
      let { Line_recorder.record_line; get_lines } = Line_recorder.make () in
      with_go_file ~name:"cdp-test-stderr-lines.go" (fun go_file ->
        with_script ~name:"cdp-test-stderr-lines"
          ~body:
            (commands_before_ready
             @ [
                 ready_command;
                 Filename.quote go_file |> wait_for_file_command;
                 "echo 'after ready' >&2";
                 exec_sleep_command;
               ]
            |> String.concat "\n")
          (fun script ->
            let%lwt kill = start_ready_launch ~executable:script ~on_stderr_line:(Some record_line) in
            Lwt.finalize
              (fun () ->
                create_go_file go_file;
                let%lwt () =
                  wait_until ~seconds:wait_limit_seconds ~hang_message:(ready_launch_name ^ ": no line after ready")
                    (fun () -> List.mem "after ready" (get_lines ()))
                in
                Alcotest.(check (list string))
                  (ready_launch_name ^ ": lines")
                  ([ ""; "crlf"; "two returns\r"; String.make 4096 'x' ] @ ready_lines @ [ "after ready" ])
                  (get_lines ());
                Lwt.return_unit)
              kill)))
    ready_launches

type hook_case = {
  hook_name : string;
  (* what the hook does after it recorded the exception *)
  finish_hook : unit -> unit;
}

let hook_cases =
  [
    { hook_name = "a hook that returns"; finish_hook = ignore };
    { hook_name = "a hook that raises too"; finish_hook = (fun () -> failwith "the hook raised") };
  ]

let first_line_failure = Failure "on_stderr_line raised on the first line"

(* the script writes "one", "two" and "three", then becomes ready; on_stderr_line raises on "one" *)
let test_raising_on_stderr_line () =
  Lwt_list.iter_s
    (fun { hook_name; finish_hook } ->
      Lwt_list.iter_s
        (fun { ready_launch_name; ready_command; ready_lines; start_ready_launch; with_ready_launch = _ } ->
          let case_name = ready_launch_name ^ ", " ^ hook_name in
          let { Line_recorder.record_line; get_lines } = Line_recorder.make () in
          let raise_on_first_line line =
            record_line line;
            match line with
            | "one" -> raise first_line_failure
            | _other_line -> ()
          in
          let hook_failures = ref [] in
          let record_failure failure =
            hook_failures := Printexc.to_string failure :: !hook_failures;
            finish_hook ()
          in
          with_script ~name:"cdp-test-raising-line"
            ~body:
              (String.concat "\n"
                 [ "echo one >&2"; "echo two >&2"; "echo three >&2"; ready_command; exec_sleep_command ])
            (fun script ->
              with_async_exception_hook ~hook:record_failure (fun () ->
                let%lwt kill = start_ready_launch ~executable:script ~on_stderr_line:(Some raise_on_first_line) in
                Lwt.finalize
                  (fun () ->
                    let%lwt () =
                      wait_until ~seconds:wait_limit_seconds ~hang_message:(case_name ^ ": no third line") (fun () ->
                        List.mem "three" (get_lines ()))
                    in
                    Alcotest.(check (list string))
                      (case_name ^ ": exceptions that reached the hook")
                      [ Printexc.to_string first_line_failure ]
                      !hook_failures;
                    Alcotest.(check (list string))
                      (case_name ^ ": lines")
                      ([ "one"; "two"; "three" ] @ ready_lines)
                      (get_lines ());
                    Lwt.return_unit)
                  kill)))
        ready_launches)
    hook_cases

(* on SIGTERM the script writes "bye" and exits; its trap and its sleep, which does not hold stderr, start before it is
   ready *)
let check_last_line_before_kill_returns
  { ready_launch_name; ready_command; ready_lines; start_ready_launch; with_ready_launch = _ } =
  let { Line_recorder.record_line; get_lines } = Line_recorder.make () in
  with_script ~name:"cdp-test-last-line"
    ~body:
      (String.concat "\n"
         [ "trap 'echo bye >&2; kill $!; exit 0' TERM"; "sleep 30 2>/dev/null 3<&- 4>&- &"; ready_command; "wait $!" ])
    (fun script ->
      let%lwt kill = start_ready_launch ~executable:script ~on_stderr_line:(Some record_line) in
      let%lwt () = kill () in
      Alcotest.(check (list string))
        (ready_launch_name ^ ": lines when kill returned")
        (ready_lines @ [ "bye" ]) (get_lines ());
      Lwt.return_unit)

(* a child holds the script's stderr for 4 s after the script exits and writes "late" at 3 s *)
let check_kill_with_held_stderr
  ~ready_launch:{ ready_launch_name; ready_command; ready_lines = _; start_ready_launch; with_ready_launch = _ }
  ~on_stderr_line =
  let stderr_holder =
    {|sh -c 'while kill -0 $1 2>/dev/null; do sleep 0.05; done; sleep 3; echo late >&2; sleep 1' holder $$ 3<&- 4>&- &|}
  in
  with_script ~name:"cdp-test-held-stderr"
    ~body:(String.concat "\n" [ stderr_holder; ready_command; exec_sleep_command ])
    (fun script ->
      let%lwt kill = start_ready_launch ~executable:script ~on_stderr_line in
      let kill_started_at = Unix.gettimeofday () in
      let%lwt () = kill () in
      let kill_seconds = Unix.gettimeofday () -. kill_started_at in
      Alcotest.(check bool)
        (Printf.sprintf "%s: kill took %.2f s, from 0.9 s to 3 s" ready_launch_name kill_seconds)
        true
        (kill_seconds >= 0.9 && kill_seconds < 3.0);
      Lwt.return_unit)

let check_no_line_after_kill ready_launch =
  let { ready_launch_name; ready_command = _; ready_lines; start_ready_launch = _; with_ready_launch = _ } =
    ready_launch
  in
  let { Line_recorder.record_line; get_lines } = Line_recorder.make () in
  let%lwt () = check_kill_with_held_stderr ~ready_launch ~on_stderr_line:(Some record_line) in
  let%lwt () = Lwt_unix.sleep 4.0 in
  Alcotest.(check (list string)) (ready_launch_name ^ ": lines 4 s after kill returned") ready_lines (get_lines ());
  Lwt.return_unit

(* the scripts' stderr holders end by themselves 4 s after the scripts' exit *)
let test_kill_waits_for_end_of_stderr () =
  let%lwt () = Lwt_list.iter_s check_last_line_before_kill_returns ready_launches in
  let%lwt () =
    Lwt_list.iter_s (fun ready_launch -> check_kill_with_held_stderr ~ready_launch ~on_stderr_line:None) ready_launches
  in
  Lwt_list.iter_s check_no_line_after_kill ready_launches

(* 2,000 lines of 100 bytes at 1.5 ms each: about 60 ms for one read of 4,096 bytes, about 3 s in all *)
let flood_line = String.make 99 'x'

let flood_line_count = 2000

(* reads the clock in a loop until [seconds] passed, with no sleep call *)
let wait_without_sleeping ~seconds =
  let ends_at = Unix.gettimeofday () +. seconds in
  let rec check_clock () =
    match Unix.gettimeofday () >= ends_at with
    | true -> ()
    | false -> check_clock ()
  in
  check_clock ()

(* runs [scenario] next to a loop that wakes every 10 ms; returns the longest time between two wakes, up to the end *)
let measure_longest_tick_gap scenario =
  let last_tick = ref (Unix.gettimeofday ()) in
  let longest_gap = ref 0.0 in
  let note_tick () =
    let now = Unix.gettimeofday () in
    longest_gap := Float.max !longest_gap (now -. !last_tick);
    last_tick := now
  in
  let rec tick () =
    let%lwt () = Lwt_unix.sleep 0.01 in
    note_tick ();
    tick ()
  in
  let ticking = tick () in
  let%lwt () =
    Lwt.finalize scenario (fun () ->
      Lwt.cancel ticking;
      Lwt.return_unit)
  in
  note_tick ();
  Lwt.return !longest_gap

(* the script floods its stderr once the test created the go file, which it does after the launch returned *)
let test_slow_on_stderr_line_under_flood () =
  Lwt_list.iter_s
    (fun { ready_launch_name; ready_command; ready_lines = _; start_ready_launch; with_ready_launch = _ } ->
      let flood_lines_taken = ref 0 in
      let take_line_slowly line =
        match String.equal line flood_line with
        | false -> ()
        | true ->
          wait_without_sleeping ~seconds:0.0015;
          incr flood_lines_taken
      in
      with_go_file ~name:"cdp-test-flood.go" (fun go_file ->
        with_script ~name:"cdp-test-flood"
          ~body:
            (String.concat "\n"
               [
                 ready_command;
                 Filename.quote go_file |> wait_for_file_command;
                 Printf.sprintf "yes %s | head -n %d >&2" flood_line flood_line_count;
                 exec_sleep_command;
               ])
          (fun script ->
            let%lwt kill = start_ready_launch ~executable:script ~on_stderr_line:(Some take_line_slowly) in
            Lwt.finalize
              (fun () ->
                let%lwt longest_gap =
                  measure_longest_tick_gap (fun () ->
                    create_go_file go_file;
                    wait_until ~seconds:30.0 ~hang_message:(ready_launch_name ^ ": the flood did not end") (fun () ->
                      !flood_lines_taken = flood_line_count))
                in
                Alcotest.(check bool)
                  (Printf.sprintf "%s: longest gap between ticks %.2f s, under 1 s" ready_launch_name longest_gap)
                  true (longest_gap < 1.0);
                Lwt.return_unit)
              kill)))
    ready_launches

let cancel_delay_seconds = 0.2

(* calls kill and cancels that call 0.2 s later; returns the kill *)
let cancel_called_kill ~ready_launch ~case_name ~executable ~on_stderr_line =
  let { ready_launch_name = _; ready_command = _; ready_lines = _; start_ready_launch; with_ready_launch = _ } =
    ready_launch
  in
  let%lwt kill = start_ready_launch ~executable ~on_stderr_line:(Some on_stderr_line) in
  let killing = kill () in
  let%lwt () = Lwt_unix.sleep cancel_delay_seconds in
  Lwt.cancel killing;
  let%lwt () = check_cancelled ~case_name killing in
  Lwt.return kill

(* runs with_launch or with_launch_with_port and cancels it 0.2 s into its kill; returns the kill *)
let cancel_with_launch_in_its_kill ~ready_launch ~case_name ~executable ~on_stderr_line =
  let { ready_launch_name = _; ready_command = _; ready_lines = _; start_ready_launch = _; with_ready_launch } =
    ready_launch
  in
  let callback_called, resolve_callback_called = Lwt.wait () in
  let running =
    with_ready_launch ~executable ~on_stderr_line (fun kill ->
      Lwt.wakeup_later resolve_callback_called kill;
      Lwt.return_unit)
  in
  let%lwt kill = callback_called in
  let%lwt () = Lwt_unix.sleep cancel_delay_seconds in
  Lwt.cancel running;
  let%lwt () = check_cancelled ~case_name running in
  Lwt.return kill

(* a way to cancel the kill of a ready launch 0.2 s after it started *)
type kill_cancellation = {
  (* e.g. "launch, its kill cancelled" for "launch" *)
  name_case : string -> string;
  (* launches [executable], cancels its kill, checks that the cancelled promise failed with Canceled, returns the kill *)
  cancel_kill :
    ready_launch:ready_launch ->
    case_name:string ->
    executable:string ->
    on_stderr_line:(string -> unit) ->
    (unit -> unit Lwt.t) Lwt.t;
}

let kill_cancellations =
  [
    { name_case = (fun launch_name -> launch_name ^ ", its kill cancelled"); cancel_kill = cancel_called_kill };
    {
      name_case = (fun launch_name -> "with_" ^ launch_name ^ " cancelled in its kill");
      cancel_kill = cancel_with_launch_in_its_kill;
    };
  ]

(* a child holds the script's stderr and writes "late" once the go file exists, which the test creates after the cancel *)
let check_cancelled_kill_ends_lines ~kill_cancellation:{ name_case; cancel_kill } ~ready_launch =
  let { ready_launch_name; ready_command; ready_lines; start_ready_launch = _; with_ready_launch = _ } = ready_launch in
  let case_name = name_case ready_launch_name in
  let { Line_recorder.record_line; get_lines } = Line_recorder.make () in
  with_go_file ~name:"cdp-test-cancelled-kill.go" (fun go_file ->
    let stderr_holder =
      Printf.sprintf {|sh -c '%s; echo late >&2' holder %s 3<&- 4>&- &|} (wait_for_file_command {|"$1"|})
        (Filename.quote go_file)
    in
    with_script ~name:"cdp-test-cancelled-kill"
      ~body:(String.concat "\n" [ stderr_holder; ready_command; exec_sleep_command ])
      (fun script ->
        let%lwt kill = cancel_kill ~ready_launch ~case_name ~executable:script ~on_stderr_line:record_line in
        create_go_file go_file;
        let%lwt () = kill () in
        Alcotest.(check (list string)) (case_name ^ ": lines when the stop ended") ready_lines (get_lines ());
        Lwt.return_unit))

let test_cancelled_kill_ends_lines () =
  Lwt_list.iter_s
    (fun kill_cancellation ->
      Lwt_list.iter_s
        (fun ready_launch -> check_cancelled_kill_ends_lines ~kill_cancellation ~ready_launch)
        ready_launches)
    kill_cancellations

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
  let killing = chrome.kill () in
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
        Browser_helpers.wait_for_failure ~seconds:wait_limit_seconds
          ~hang_message:"a call after Chrome died never failed"
          (Browser_helpers.call connection Cdp.Browser.Get_version.command)
      with
      | Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
      | other_failure -> fail_unexpected ~launch_name:"launch" other_failure))

let remove_folder path = Sys.command ("rm -rf " ^ Filename.quote path) |> ignore

(* the temporary profiles in the temp dir, e.g. "cdp-chrome-1a2b3c4d" *)
let list_profile_names () =
  Filename.get_temp_dir_name ()
  |> Sys.readdir
  |> Array.to_list
  |> List.filter (String.starts_with ~prefix:"cdp-chrome-")

(* the profile dirs in the temp dir, which a helper that died without cleanup leaves *)
let remove_profiles () =
  list_profile_names () |> List.iter (fun name -> Filename.concat (Filename.get_temp_dir_name ()) name |> remove_folder)

let launch_and_wait_path = Filename.concat (Filename.dirname Sys.executable_name) "launch_and_wait.exe"

(* runs launch_and_wait.exe with [arguments] until it says "ready" and [find_helper_chrome] lists a process, then
   [scenario]; after, SIGKILLs its job and removes the temporary profiles *)
let with_ready_helper ~arguments ~find_helper_chrome scenario =
  let environment = Array.append [| "TMPDIR=" ^ Filename.get_temp_dir_name () |] (Unix.environment ()) in
  let helper_process =
    Lwt_process.open_process_in ~env:environment ("", Array.of_list (launch_and_wait_path :: arguments))
  in
  Lwt.finalize
    (fun () ->
      let%lwt ready =
        Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper never launched its Chrome"
          (Lwt_io.read_line helper_process#stdout)
      in
      Alcotest.(check string) "helper ready" "ready" ready;
      Alcotest.(check bool) "Chrome running" true (find_helper_chrome () <> []);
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
      with_ready_helper ~arguments:[] ~find_helper_chrome:Browser_helpers.find_chrome_command_lines
        (fun helper_process ->
        let signalled_at = Unix.gettimeofday () in
        Unix.kill (-helper_process#pid) signal;
        let%lwt () = check_helper_signalled ~signal ~signal_name helper_process in
        check_chrome_exits ~since:signalled_at ~seconds:wait_limit_seconds ~after:signal_name))
    [ { signal = Sys.sigint; signal_name = "SIGINT" }; { signal = Sys.sigterm; signal_name = "SIGTERM" } ]

(* the helper dies with no cleanup and its Chrome gets no signal: Chrome exits once its command pipe ends *)
let test_owner_sigkill_ends_chrome () =
  with_ready_helper ~arguments:[] ~find_helper_chrome:Browser_helpers.find_chrome_command_lines (fun helper_process ->
    let killed_at = Unix.gettimeofday () in
    Unix.kill helper_process#pid Sys.sigkill;
    let%lwt () = check_helper_signalled ~signal:Sys.sigkill ~signal_name:"SIGKILL" helper_process in
    check_chrome_exits ~since:killed_at ~seconds:2.0 ~after:"SIGKILL to the owner alone")

let owner_only_permissions = 0o700

(* a path in the temp dir that does not exist yet; whatever is at it is removed after [scenario] *)
let with_temp_folder ~name scenario =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  Lwt.finalize
    (fun () -> scenario path)
    (fun () ->
      remove_folder path;
      Lwt.return_unit)

(* e.g. a profile folder after Chrome wrote into it *)
let is_folder_with_files path =
  match Sys.readdir path with
  | exception Sys_error _missing -> false
  | entries -> Array.length entries > 0

let check_chrome_runs_on ~case_name ~folder =
  Alcotest.(check bool)
    (case_name ^ ": a Chrome process runs on " ^ folder)
    true
    (Browser_helpers.find_command_lines_using ~folder <> [])

(* polls for at most [seconds], since a helper can outlive its browser for a moment *)
let wait_until_no_chrome_on ~case_name ~folder ~seconds =
  wait_until ~seconds
    ~hang_message:(Printf.sprintf "%s: a Chrome process still runs on %s after %.0f s" case_name folder seconds)
    (fun () -> Browser_helpers.find_command_lines_using ~folder = [])

(* a real Chrome on [folder], given as user_data_dir: [while_running] runs, then Chrome is stopped *)
type folder_run = {
  folder_run_name : string;
  run_on_folder : folder:string -> while_running:(unit -> unit Lwt.t) -> unit Lwt.t;
}

let launch_then_kill =
  {
    folder_run_name = "launch, then kill";
    run_on_folder =
      (fun ~folder ~while_running ->
        let%lwt chrome = Cdp_lwt.Chrome.launch ~user_data_dir:folder () in
        Lwt.finalize while_running chrome.kill);
  }

let launch_with_port_then_kill =
  {
    folder_run_name = "launch_with_port, then kill";
    run_on_folder =
      (fun ~folder ~while_running ->
        let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~user_data_dir:folder () in
        Lwt.finalize while_running chrome.kill);
  }

let folder_runs =
  [
    launch_then_kill;
    launch_with_port_then_kill;
    {
      folder_run_name = "with_launch";
      run_on_folder =
        (fun ~folder ~while_running ->
          Cdp_lwt.Chrome.with_launch ~user_data_dir:folder (fun (_chrome : Cdp_lwt.Chrome.t) -> while_running ()));
    };
    {
      folder_run_name = "with_launch_with_port";
      run_on_folder =
        (fun ~folder ~while_running ->
          Cdp_lwt.Chrome.with_launch_with_port ~user_data_dir:folder (fun (_chrome : Cdp_lwt.Chrome.Port_launch.t) ->
            while_running ()));
    };
  ]

(* e.g. "profile 700" *)
let describe_folder_mode path = Printf.sprintf "%s %o" (Filename.basename path) (Unix.stat path).Unix.st_perm

(* the folder and its parent are missing at the launch *)
let test_given_folder_made_by_launch () =
  Lwt_list.iter_s
    (fun { folder_run_name; run_on_folder } ->
      with_temp_folder ~name:"cdp-test-given-made" (fun base ->
        Unix.mkdir base owner_only_permissions;
        let parent = Filename.concat base "parent" in
        let folder = Filename.concat parent "profile" in
        let dirs_before = count_profile_dirs () in
        run_on_folder ~folder ~while_running:(fun () ->
          check_chrome_runs_on ~case_name:folder_run_name ~folder;
          Alcotest.(check int)
            (folder_run_name ^ ": temporary profiles while Chrome runs")
            dirs_before (count_profile_dirs ());
          Alcotest.(check (list string))
            (folder_run_name ^ ": modes of the made folders")
            [ "parent 700"; "profile 700" ]
            (List.map describe_folder_mode [ parent; folder ]);
          wait_until ~seconds:5.0 ~hang_message:(folder_run_name ^ ": Chrome wrote nothing into the folder") (fun () ->
            is_folder_with_files folder))))
    [ launch_then_kill; launch_with_port_then_kill ]

(* a fresh folder in the temp dir is the working folder while [scenario] runs; after, the old one is put back *)
let with_temp_working_folder ~name scenario =
  with_temp_folder ~name (fun folder ->
    Unix.mkdir folder owner_only_permissions;
    let previous_folder = Sys.getcwd () in
    Sys.chdir folder;
    Lwt.finalize scenario (fun () ->
      Sys.chdir previous_folder;
      Lwt.return_unit))

(* "./cdp-test-relative//a/../profile/" reaches Chrome as <cwd>/cdp-test-relative/profile *)
let test_relative_user_data_dir () =
  with_temp_working_folder ~name:"cdp-test-relative-working" (fun () ->
    let base = Filename.concat (Sys.getcwd ()) "cdp-test-relative" in
    let%lwt chrome = Cdp_lwt.Chrome.launch ~user_data_dir:"./cdp-test-relative//a/../profile/" () in
    Lwt.finalize
      (fun () ->
        check_chrome_runs_on ~case_name:"launch" ~folder:(Filename.concat base "profile");
        Alcotest.(check bool) "launch: no folder a" false (Sys.file_exists (Filename.concat base "a"));
        Lwt.return_unit)
      chrome.kill)

(* with_launch on [user_data_dir] starts a Chrome that answers a call *)
let check_launch_answers_call ~user_data_dir =
  Cdp_lwt.Chrome.with_launch ~user_data_dir (fun chrome ->
    Cdp_lwt.Connection.with_connection chrome.transport (fun connection ->
      let%lwt (_version : Cdp.Browser.Get_version.result) =
        Browser_helpers.call connection Cdp.Browser.Get_version.command
      in
      Lwt.return_unit))

(* each run after the first is a new launch on the folder that the run before stopped *)
let test_given_folder_kept () =
  with_temp_folder ~name:"cdp-test-given-kept" (fun base ->
    let folder = Filename.concat base "profile" in
    let%lwt () =
      Lwt_list.iter_s
        (fun { folder_run_name; run_on_folder } ->
          let%lwt () =
            run_on_folder ~folder ~while_running:(fun () ->
              check_chrome_runs_on ~case_name:folder_run_name ~folder;
              Lwt.return_unit)
          in
          let%lwt () = wait_until_no_chrome_on ~case_name:folder_run_name ~folder ~seconds:2.0 in
          Alcotest.(check bool)
            (folder_run_name ^ ": the folder is kept with what Chrome wrote")
            true (is_folder_with_files folder);
          Lwt.return_unit)
        folder_runs
    in
    (* a new launch right after kill, with no wait *)
    let%lwt () = launch_then_kill.run_on_folder ~folder ~while_running:(fun () -> Lwt.return_unit) in
    check_launch_answers_call ~user_data_dir:folder)

(* what launch_and_wait.exe printed and how it ended, when it ended by itself *)
module Helper_end = struct
  type t = {
    helper_output : string;
    helper_status : Unix.process_status;
  }

  (* runs launch_and_wait.exe with [arguments] until it exits, then [scenario]; [extra_environment] comes before this
     process's environment. After, SIGKILLs what is left of its job *)
  let with_helper_to_end ~arguments ~extra_environment scenario =
    let environment =
      Array.concat [ extra_environment; [| "TMPDIR=" ^ Filename.get_temp_dir_name () |]; Unix.environment () ]
    in
    Lwt_process.with_process_in ~env:environment
      ("", Array.of_list (launch_and_wait_path :: arguments))
      (fun helper_process ->
        Lwt.finalize
          (fun () ->
            let%lwt helper_end =
              Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper did not exit"
                (let%lwt helper_output = Lwt_io.read helper_process#stdout in
                 let%lwt helper_status = helper_process#status in
                 Lwt.return { helper_output; helper_status })
            in
            scenario helper_end)
          (fun () ->
            (match Unix.kill (-helper_process#pid) Sys.sigkill with
            | () -> ()
            | exception Unix.Unix_error (_gone, _call, _argument) -> ());
            Lwt.return_unit))

  let check_helper_ended_normally ~case_name { helper_output; helper_status } =
    Alcotest.(check string) (case_name ^ ": helper output") "ready\n" helper_output;
    Alcotest.(check exit_status_testable) (case_name ^ ": helper exit status") (Unix.WEXITED 0) helper_status
end

(* the helper returns without kill, so the exit hook stops Chrome *)
let test_exit_hook_keeps_given_folder () =
  let%lwt () =
    with_temp_folder ~name:"cdp-test-exit-hook" (fun base ->
      let folder = Filename.concat base "profile" in
      let case_name = "given folder" in
      Helper_end.with_helper_to_end ~arguments:[ "--exit-without-kill"; "--port"; "--user-data-dir"; folder ]
        ~extra_environment:[||] (fun helper_end ->
        Helper_end.check_helper_ended_normally ~case_name helper_end;
        let%lwt () = wait_until_no_chrome_on ~case_name ~folder ~seconds:5.0 in
        Alcotest.(check bool)
          (case_name ^ ": the folder is kept with what Chrome wrote")
          true (is_folder_with_files folder);
        Lwt.return_unit))
  in
  let case_name = "temporary profile" in
  let dirs_before = count_profile_dirs () in
  Helper_end.with_helper_to_end ~arguments:[ "--exit-without-kill"; "--port" ] ~extra_environment:[||]
    (fun helper_end ->
    Helper_end.check_helper_ended_normally ~case_name helper_end;
    let%lwt () =
      wait_until ~seconds:5.0 ~hang_message:(case_name ^ ": a Chrome process still runs after 5 s") (fun () ->
        Browser_helpers.find_chrome_command_lines () = [])
    in
    check_no_profile_left ~dirs_before;
    Lwt.return_unit)

(* a fake Chrome for launch_with_port: it writes its BREAKPAD_DUMP_LOCATION to [location_file], puts a dump in that
   folder, then announces an address *)
let make_dump_location_body ~location_file =
  String.concat "\n"
    [
      Printf.sprintf {|printf '%%s' "$BREAKPAD_DUMP_LOCATION" > %s|} (Filename.quote location_file);
      {|mkdir -p "$BREAKPAD_DUMP_LOCATION" && touch "$BREAKPAD_DUMP_LOCATION/fake.dmp"|};
      fake_announcement_command;
      exec_sleep_command;
    ]

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* a given folder gets the dumps; a location set in the environment wins *)
let test_given_folder_gets_crash_dumps () =
  match Sys.getenv_opt "BREAKPAD_DUMP_LOCATION" with
  | Some location ->
    Alcotest.failf
      "BREAKPAD_DUMP_LOCATION is set to %S where the tests run, so no launch sets its own; unset \
       BREAKPAD_DUMP_LOCATION and run the tests again"
      location
  | None ->
    with_temp_folder ~name:"cdp-test-dumps" (fun base ->
      Unix.mkdir base owner_only_permissions;
      let folder = Filename.concat base "profile" in
      let location_file = Filename.concat base "location" in
      let own_location = Filename.concat base "own-dumps" in
      let dump_folder = Filename.concat folder "Crash Reports" in
      with_script ~name:"cdp-test-dump-location" ~body:(make_dump_location_body ~location_file) (fun script ->
        let%lwt chrome =
          Cdp_lwt.Chrome.launch_with_port ~executable:script ~user_data_dir:(folder ^ "/../profile/./") ()
        in
        let%lwt () = chrome.kill () in
        Alcotest.(check string) "given folder: BREAKPAD_DUMP_LOCATION" dump_folder (read_file location_file);
        Alcotest.(check bool)
          "given folder: the dump is kept after kill" true
          (Sys.file_exists (Filename.concat dump_folder "fake.dmp"));
        Sys.remove location_file;
        let case_name = "own location" in
        Helper_end.with_helper_to_end
          ~arguments:[ "--exit-without-kill"; "--port"; "--user-data-dir"; folder ]
          ~extra_environment:[| "CDP_CHROME=" ^ script; "BREAKPAD_DUMP_LOCATION=" ^ own_location |]
          (fun helper_end ->
            Helper_end.check_helper_ended_normally ~case_name helper_end;
            Alcotest.(check string) (case_name ^ ": BREAKPAD_DUMP_LOCATION") own_location (read_file location_file);
            Lwt.return_unit)))

(* the two kinds of launch with a profile folder, for the refusals and the failed spawn both share *)
type profile_launch = {
  profile_launch_name : string;
  (* a launch that unexpectedly started a Chrome kills it at once *)
  start_profile_launch : executable:string -> user_data_dir:string option -> extra_args:string list -> unit Lwt.t;
}

let profile_launches =
  [
    {
      profile_launch_name = "launch";
      start_profile_launch =
        (fun ~executable ~user_data_dir ~extra_args ->
          let%lwt chrome = Cdp_lwt.Chrome.launch ~executable ?user_data_dir ~extra_args () in
          chrome.kill ());
    };
    {
      profile_launch_name = "launch_with_port";
      start_profile_launch =
        (fun ~executable ~user_data_dir ~extra_args ->
          let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable ?user_data_dir ~extra_args () in
          chrome.kill ());
    };
  ]

(* the launch fails with Invalid_argument "Cdp_lwt.Chrome.NAME: [expected_reason]" before it looks for the executable *)
let check_launch_refused ~profile_launch:{ profile_launch_name; start_profile_launch } ~user_data_dir ~extra_args
  ~expected_reason =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    match%lwt
      Browser_helpers.get_failure (start_profile_launch ~executable:missing_executable ~user_data_dir ~extra_args)
    with
    | Invalid_argument text ->
      Alcotest.(check string)
        (profile_launch_name ^ ": text")
        (Printf.sprintf "Cdp_lwt.Chrome.%s: %s" profile_launch_name expected_reason)
        text;
      Lwt.return_unit
    | other_failure -> fail_unexpected ~launch_name:profile_launch_name other_failure
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

(* the launch passes every check and fails only on the missing executable *)
let check_launch_not_refused ~profile_launch:{ profile_launch_name; start_profile_launch } ~user_data_dir ~extra_args =
  match%lwt
    Browser_helpers.get_failure (start_profile_launch ~executable:missing_executable ~user_data_dir ~extra_args)
  with
  | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Executable_not_found executable)
    when String.equal executable missing_executable ->
    Lwt.return_unit
  | other_failure -> fail_unexpected ~launch_name:profile_launch_name other_failure

let user_data_dir_flags =
  [
    "--user-data-dir=x";
    "-user-data-dir=x";
    " --user-data-dir=x";
    "\t\011-user-data-dir=/tmp/x";
    "-user-data-dir";
    "--user-data-dir ";
  ]

(* with and without user_data_dir; the folder given is never made *)
let test_user_data_dir_flag_refused () =
  with_temp_folder ~name:"cdp-test-flag-refused" (fun folder ->
    Lwt_list.iter_s
      (fun profile_launch ->
        let%lwt () =
          Lwt_list.iter_s
            (fun user_data_dir ->
              Lwt_list.iter_s
                (fun flag ->
                  check_launch_refused ~profile_launch ~user_data_dir ~extra_args:[ "--mute-audio"; flag ]
                    ~expected_reason:
                      (Printf.sprintf "extra_args has %s; pass the profile folder as ~user_data_dir" flag))
                user_data_dir_flags)
            [ None; Some folder ]
        in
        Alcotest.(check bool) (profile_launch.profile_launch_name ^ ": folder made") false (Sys.file_exists folder);
        check_launch_not_refused ~profile_launch ~user_data_dir:None ~extra_args:[ "--user-data-directory=x" ])
      profile_launches)

(* a user_data_dir that ends in whitespace once normalized, and the path the refusal shows *)
type folder_ending_in_whitespace = {
  user_data_dir : string;
  normalized_folder : string;
}

(* the text shows the absolute, normalized path; a folder ending in U+00A0, which Chrome keeps, is not refused *)
let test_empty_or_whitespace_folder_refused () =
  let folders_ending_in_whitespace =
    [
      { user_data_dir = "/tmp/job /"; normalized_folder = "/tmp/job " };
      { user_data_dir = "/tmp/job /."; normalized_folder = "/tmp/job " };
      { user_data_dir = " "; normalized_folder = Filename.concat (Sys.getcwd ()) " " };
      { user_data_dir = "/tmp/job\t"; normalized_folder = "/tmp/job\t" };
      { user_data_dir = "/tmp/job\n/a/.."; normalized_folder = "/tmp/job\n" };
    ]
  in
  Lwt_list.iter_s
    (fun profile_launch ->
      let%lwt () =
        check_launch_refused ~profile_launch ~user_data_dir:(Some "") ~extra_args:[]
          ~expected_reason:"user_data_dir is empty; leave it out for a temporary profile"
      in
      let%lwt () =
        Lwt_list.iter_s
          (fun { user_data_dir; normalized_folder } ->
            check_launch_refused ~profile_launch ~user_data_dir:(Some user_data_dir) ~extra_args:[]
              ~expected_reason:
                (Printf.sprintf "user_data_dir %S ends in whitespace, which Chrome drops" normalized_folder))
          folders_ending_in_whitespace
      in
      check_launch_not_refused ~profile_launch ~user_data_dir:(Some "/tmp/job\xc2\xa0") ~extra_args:[])
    profile_launches

let test_failed_spawn_keeps_given_folder () =
  Lwt_list.iter_s
    (fun profile_launch ->
      let { profile_launch_name; start_profile_launch } = profile_launch in
      with_temp_folder ~name:"cdp-test-spawn-fails" (fun folder ->
        Unix.mkdir folder owner_only_permissions;
        let kept_file = Filename.concat folder "kept.txt" in
        Out_channel.with_open_bin kept_file (fun channel -> output_string channel "the program's own file");
        let%lwt () =
          match%lwt
            Browser_helpers.get_failure
              (start_profile_launch ~executable:Cdp_lwt.Chrome.default_executable ~user_data_dir:(Some folder)
                 ~extra_args:[ oversized_argument ])
          with
          | Unix.Unix_error (Unix.E2BIG, _call, _argument) -> Lwt.return_unit
          | other_failure -> fail_unexpected ~launch_name:profile_launch_name other_failure
        in
        Alcotest.(check bool) (profile_launch_name ^ ": the folder is kept") true (Sys.file_exists folder);
        Alcotest.(check bool) (profile_launch_name ^ ": the file is kept") true (Sys.file_exists kept_file);
        Alcotest.(check string)
          (profile_launch_name ^ ": the file keeps its content")
          "the program's own file" (read_file kept_file);
        check_launch_not_refused ~profile_launch ~user_data_dir:(Some folder) ~extra_args:[]))
    profile_launches

(* e.g. "Invalid_argument Cdp_lwt.Chrome.launch: user_data_dir /tmp/notes.txt exists and is not a folder" *)
let describe_folder_failure failure =
  match failure with
  | Invalid_argument text -> "Invalid_argument " ^ text
  | Unix.Unix_error (Unix.ENOTDIR, _call, _argument) -> "Unix_error ENOTDIR"
  | Unix.Unix_error (Unix.EACCES, _call, _argument) -> "Unix_error EACCES"
  | other_failure -> Printexc.to_string other_failure

(* the fake Chrome writes its pid file when a launch starts it; a link that leads nowhere is not a folder either *)
let test_file_as_user_data_dir_refused () =
  with_temp_folder ~name:"cdp-test-file-profile" (fun base ->
    Unix.mkdir base owner_only_permissions;
    let pid_file = Filename.concat base "chrome.pid" in
    let file = Filename.concat base "notes.txt" in
    let inside_file = Filename.concat file "profile" in
    let link = Filename.concat base "link-to-nowhere" in
    Out_channel.with_open_bin file (fun channel -> output_string channel "the program's own file");
    Unix.symlink (Filename.concat base "nowhere") link;
    with_script ~name:"cdp-test-file-profile-chrome"
      ~body:("echo $$ > " ^ Filename.quote pid_file ^ "\nexit 0")
      (fun script ->
        let%lwt failures =
          Lwt_list.map_s
            (fun { profile_launch_name; start_profile_launch } ->
              Lwt_list.map_s
                (fun user_data_dir ->
                  let%lwt failure =
                    Browser_helpers.get_failure
                      (start_profile_launch ~executable:script ~user_data_dir:(Some user_data_dir) ~extra_args:[])
                  in
                  Printf.sprintf "%s, %s: %s" profile_launch_name user_data_dir (describe_folder_failure failure)
                  |> Lwt.return)
                [ file; inside_file; link ])
            profile_launches
        in
        let describe_not_a_folder ~launch_name path =
          Printf.sprintf "%s, %s: Invalid_argument Cdp_lwt.Chrome.%s: user_data_dir %s exists and is not a folder"
            launch_name path launch_name path
        in
        Alcotest.(check (list string))
          "failures"
          (List.concat_map
             (fun launch_name ->
               [
                 describe_not_a_folder ~launch_name file;
                 Printf.sprintf "%s, %s: Unix_error ENOTDIR" launch_name inside_file;
                 describe_not_a_folder ~launch_name link;
               ])
             [ "launch"; "launch_with_port" ])
          (List.concat failures);
        Alcotest.(check bool) "no Chrome started" false (Sys.file_exists pid_file);
        Alcotest.(check string) "the file keeps its content" "the program's own file" (read_file file);
        Lwt.return_unit))

(* a link to locked/target with locked at mode 0o000: mkdir sees the link, and stat may not follow it *)
let test_user_data_dir_behind_locked_folder_refused () =
  with_temp_folder ~name:"cdp-test-locked-profile" (fun base ->
    Unix.mkdir base owner_only_permissions;
    let pid_file = Filename.concat base "chrome.pid" in
    let locked = Filename.concat base "locked" in
    let target = Filename.concat locked "target" in
    let link = Filename.concat base "link" in
    Unix.mkdir locked owner_only_permissions;
    Unix.mkdir target owner_only_permissions;
    Unix.symlink target link;
    Unix.chmod locked 0o000;
    Lwt.finalize
      (fun () ->
        with_script ~name:"cdp-test-locked-profile-chrome"
          ~body:("echo $$ > " ^ Filename.quote pid_file ^ "\nexit 0")
          (fun script ->
            let%lwt failures =
              Lwt_list.map_s
                (fun { profile_launch_name; start_profile_launch } ->
                  let%lwt failure =
                    Browser_helpers.get_failure
                      (start_profile_launch ~executable:script ~user_data_dir:(Some link) ~extra_args:[])
                  in
                  Printf.sprintf "%s: %s" profile_launch_name (describe_folder_failure failure) |> Lwt.return)
                profile_launches
            in
            Alcotest.(check (list string))
              "failures"
              [ "launch: Unix_error EACCES"; "launch_with_port: Unix_error EACCES" ]
              failures;
            Alcotest.(check bool) "no Chrome started" false (Sys.file_exists pid_file);
            Lwt.return_unit))
      (fun () ->
        Unix.chmod locked owner_only_permissions;
        Lwt.return_unit))

(* the two kinds of launch on a given folder with an on_stderr_line *)
type callback_launch = {
  callback_launch_name : string;
  (* a launch that unexpectedly started a Chrome kills it at once *)
  start_callback_launch :
    executable:string -> timeout:float -> user_data_dir:string -> on_stderr_line:(string -> unit) -> unit Lwt.t;
}

let callback_launches =
  [
    {
      callback_launch_name = "launch";
      start_callback_launch =
        (fun ~executable ~timeout ~user_data_dir ~on_stderr_line ->
          let%lwt chrome = Cdp_lwt.Chrome.launch ~executable ~timeout ~user_data_dir ~on_stderr_line () in
          chrome.kill ());
    };
    {
      callback_launch_name = "launch_with_port";
      start_callback_launch =
        (fun ~executable ~timeout ~user_data_dir ~on_stderr_line ->
          let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable ~timeout ~user_data_dir ~on_stderr_line () in
          chrome.kill ());
    };
  ]

(* the number of Chrome's last stderr lines that a launch error keeps *)
let stderr_tail_size = 10

(* 999 numbered lines and a last one, about 9 KB *)
let slow_tail_line_count = 999

let slow_tail_first_line = "line 1"
let slow_tail_last_line = "fatal: the last line"

(* a child that waits until the script is gone, then 0.3 s, then writes "line 1" to "line 999" and the last line *)
let slow_tail_writer =
  let writer_script =
    String.concat "; "
      [
        "while kill -0 $1 2>/dev/null; do sleep 0.05; done";
        "sleep 0.3";
        Printf.sprintf {|i=1; while [ $i -le %d ]; do echo "line $i" >&2; i=$((i + 1)); done|} slow_tail_line_count;
        {|echo "$2" >&2|};
      ]
  in
  Printf.sprintf "sh -c %s writer $$ %s 3<&- 4>&- &" (Filename.quote writer_script) (Filename.quote slow_tail_last_line)

(* e.g. "Exited_early, WEXITED 7, line 991 | line 992 | ... | fatal: the last line" *)
let describe_launch_error failure =
  match failure with
  | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr; exit_status = Some status }) ->
    Printf.sprintf "Exited_early, %s, %s" (describe_exit_status status) (String.concat " | " stderr)
  | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Start_timeout { timeout = _waited; stderr }) ->
    Printf.sprintf "Start_timeout, %s" (String.concat " | " stderr)
  | other_failure -> Printexc.to_string other_failure

(* a slow on_stderr_line still leaves the last 10 lines in Exited_early and Start_timeout *)
let test_slow_on_stderr_line_keeps_tail () =
  let take_line_slowly line =
    match String.equal line slow_tail_first_line with
    | false -> ()
    | true -> Unix.sleepf 2.0
  in
  let tail_numbered_line_count = stderr_tail_size - 1 in
  let tail =
    List.init tail_numbered_line_count (fun index ->
      Printf.sprintf "line %d" (slow_tail_line_count - tail_numbered_line_count + 1 + index))
    @ [ slow_tail_last_line ]
    |> String.concat " | "
  in
  with_temp_folder ~name:"cdp-test-slow-tail" (fun folder ->
    let describe_failures ~script ~timeout ~ending =
      Lwt_list.map_s
        (fun { callback_launch_name; start_callback_launch } ->
          let%lwt failure =
            Browser_helpers.get_failure
              (start_callback_launch ~executable:script ~timeout ~user_data_dir:folder ~on_stderr_line:take_line_slowly)
          in
          Printf.sprintf "%s, %s: %s" callback_launch_name ending (describe_launch_error failure) |> Lwt.return)
        callback_launches
    in
    let%lwt early_exits =
      with_script ~name:"cdp-test-slow-tail-exit"
        ~body:(String.concat "\n" [ slow_tail_writer; "exit 7" ])
        (fun script -> describe_failures ~script ~timeout:default_timeout ~ending:"early exit")
    in
    let%lwt timeouts =
      with_script ~name:"cdp-test-slow-tail-sleep"
        ~body:(String.concat "\n" [ slow_tail_writer; exec_sleep_command ])
        (fun script -> describe_failures ~script ~timeout:0.5 ~ending:"timeout")
    in
    Alcotest.(check (list string))
      "launch errors"
      [
        "launch, early exit: Exited_early, WEXITED 7, " ^ tail;
        "launch_with_port, early exit: Exited_early, WEXITED 7, " ^ tail;
        "launch, timeout: Start_timeout, " ^ tail;
        "launch_with_port, timeout: Start_timeout, " ^ tail;
      ]
      (early_exits @ timeouts);
    Lwt.return_unit)

(* signal 0 fails once the process was reaped *)
let is_process_gone pid =
  match Unix.kill pid 0 with
  | () -> false
  | exception Unix.Unix_error (Unix.ESRCH, _call, _argument) -> true
  | exception Unix.Unix_error (_other_error, _call, _argument) -> false

(* a fake Chrome for launch_with_port: it writes its pid to [pid_file], announces an address, and exits once [go_file]
   exists *)
let make_self_exiting_body ~pid_file ~go_file =
  String.concat "\n"
    [
      "echo $$ > " ^ Filename.quote pid_file;
      fake_announcement_command;
      Filename.quote go_file |> wait_for_file_command;
      "exit 0";
    ]

(* lets that fake Chrome exit, waits until its pid is gone, then 0.2 s more for the launch to see the exit *)
let end_self_exiting_chrome ~go_file ~pid =
  create_go_file go_file;
  let%lwt () =
    wait_until ~seconds:wait_limit_seconds ~hang_message:"the fake Chrome did not exit" (fun () -> is_process_gone pid)
  in
  Lwt_unix.sleep 0.2

(* the reason of the refusal of [folder] while a Chrome of this program runs on it *)
let describe_in_use_refusal folder =
  Printf.sprintf "user_data_dir %s is in use by a Chrome this program launched, which still runs" folder

(* a real Chrome until kill, then a fake Chrome that exits by itself, with no kill before the next launch *)
let test_folder_in_use_refused () =
  let%lwt () =
    with_temp_working_folder ~name:"cdp-test-in-use-working" (fun () ->
      let folder = Filename.concat (Sys.getcwd ()) "p1" in
      let%lwt chrome = Cdp_lwt.Chrome.launch ~user_data_dir:"p1" () in
      let%lwt () =
        Lwt.finalize
          (fun () ->
            Lwt_list.iter_s
              (fun profile_launch ->
                check_launch_refused ~profile_launch ~user_data_dir:(Some "./p1/") ~extra_args:[]
                  ~expected_reason:(describe_in_use_refusal folder))
              profile_launches)
          chrome.kill
      in
      check_launch_answers_call ~user_data_dir:"p1")
  in
  let pid_file = Filename.concat (Filename.get_temp_dir_name ()) "cdp-test-exits-by-itself.pid" in
  with_temp_folder ~name:"cdp-test-in-use-exit" (fun folder ->
    with_go_file ~name:"cdp-test-exits-by-itself.go" (fun go_file ->
      with_script ~name:"cdp-test-exits-by-itself" ~body:(make_self_exiting_body ~pid_file ~go_file) (fun script ->
        let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable:script ~user_data_dir:folder () in
        Lwt.finalize
          (fun () ->
            let pid = read_and_remove_pid ~launch_name:"launch_with_port" pid_file in
            let%lwt () =
              Lwt_list.iter_s
                (fun profile_launch ->
                  check_launch_refused ~profile_launch ~user_data_dir:(Some folder) ~extra_args:[]
                    ~expected_reason:(describe_in_use_refusal folder))
                profile_launches
            in
            let%lwt () = end_self_exiting_chrome ~go_file ~pid in
            Cdp_lwt.Chrome.with_launch_with_port ~user_data_dir:folder (fun (_chrome : Cdp_lwt.Chrome.Port_launch.t) ->
              Lwt.return_unit))
          chrome.kill)))

(* a fake Chrome on a given folder, then one on a temporary profile, launched while the temp dir name ends in "/.", as
   TMPDIR can, that exits by itself before its kill *)
let test_folder_inside_in_use_refused () =
  let%lwt () =
    with_temp_folder ~name:"cdp-test-inside-given" (fun folder ->
      with_script ~name:"cdp-test-runs-on-folder"
        ~body:(String.concat "\n" [ fake_announcement_command; exec_sleep_command ])
        (fun script ->
          let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ~executable:script ~user_data_dir:folder () in
          Lwt.finalize
            (fun () ->
              let inside_folder = Filename.concat folder "sub" in
              Lwt_list.iter_s
                (fun profile_launch ->
                  let%lwt () =
                    check_launch_refused ~profile_launch ~user_data_dir:(Some inside_folder) ~extra_args:[]
                      ~expected_reason:(describe_in_use_refusal inside_folder)
                  in
                  check_launch_not_refused ~profile_launch ~user_data_dir:(Some (folder ^ "-other")) ~extra_args:[])
                profile_launches)
            chrome.kill))
  in
  let temp_dir = Filename.get_temp_dir_name () in
  let pid_file = Filename.concat temp_dir "cdp-test-temporary-exits.pid" in
  with_go_file ~name:"cdp-test-temporary-exits.go" (fun go_file ->
    with_script ~name:"cdp-test-temporary-exits" ~body:(make_self_exiting_body ~pid_file ~go_file) (fun script ->
      let names_before = list_profile_names () in
      Filename.set_temp_dir_name (Filename.concat temp_dir ".");
      let%lwt chrome =
        Lwt.finalize
          (fun () -> Cdp_lwt.Chrome.launch_with_port ~executable:script ())
          (fun () ->
            Filename.set_temp_dir_name temp_dir;
            Lwt.return_unit)
      in
      Lwt.finalize
        (fun () ->
          let pid = read_and_remove_pid ~launch_name:"launch_with_port" pid_file in
          let profile_dir =
            match list_profile_names () |> List.filter (fun name -> not (List.mem name names_before)) with
            | [ name ] -> Filename.concat temp_dir name
            | new_names ->
              Alcotest.failf "the launch made these temporary profiles: [%s]" (String.concat "; " new_names)
          in
          let folders = [ profile_dir; Filename.concat profile_dir "sub" ] in
          let check_folders_refused () =
            Lwt_list.iter_s
              (fun profile_launch ->
                Lwt_list.iter_s
                  (fun folder ->
                    check_launch_refused ~profile_launch ~user_data_dir:(Some folder) ~extra_args:[]
                      ~expected_reason:
                        (Printf.sprintf
                           "user_data_dir %s is in the temporary profile of a Chrome this program launched, and kill \
                            removes that profile"
                           folder))
                  folders)
              profile_launches
          in
          let%lwt () = check_folders_refused () in
          let%lwt () = end_self_exiting_chrome ~go_file ~pid in
          let%lwt () = check_folders_refused () in
          let%lwt () = chrome.kill () in
          Lwt_list.iter_s
            (fun profile_launch ->
              Lwt_list.iter_s
                (fun folder -> check_launch_not_refused ~profile_launch ~user_data_dir:(Some folder) ~extra_args:[])
                folders)
            profile_launches)
        chrome.kill))

(* e.g. "123 /opt/google/chrome/chrome --type=zygote --user-data-dir=/tmp/profile" *)
let describe_process { Browser_helpers.Process.pid; command_line } = Printf.sprintf "%d %s" pid command_line

(* polls until one process on [folder] has no --type=, the browser; "chrome --product-version" is a second for 25 ms *)
let wait_for_browser_process_using ~folder ~seconds =
  let deadline = Unix.gettimeofday () +. seconds in
  let rec poll () =
    let processes_without_type =
      Browser_helpers.find_processes_using ~folder
      |> List.filter (fun { Browser_helpers.Process.pid = _; command_line } ->
        not (Browser_helpers.contains ~needle:"--type=" command_line))
    in
    match processes_without_type with
    | [ browser_process ] -> Lwt.return browser_process
    | _not_one when Unix.gettimeofday () >= deadline ->
      Alcotest.failf "after %.0f s, not one but these processes on %s have no --type=: [%s]" seconds folder
        (processes_without_type |> List.map describe_process |> String.concat "; ")
    | _not_one_yet ->
      let%lwt () = Lwt_unix.sleep 0.01 in
      poll ()
  in
  poll ()

(* how Chrome 148 exits when another Chrome holds its profile *)
let profile_in_use_exit_status = Unix.WEXITED 21

(* chrome-headless-shell has no profile lock, so there the second launch starts *)
let test_other_program_chrome_keeps_running () =
  let is_default_executable_headless_shell =
    Filename.basename Cdp_lwt.Chrome.default_executable |> String.starts_with ~prefix:"chrome-headless-shell"
  in
  with_temp_folder ~name:"cdp-test-other-program" (fun folder ->
    with_ready_helper ~arguments:[ "--user-data-dir"; folder ]
      ~find_helper_chrome:(fun () -> Browser_helpers.find_command_lines_using ~folder)
      (fun helper_process ->
        let%lwt browser_process = wait_for_browser_process_using ~folder ~seconds:wait_limit_seconds in
        let%lwt () =
          Lwt_list.iter_s
            (fun { folder_run_name; run_on_folder } ->
              let%lwt () =
                match is_default_executable_headless_shell with
                | true -> run_on_folder ~folder ~while_running:(fun () -> Lwt.return_unit)
                | false ->
                match%lwt
                  Browser_helpers.get_failure (run_on_folder ~folder ~while_running:(fun () -> Lwt.return_unit))
                with
                | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = _; exit_status }) ->
                  Alcotest.(check (option exit_status_testable))
                    (folder_run_name ^ ": exit status") (Some profile_in_use_exit_status) exit_status;
                  Lwt.return_unit
                | other_failure -> fail_unexpected ~launch_name:folder_run_name other_failure
              in
              Alcotest.(check (option string))
                (folder_run_name ^ ": the browser process of the other program's Chrome, if it no longer runs")
                None
                (match List.mem browser_process (Browser_helpers.find_processes_using ~folder) with
                | true -> None
                | false -> Some (describe_process browser_process));
              Lwt.return_unit)
            [ launch_then_kill; launch_with_port_then_kill ]
        in
        Unix.kill (-helper_process#pid) Sys.sigterm;
        let%lwt () = check_helper_signalled ~signal:Sys.sigterm ~signal_name:"SIGTERM" helper_process in
        wait_until_no_chrome_on ~case_name:"the other program's Chrome" ~folder ~seconds:wait_limit_seconds))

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
             Browser_helpers.define_test
               "an executable that exits with code 1, or kills itself, before it is ready gives its exit status"
               test_early_exit_gives_exit_status;
             Browser_helpers.define_test
               "an executable that closed its pipe or its stderr and still runs gives no exit status, and is stopped"
               test_closed_end_gives_no_exit_status;
             Browser_helpers.define_test
               "an executable that closes its pipe or its stderr and exits with code 3 after 0.3 s gives that exit \
                status"
               test_closed_end_then_exit_gives_exit_status;
             Browser_helpers.define_test
               "a launch cancelled while it waits 1 s for the exit still stops the executable and removes the profile"
               test_cancelled_exit_wait_stops_script;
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
             Browser_helpers.define_test
               "on_stderr_line gets every line in order, empty ones too, kept to their first 4,096 bytes"
               test_on_stderr_line_gets_every_line;
             Browser_helpers.define_test
               "an on_stderr_line that raises goes to the async exception hook and the reading goes on"
               test_raising_on_stderr_line;
             Browser_helpers.define_test
               "kill waits up to 1 s for the end of Chrome's stderr, and on_stderr_line gets no line after kill \
                returned"
               test_kill_waits_for_end_of_stderr;
             Browser_helpers.define_test "a slow on_stderr_line under a flood of lines lets other Lwt work run"
               test_slow_on_stderr_line_under_flood;
             Browser_helpers.define_test "a cancelled kill ends the calls of on_stderr_line at once"
               test_cancelled_kill_ends_lines;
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
             Browser_helpers.define_test
               "a given profile folder that does not exist yet is made by the launch, with its parent, and no \
                temporary profile is made"
               test_given_folder_made_by_launch;
             Browser_helpers.define_test "a relative user_data_dir reaches Chrome absolute and normalized"
               test_relative_user_data_dir;
             Browser_helpers.define_test "kill and with_launch keep a given folder, and a new launch on it starts"
               test_given_folder_kept;
             Browser_helpers.define_test
               "the exit hook stops Chrome and keeps a given folder, and removes a temporary one"
               test_exit_hook_keeps_given_folder;
             Browser_helpers.define_test "a given folder gets the crash dumps unless the program set its own location"
               test_given_folder_gets_crash_dumps;
             Browser_helpers.define_test
               "a user-data-dir flag in extra_args, also with one dash or after whitespace, fails both launches before \
                anything starts"
               test_user_data_dir_flag_refused;
             Browser_helpers.define_test
               "an empty user_data_dir, or one that ends in whitespace, fails both launches before anything starts"
               test_empty_or_whitespace_folder_refused;
             Browser_helpers.define_test "a launch whose spawn fails keeps a given folder and what is in it"
               test_failed_spawn_keeps_given_folder;
             Browser_helpers.define_test
               "a second launch on a folder whose Chrome this program launched and still runs is refused, and allowed \
                once that Chrome's exit is seen"
               test_folder_in_use_refused;
             Browser_helpers.define_test
               "a launch inside a given folder in use, or on or inside the temporary profile of a launch not yet \
                killed, is refused"
               test_folder_inside_in_use_refused;
             Browser_helpers.define_test_with_time_limit ~seconds:90.0
               "a launch on a folder that another program's Chrome uses leaves that Chrome running"
               test_other_program_chrome_keeps_running;
             Browser_helpers.define_test
               "a user_data_dir that is a file, or inside a file, fails both launches before anything starts"
               test_file_as_user_data_dir_refused;
             Browser_helpers.define_test
               "a user_data_dir behind a folder the program may not enter fails both launches with EACCES before \
                anything starts"
               test_user_data_dir_behind_locked_folder_refused;
             Browser_helpers.define_test "a slow on_stderr_line keeps the last lines of the launch error"
               test_slow_on_stderr_line_keeps_tail;
             Browser_helpers.define_test "a program that closed its stdin can launch" test_launch_after_stdin_closed;
           ] );
       ])
