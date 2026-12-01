(* Launching Chrome: each failure is typed and leaves no profile directory behind. *)

let count_profile_dirs = Browser_helpers.count_profile_dirs

let check_no_profile_left ~dirs_before = Alcotest.(check int) "profile dirs" dirs_before (count_profile_dirs ())

let test_silent_exit () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:"false" ()) with
    | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [] }) -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

let test_missing_executable () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:"not-a-chrome-anywhere" ()) with
    | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Executable_not_found "not-a-chrome-anywhere") -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure)
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

(* a binary that stays alive but never announces: the timeout kills it and cleans up *)
let test_never_announces () =
  let dirs_before = count_profile_dirs () in
  let quiet_binary = Filename.concat (Filename.get_temp_dir_name ()) "cdp-test-quiet-binary" in
  let script = open_out quiet_binary in
  output_string script "#!/bin/sh\nexec sleep 30\n";
  close_out script;
  Unix.chmod quiet_binary 0o755;
  let%lwt () =
    Lwt.finalize
      (fun () ->
        match%lwt Browser_helpers.get_failure (Cdp_lwt.Chrome.launch ~executable:quiet_binary ~timeout:1.0 ()) with
        | Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Announce_timeout { timeout = waited; stderr = [] }) ->
          Alcotest.(check (float 0.)) "timeout" 1.0 waited;
          Lwt.return_unit
        | other_failure -> Alcotest.fail ("unexpected failure: " ^ Printexc.to_string other_failure))
      (fun () ->
        Sys.remove quiet_binary;
        Lwt.return_unit)
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

let test_with_launch_cleans_up_after_raise () =
  let dirs_before = count_profile_dirs () in
  let%lwt () =
    try%lwt
      Cdp_lwt.Chrome.with_launch (fun chrome ->
        Alcotest.(check bool) "has an address" true (String.length chrome.Cdp_lwt.Chrome.ws_url > 0);
        Lwt.fail Exit)
    with Exit -> Lwt.return_unit
  in
  check_no_profile_left ~dirs_before;
  Lwt.return_unit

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
  Cdp_lwt.Chrome.with_launch ~port:chosen_port (fun chrome ->
    let expected_prefix = Printf.sprintf "ws://127.0.0.1:%d/" chosen_port in
    Alcotest.(check bool) "port in address" true (String.starts_with ~prefix:expected_prefix chrome.ws_url);
    Lwt.return_unit)

(* command lines of running processes that mention this test's private temp dir, where every profile lives *)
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
            Browser_helpers.with_page ~extra_args:[] (fun connection { session; target_id = _ } ->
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

let check_chrome_exits ~since ~after =
  let%lwt { chrome_command_lines_left; seconds_waited } = wait_for_chrome_exit ~since ~seconds:10.0 in
  (match chrome_command_lines_left with
  | [] -> Printf.fprintf exit_time_report "Chrome gone %.2fs after %s\n%!" seconds_waited after
  | _still_running -> Printf.fprintf exit_time_report "Chrome still running %.2fs after %s\n%!" seconds_waited after);
  Alcotest.(check (list string)) "Chrome processes left" [] chrome_command_lines_left;
  Lwt.return_unit

type signal_case = {
  signal : int;
  signal_name : string;
}

(* a program with no signal handling of its own launches a Chrome; Ctrl-C or SIGTERM to its whole job, as a terminal or
   systemd sends them, ends the program and its Chrome. The profile can stay, since the program dies without cleanup *)
let test_signal_stops_chrome () =
  let helper = Filename.concat (Filename.dirname Sys.executable_name) "launch_and_wait.exe" in
  let environment = Array.append [| "TMPDIR=" ^ Filename.get_temp_dir_name () |] (Unix.environment ()) in
  let remove_profiles () =
    Sys.readdir (Filename.get_temp_dir_name ())
    |> Array.iter (fun entry ->
      match String.starts_with ~prefix:"cdp-chrome-" entry with
      | false -> ()
      | true ->
        Sys.command ("rm -rf " ^ Filename.quote (Filename.concat (Filename.get_temp_dir_name ()) entry)) |> ignore)
  in
  Lwt_list.iter_s
    (fun { signal; signal_name } ->
      let helper_process = Lwt_process.open_process_in ~env:environment ("", [| helper |]) in
      let%lwt () =
        Lwt.finalize
          (fun () ->
            let%lwt ready =
              Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper never launched its Chrome"
                (Lwt_io.read_line helper_process#stdout)
            in
            Alcotest.(check string) "helper ready" "ready" ready;
            Alcotest.(check bool) "Chrome running" true (Browser_helpers.find_chrome_command_lines () <> []);
            let signalled_at = Unix.gettimeofday () in
            Unix.kill (-helper_process#pid) signal;
            let%lwt status =
              Browser_helpers.fail_after ~seconds:30.0 ~hang_message:"the helper did not exit" helper_process#status
            in
            (match status with
            | Unix.WSIGNALED received when received = signal -> ()
            | Unix.WSIGNALED _ | Unix.WEXITED _ | Unix.WSTOPPED _ ->
              Alcotest.fail "the helper did not end from the signal");
            check_chrome_exits ~since:signalled_at ~after:signal_name)
          (fun () ->
            (try Unix.kill (-helper_process#pid) Sys.sigkill with Unix.Unix_error _ -> ());
            remove_profiles ();
            Lwt.return_unit)
      in
      Lwt.return_unit)
    [ { signal = Sys.sigint; signal_name = "SIGINT" }; { signal = Sys.sigterm; signal_name = "SIGTERM" } ]

let () =
  Browser_helpers.use_private_temp_dir ();
  Lwt_main.run
    (Alcotest_lwt.run "browser launch"
       [
         ( "launch",
           [
             Browser_helpers.define_test "a silently exiting binary fails typed and leaves no profile" test_silent_exit;
             Browser_helpers.define_test "a missing executable fails typed before spawning" test_missing_executable;
             Browser_helpers.define_test "a binary that never announces times out typed and cleans up"
               test_never_announces;
             Browser_helpers.define_test "with_launch kills chrome and removes the profile when the callback raises"
               test_with_launch_cleans_up_after_raise;
             Browser_helpers.define_test "a fixed devtools port is honored in the announced address" test_fixed_port;
             Browser_helpers.define_test_with_time_limit ~seconds:150.0
               "Ctrl-C or SIGTERM ends a program and its Chrome" test_signal_stops_chrome;
             Browser_helpers.define_test_with_time_limit ~seconds:180.0
               "20 launch-and-kill cycles leave no Chrome process and no profile" test_kill_leaves_no_process_or_profile;
           ] );
       ])
