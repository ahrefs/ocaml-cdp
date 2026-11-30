(* Launching Chrome: each failure is typed and leaves no profile directory behind. *)

(* this process's own temp dir, so a Chrome from another test file can't change the profile count *)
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

(* profile dirs named by this library: "cdp-chrome-" and 8 hex characters *)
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

let () =
  use_private_temp_dir ();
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
           ] );
       ])
