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

(* command lines of the running Chrome processes whose profile is in the temp dir, the crash reporter included; from ps
   so it works on macOS too *)
let find_chrome_command_lines () =
  let profile_prefix = Filename.concat (Filename.get_temp_dir_name ()) "cdp-chrome-" in
  let profile_flags = [ "--user-data-dir=" ^ profile_prefix; "--database=" ^ profile_prefix ] in
  (* ww: no width limit, macOS cuts piped lines at 80 columns otherwise *)
  let output = Unix.open_process_in "ps -axww -o args" in
  let rec collect found =
    match input_line output with
    | exception End_of_file -> found
    | line ->
    match List.exists (fun needle -> contains ~needle line) profile_flags with
    | false -> collect found
    | true -> collect (line :: found)
  in
  let found = collect [] in
  match Unix.close_process_in output with
  | Unix.WEXITED 0 -> found
  | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> failwith "ps failed, so the Chrome processes are unknown"

let call connection ?session command = Cdp_lwt.Connection.call connection ?session ~timeout:call_timeout command

let evaluate connection ~session ~await_promise expression =
  call connection ~session
    (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression ~await_promise ()))

let with_connection ~extra_args scenario =
  Cdp_lwt.Chrome.with_launch ~extra_args (fun chrome ->
    let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.Cdp_lwt.Chrome.ws_url () in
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

let with_page ~extra_args scenario =
  with_connection ~extra_args (fun connection ->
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
