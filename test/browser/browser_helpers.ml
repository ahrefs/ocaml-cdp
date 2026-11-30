(* Shared setup for the browser tests: each test gets its own Chrome, and a test that hangs fails instead of blocking
   the run. *)

let call_timeout = 20.0
let test_time_limit = 60.0
let page_url = "data:text/html,<title>smoke</title><p>hello</p>"

let call connection ?session command = Cdp_lwt.Connection.call connection ?session ~timeout:call_timeout command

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

let wait_for_failure ~seconds ~hang_message promise =
  Lwt.pick
    [
      (match%lwt Lwt.map ignore promise with
      | exception failure -> Lwt.return failure
      | () -> Lwt.fail (Failure "expected a failure, got a result"));
      (let%lwt () = Lwt_unix.sleep seconds in
       Lwt.fail (Failure hang_message));
    ]

let define_test name scenario =
  Alcotest_lwt.test_case name `Quick (fun _switch () ->
    Lwt.pick
      [
        scenario ();
        (let%lwt () = Lwt_unix.sleep test_time_limit in
         Lwt.fail (Failure (Printf.sprintf "still running after %.0fs" test_time_limit)));
      ])
