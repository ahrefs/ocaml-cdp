(* Shared setup for the browser tests: each test gets its own Chrome, and a test that hangs fails instead of blocking
   the run. *)

let call_timeout = 20.0
let test_time_limit = 60.0
let page_url = "data:text/html,<title>smoke</title><p>hello</p>"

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

let define_test name scenario =
  Alcotest_lwt.test_case name `Quick (fun _switch () ->
    fail_after ~seconds:test_time_limit
      ~hang_message:(Printf.sprintf "still running after %.0fs" test_time_limit)
      (scenario ()))
