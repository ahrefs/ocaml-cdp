(* A tab or the browser dies while calls and event waits are in flight: each must fail typed, never hang. *)

let call = Browser_helpers.call
let with_page = Browser_helpers.with_page
let evaluate = Browser_helpers.evaluate

(* only a crash or a close can end this call; kept on window so V8 never collects it *)
let never_settling_promise = "window.neverSettles = new Promise(() => {})"

(* Chrome announces a closed tab with Target.detachedFromTarget *)
let test_closed_tab_fails_event_wait () =
  with_page ~extra_args:[] (fun connection { target_id; session } ->
    let load_wait = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
    in
    match%lwt
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a closed tab left its event wait hanging" load_wait
    with
    | Cdp_lwt.Connection.Session_detached _gone -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("expected Session_detached, got " ^ Printexc.to_string other_failure))

(* crash 1: a tab crashes while a call waits *)
let test_tab_crash_fails_waiting_call () =
  with_page ~extra_args:[] (fun connection { session; target_id = _ } ->
    let waiting_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
    let (_crash_reply_never_comes : unit Lwt.t) =
      call connection ~session (Cdp.Page.Crash.command [@alert "-experimental"])
    in
    match%lwt
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a crashed tab left its waiting call hanging"
        waiting_evaluate
    with
    | Cdp_lwt.Connection.Target_crashed (Some crashed) when Cdp.Target.Session_id.equal crashed session ->
      Lwt.return_unit
    | other_failure -> Alcotest.fail ("expected Target_crashed, got " ^ Printexc.to_string other_failure))

let () =
  Lwt_main.run
    (Alcotest_lwt.run "browser crash"
       [
         ( "tab",
           [
             Browser_helpers.define_test "a closed tab fails its event wait typed" test_closed_tab_fails_event_wait;
             Browser_helpers.define_test "a tab crash fails the call waiting on that tab"
               test_tab_crash_fails_waiting_call;
           ] );
       ])
