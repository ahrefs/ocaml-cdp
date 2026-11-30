(* A tab or the browser dies while calls and event waits are in flight: each must fail typed, never hang. *)

let call = Browser_helpers.call
let with_connection = Browser_helpers.with_connection
let open_page = Browser_helpers.open_page

(* Chrome announces a closed tab with Target.detachedFromTarget *)
let test_closed_tab_fails_event_wait () =
  with_connection ~extra_args:[] (fun connection ->
    let%lwt { target_id; session } = open_page connection in
    let load_wait = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
    in
    match%lwt
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a closed tab left its event wait hanging" load_wait
    with
    | Cdp_lwt.Connection.Session_detached _gone -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("expected Session_detached, got " ^ Printexc.to_string other_failure))

let () =
  Lwt_main.run
    (Alcotest_lwt.run "browser crash"
       [
         ( "tab",
           [ Browser_helpers.define_test "a closed tab fails its event wait typed" test_closed_tab_fails_event_wait ] );
       ])
