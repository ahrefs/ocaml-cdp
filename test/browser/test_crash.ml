(* A tab or the browser dies while calls and event waits are in flight: each must fail typed, never hang. *)

let call = Browser_helpers.call
let with_page = Browser_helpers.with_page
let evaluate = Browser_helpers.evaluate

let never_settling_promise = Browser_helpers.never_settling_promise

(* Chrome announces a closed tab with Target.detachedFromTarget *)
let test_closed_tab_fails_event_wait () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { target_id; session } ->
    let load_wait = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
    in
    match%lwt
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a closed tab left its event wait hanging" load_wait
    with
    | Cdp_lwt.Connection.Session_detached _gone -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("expected Session_detached, got " ^ Printexc.to_string other_failure))

(* fails the test unless [promise] has already failed with Session_detached for [session] *)
let expect_session_detached_at_once ~session ~context promise =
  match Lwt.state promise with
  | Lwt.Fail (Cdp_lwt.Connection.Session_detached detached) when Cdp.Target.Session_id.equal detached session -> ()
  | Lwt.Fail other_failure ->
    context ^ ": expected Session_detached at once, got " ^ Printexc.to_string other_failure |> Alcotest.fail
  | Lwt.Sleep -> context ^ ": expected Session_detached at once, got a promise still waiting" |> Alcotest.fail
  | Lwt.Return _result -> context ^ ": expected Session_detached at once, got a result" |> Alcotest.fail

(* once a closed tab's detach arrives, a call and an event wait on its session fail at once *)
let test_closed_tab_refuses_later_calls_and_waits () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { target_id; session } ->
    let%lwt () = Cdp.Page.Enable.make_params () |> Cdp.Page.Enable.command |> call connection ~session in
    let detach_wait = Cdp_lwt.Connection.next_event connection Cdp.Target.Detached_from_target.event in
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      Cdp.Target.Close_target.make_params ~target_id |> Cdp.Target.Close_target.command |> call connection
    in
    let%lwt detached =
      Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"no Target.detachedFromTarget within 10s" detach_wait
    in
    let%lwt () =
      match Cdp.Target.Session_id.equal detached.session_id session with
      | true -> Lwt.return_unit
      | false ->
        Printf.sprintf "expected the detach of the page's session %s, got the detach of %s"
          (Cdp.Target.Session_id.to_string session)
          (Cdp.Target.Session_id.to_string detached.session_id)
        |> Alcotest.fail
    in
    expect_session_detached_at_once ~session ~context:"Runtime.evaluate after the detach"
      (evaluate connection ~session ~await_promise:false "1 + 1");
    expect_session_detached_at_once ~session ~context:"the Page.loadEventFired wait after the detach"
      (Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event);
    Lwt.return_unit)
[@@alert "-experimental"]

(* a session the case names in its log, e.g. { name = "iframe"; session_id } *)
type named_session = {
  name : string;
  session_id : Cdp.Target.Session_id.t;
}

(* a parent page whose script adds an iframe from iframe.test, on the page server's own port *)
let cross_site_iframe_pages : Page_server.page list =
  [
    {
      path = "/parent";
      response =
        Html
          "<title>parent</title><p>parent</p><script>const iframe = document.createElement('iframe'); iframe.src = \
           'http://iframe.test:' + location.port + '/child'; document.body.appendChild(iframe);</script>";
    };
    { path = "/child"; response = Html "<title>child</title>" };
  ]

(* Chrome runs the iframe from iframe.test in its own process and attaches it as its own session *)
let test_closed_tab_detaches_iframe_session () =
  Page_server.with_server ~pages:cross_site_iframe_pages (fun base_url ->
    Browser_helpers.with_connection ~transport_kind:Pipe
      ~extra_args:[ "--site-per-process"; "--host-resolver-rules=MAP iframe.test 127.0.0.1" ] (fun connection ->
      let waiters_before_tab = Cdp_lwt.Connection.For_testing.count_all_event_waiters connection in
      let%lwt { target_id; session } = Browser_helpers.open_page connection in
      let iframe_attached, notify_iframe_attached = Lwt.wait () in
      let (_unsubscribe_attach_handler : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session Cdp.Target.Attached_to_target.event (fun attached ->
          match String.equal attached.target_info.type_ "iframe" && Lwt.is_sleeping iframe_attached with
          | false -> ()
          | true -> Lwt.wakeup_later notify_iframe_attached attached.session_id)
      in
      let%lwt () =
        call connection ~session
          (Cdp.Target.Set_auto_attach.command
             (Cdp.Target.Set_auto_attach.make_params ~auto_attach:true ~wait_for_debugger_on_start:false ~flatten:true
                ()))
      in
      let navigated_at = Unix.gettimeofday () in
      let%lwt (_navigated : Cdp.Page.Navigate.result) =
        call connection ~session
          (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url:(base_url ^ "/parent") ()))
      in
      let%lwt iframe_session =
        Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"no iframe session was attached" iframe_attached
      in
      let attach_seconds = Unix.gettimeofday () -. navigated_at in
      (* the iframe's detach must remove this handler, so it is never unsubscribed *)
      let (_unsubscribe_iframe_handler : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:iframe_session Cdp.Page.Load_event_fired.event ignore
      in
      let detached_sessions = ref [] in
      let detach_seen = Lwt_condition.create () in
      let unsubscribe_detach_recorder =
        Cdp_lwt.Connection.on_event connection Cdp.Target.Detached_from_target.event (fun detached ->
          detached_sessions := detached.session_id :: !detached_sessions;
          Lwt_condition.broadcast detach_seen ())
      in
      let named_sessions =
        [ { name = "iframe"; session_id = iframe_session }; { name = "page"; session_id = session } ]
      in
      let has_session_detached { name = _; session_id } =
        List.exists (Cdp.Target.Session_id.equal session_id) !detached_sessions
      in
      let rec wait_for_named_detaches () =
        match List.for_all has_session_detached named_sessions with
        | true -> Lwt.return_unit
        | false ->
          let%lwt () = Lwt_condition.wait detach_seen in
          wait_for_named_detaches ()
      in
      let%lwt (_closed : Cdp.Target.Close_target.result) =
        call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
      in
      let%lwt () = Lwt.pick [ wait_for_named_detaches (); Lwt_unix.sleep 10.0 ] in
      let get_session_name detached_session =
        match
          List.find_opt
            (fun { name = _; session_id } -> Cdp.Target.Session_id.equal session_id detached_session)
            named_sessions
        with
        | None -> Cdp.Target.Session_id.to_string detached_session
        | Some { name; session_id = _ } -> name
      in
      let detach_order = !detached_sessions |> List.rev |> List.map get_session_name |> String.concat ", " in
      Printf.printf "iframe attached %.2fs after the navigation started; detach order: %s\n%!" attach_seconds
        detach_order;
      let missing_detaches =
        named_sessions
        |> List.filter_map (fun ({ name; session_id = _ } as named) ->
          match has_session_detached named with
          | true -> None
          | false -> Some name)
      in
      let%lwt () =
        match missing_detaches with
        | [] -> Lwt.return_unit
        | missing ->
          Alcotest.fail
            (Printf.sprintf "no Target.detachedFromTarget within 10s for: %s (seen: %s)" (String.concat ", " missing)
               detach_order)
      in
      unsubscribe_detach_recorder ();
      Alcotest.(check int)
        "the waiter count is back to its value before the tab opened" waiters_before_tab
        (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection);
      Lwt.return_unit))
[@@alert "-experimental"]

let expect_target_crashed ~session ~context failure =
  match failure with
  | Cdp_lwt.Connection.Target_crashed (Some crashed) when Cdp.Target.Session_id.equal crashed session -> ()
  | other_failure -> Alcotest.fail (context ^ ": expected Target_crashed, got " ^ Printexc.to_string other_failure)

let tab_lifecycle_events =
  [
    Cdp.Inspector.Target_crashed.name;
    Cdp.Inspector.Detached.name;
    Cdp.Inspector.Target_reloaded_after_crash.name;
    Cdp.Target.Target_crashed.name;
    Cdp.Target.Detached_from_target.name;
    Cdp.Target.Target_destroyed.name;
  ]
[@@alert "-experimental"]

(* records which tab lifecycle events arrive, e.g. ["Inspector.detached {\"reason\":...}"], newest first *)
let record_tab_lifecycle_events connection =
  let seen_events = ref [] in
  List.iter
    (fun name ->
      let raw_event : Cdp_json.t Cdp.Event.t = { Cdp.Event.name; parse = Fun.id } in
      let (_unsubscribe : unit -> unit) =
        Cdp_lwt.Connection.on_event connection raw_event (fun params ->
          seen_events := (name ^ " " ^ Cdp.Json.show params) :: !seen_events)
      in
      ())
    tab_lifecycle_events;
  seen_events

(* crashes the tab through chrome://crash while an evaluate waits on it, and returns how that evaluate failed *)
let crash_tab_during_evaluate connection ~session =
  let%lwt version = call connection Cdp.Browser.Get_version.command in
  let seen_events = record_tab_lifecycle_events connection in
  (* Chrome refuses a crash while the new tab's first navigation is still pending *)
  let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
    Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url
  in
  let waiting_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
  (* chrome://crash kills the tab's renderer *)
  let crash_navigation =
    call connection ~session (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url:"chrome://crash" ()))
  in
  try%lwt
    Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a crashed tab left its waiting call hanging"
      waiting_evaluate
  with Failure reason ->
    let events = !seen_events |> List.rev |> String.concat "; " in
    let navigation_outcome =
      match Lwt.state crash_navigation with
      | Lwt.Sleep -> "still waiting"
      | Lwt.Return _navigated -> "answered"
      | Lwt.Fail failure -> Printexc.to_string failure
    in
    Alcotest.fail
      (Printf.sprintf "%s (%s). Navigation to chrome://crash: %s. Tab events seen: [%s]" reason version.product
         navigation_outcome events)

(* crash 1: a tab crashes while a call waits *)
let test_tab_crash_fails_waiting_call () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt evaluate_failure = crash_tab_during_evaluate connection ~session in
    expect_target_crashed ~session ~context:"the waiting evaluate" evaluate_failure;
    Lwt.return_unit)

(* crash 2: after a crash the library refuses later calls on that tab, even Page.reload, without sending them; the tab
   closes cleanly and a new tab works *)
let test_crashed_tab_is_replaced () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id } ->
    let%lwt evaluate_failure = crash_tab_during_evaluate connection ~session in
    expect_target_crashed ~session ~context:"the waiting evaluate" evaluate_failure;
    let%lwt reload_failure =
      Browser_helpers.wait_for_failure ~seconds:1.0 ~hang_message:"Page.reload on a crashed tab was not refused"
        (call connection ~session (Cdp.Page.Reload.command (Cdp.Page.Reload.make_params ())))
    in
    expect_target_crashed ~session ~context:"Page.reload on the crashed tab" reload_failure;
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
    in
    let%lwt { session = new_session; target_id = _ } = Browser_helpers.open_page connection in
    let%lwt sum = evaluate connection ~session:new_session ~await_promise:false "1 + 1" in
    match sum.result.value with
    | Some (`Int 2) -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "the new tab did not evaluate 1 + 1")

(* crash 3: a tab is closed while a call waits on it *)
let test_closed_tab_fails_waiting_call () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id } ->
    let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
      Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url
    in
    let waiting_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
    let%lwt (_closed : Cdp.Target.Close_target.result) =
      call connection (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
    in
    match%lwt
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a closed tab left its waiting call hanging"
        waiting_evaluate
    with
    | Cdp_lwt.Connection.Session_detached detached when Cdp.Target.Session_id.equal detached session -> Lwt.return_unit
    | other_failure -> Alcotest.fail ("expected Session_detached, got " ^ Printexc.to_string other_failure))

(* over the pipe a dead or stopped browser ends the connection with Connection_closed and nothing else *)
let expect_connection_closed ~context failure =
  match failure with
  | Cdp_lwt.Connection.Connection_closed -> ()
  | other_failure -> Alcotest.fail (context ^ ": expected Connection_closed, got " ^ Printexc.to_string other_failure)

(* crash 4: the whole browser crashes while a call and an event wait are in flight *)
let test_browser_crash_fails_everything () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
      Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url
    in
    let waiting_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
    let waiting_event = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let (_crash_reply_never_comes : unit Lwt.t) =
      call connection (Cdp.Browser.Crash.command [@alert "-experimental"])
    in
    let%lwt evaluate_failure =
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a browser crash left a waiting call hanging"
        waiting_evaluate
    in
    expect_connection_closed ~context:"the waiting evaluate" evaluate_failure;
    let%lwt event_failure =
      Browser_helpers.wait_for_failure ~seconds:1.0 ~hang_message:"a browser crash left an event wait hanging"
        waiting_event
    in
    expect_connection_closed ~context:"the event wait" event_failure;
    let%lwt () =
      Browser_helpers.fail_after ~seconds:1.0 ~hang_message:"closed did not resolve after a browser crash"
        (Cdp_lwt.Connection.closed connection)
    in
    (* three calls: the first one can race the lost connection *)
    Lwt_list.iter_s
      (fun attempt ->
        let%lwt later_failure =
          Browser_helpers.wait_for_failure ~seconds:1.0
            ~hang_message:(Printf.sprintf "call %d after a browser crash was not refused" attempt)
            (call connection Cdp.Browser.Get_version.command)
        in
        expect_connection_closed ~context:(Printf.sprintf "call %d after the crash" attempt) later_failure;
        Lwt.return_unit)
      [ 1; 2; 3 ])

(* crash 5: Chrome.kill while a call and an event wait are in flight returns once Chrome and its profile are gone *)
let test_stopped_browser_fails_everything () =
  let dirs_before = Browser_helpers.count_profile_dirs () in
  Cdp_lwt.Chrome.with_launch (fun chrome ->
    Cdp_lwt.Connection.with_connection chrome.transport @@ fun connection ->
    let%lwt { session; target_id = _ } = Browser_helpers.open_page connection in
    let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
      Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url
    in
    let waiting_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
    let waiting_event = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let%lwt () = chrome.kill () in
    Alcotest.(check (list string)) "Chrome processes left" [] (Browser_helpers.find_chrome_command_lines ());
    Alcotest.(check int) "profile dirs" dirs_before (Browser_helpers.count_profile_dirs ());
    let%lwt evaluate_failure =
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a stopped browser left a waiting call hanging"
        waiting_evaluate
    in
    expect_connection_closed ~context:"the waiting evaluate" evaluate_failure;
    let%lwt event_failure =
      Browser_helpers.wait_for_failure ~seconds:1.0 ~hang_message:"a stopped browser left an event wait hanging"
        waiting_event
    in
    expect_connection_closed ~context:"the event wait" event_failure;
    let%lwt () =
      Browser_helpers.fail_after ~seconds:1.0 ~hang_message:"closed did not resolve after the browser stopped"
        (Cdp_lwt.Connection.closed connection)
    in
    let%lwt later_failure =
      Browser_helpers.wait_for_failure ~seconds:1.0 ~hang_message:"a call after the browser stopped was not refused"
        (call connection Cdp.Browser.Get_version.command)
    in
    expect_connection_closed ~context:"a call after the browser stopped" later_failure;
    Lwt.return_unit)

(* fails the test unless failure is Chrome refusing Runtime.evaluate on session because the page or frame went away *)
let expect_context_gone ~session ~context failure =
  let is_context_gone_message message =
    List.exists
      (fun known -> String.equal message known)
      [ "Inspected target navigated or closed"; "Execution context was destroyed." ]
  in
  match failure with
  | Cdp_lwt.Connection.Protocol_error
      { command_name; session = Some failed_session; error = { code = _; message; data = _ } }
    when String.equal command_name Cdp.Runtime.Evaluate.name
         && Cdp.Target.Session_id.equal failed_session session
         && is_context_gone_message message ->
    ()
  | other_failure ->
    Alcotest.fail
      (Printf.sprintf "%s: expected Chrome to refuse %s on session %s because the page went away, got %s" context
         Cdp.Runtime.Evaluate.name
         (Cdp.Target.Session_id.to_string session)
         (Printexc.to_string other_failure))

(* crash 8: the page reloads while an evaluate waits on it; Chrome fails the evaluate, the tab keeps working *)
let test_reload_during_evaluate () =
  with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
    let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
      Browser_helpers.navigate_and_wait_for_load connection ~session ~url:Browser_helpers.page_url
    in
    let reloaded = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
    let reloading_evaluate = evaluate connection ~session ~await_promise:true never_settling_promise in
    (* a data: page can't reload itself, so the browser reloads it *)
    let%lwt () = call connection ~session (Cdp.Page.Reload.command (Cdp.Page.Reload.make_params ())) in
    let%lwt evaluate_failure =
      Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a reload left the waiting evaluate hanging"
        reloading_evaluate
    in
    expect_context_gone ~session ~context:"the evaluate during the reload" evaluate_failure;
    let%lwt (_reloaded : Cdp.Page.Load_event_fired.params) =
      Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the page did not finish reloading" reloaded
    in
    let%lwt title = evaluate connection ~session ~await_promise:false "document.title" in
    match title.result.value with
    | Some (`String "smoke") -> Lwt.return_unit
    | _unexpected -> Alcotest.fail "the reloaded page did not evaluate")

(* crash 9: the page navigates itself away while an evaluate waits on it; Chrome fails the evaluate, the new page works *)
let test_navigation_during_evaluate () =
  let pages : Page_server.page list =
    [
      { path = "/first"; response = Html "<title>first</title>" };
      { path = "/second"; response = Html "<title>second</title>" };
    ]
  in
  Page_server.with_server ~pages (fun base_url ->
    with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
      let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
        Browser_helpers.navigate_and_wait_for_load connection ~session ~url:(base_url ^ "/first")
      in
      let arrived = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
      let navigating_evaluate =
        evaluate connection ~session ~await_promise:true ("location.href = '/second'; " ^ never_settling_promise)
      in
      let%lwt evaluate_failure =
        Browser_helpers.wait_for_failure ~seconds:10.0 ~hang_message:"a navigation left the waiting evaluate hanging"
          navigating_evaluate
      in
      expect_context_gone ~session ~context:"the evaluate during the navigation" evaluate_failure;
      let%lwt (_arrived : Cdp.Page.Load_event_fired.params) =
        Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the second page did not load" arrived
      in
      let%lwt title = evaluate connection ~session ~await_promise:false "document.title" in
      match title.result.value with
      | Some (`String "second") -> Lwt.return_unit
      | _unexpected -> Alcotest.fail "the tab did not end on the second page"))

(* crash 10: the page heads to a host that never answers; a new evaluate then waits until its own timeout fires, and
   the browser keeps working *)
let test_stalled_navigation_times_out () =
  let stall_requested, notify_stall_requested = Lwt.wait () in
  let pages : Page_server.page list =
    [
      { path = "/first"; response = Html "<title>first</title>" };
      {
        path = "/stall";
        response =
          Never_answer
            {
              on_request =
                (fun () ->
                  (* Chrome may ask twice; only the first request signals *)
                  match Lwt.is_sleeping stall_requested with
                  | false -> ()
                  | true -> Lwt.wakeup_later notify_stall_requested ());
            };
      };
    ]
  in
  Page_server.with_server ~pages (fun base_url ->
    with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
      let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
        Browser_helpers.navigate_and_wait_for_load connection ~session ~url:(base_url ^ "/first")
      in
      let%lwt (_leaving : Cdp.Runtime.Evaluate.result) =
        evaluate connection ~session ~await_promise:false "location.href = '/stall'; 'leaving'"
      in
      (* the request reaching the server means the browser has started the navigation *)
      let%lwt () =
        Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the request for /stall never arrived" stall_requested
      in
      let call_timeout = 2.0 in
      let asked_at = Unix.gettimeofday () in
      let%lwt evaluate_failure =
        Browser_helpers.get_failure
          (Cdp_lwt.Connection.call connection ~session ~timeout:call_timeout
             (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression:"document.title" ())))
      in
      let waited = Unix.gettimeofday () -. asked_at in
      (match evaluate_failure with
      | Cdp_lwt.Connection.Call_timeout _command ->
        Alcotest.(check bool)
          (Printf.sprintf "timed out on time (%.1fs)" waited)
          true
          (waited >= call_timeout -. 0.1 && waited < call_timeout +. 1.0)
      | other_failure -> Alcotest.fail ("expected Call_timeout, got " ^ Printexc.to_string other_failure));
      let%lwt version = call connection Cdp.Browser.Get_version.command in
      Alcotest.(check bool) "the browser still answers" true (String.length version.product > 0);
      Lwt.return_unit))

(* crash 11: an iframe is removed while an evaluate waits inside it; Chrome fails the evaluate, the page keeps working *)
let test_removed_iframe_fails_waiting_evaluate () =
  let pages : Page_server.page list =
    [
      { path = "/parent"; response = Html "<title>parent</title><iframe src=\"/child\"></iframe>" };
      { path = "/child"; response = Html "<title>child</title>" };
    ]
  in
  Page_server.with_server ~pages (fun base_url ->
    with_page ~transport_kind:Pipe ~extra_args:[] (fun connection { session; target_id = _ } ->
      let%lwt (_loaded : Cdp.Page.Load_event_fired.params) =
        Browser_helpers.navigate_and_wait_for_load connection ~session ~url:(base_url ^ "/parent")
      in
      let%lwt tree = call connection ~session Cdp.Page.Get_frame_tree.command in
      let%lwt child_frame_id =
        match tree.frame_tree.child_frames with
        | Some ({ frame; child_frames = _ } :: _other_children) -> Lwt.return frame.id
        | Some [] | None -> Alcotest.fail "the page has no iframe"
      in
      let%lwt world =
        call connection ~session
          (Cdp.Page.Create_isolated_world.command
             (Cdp.Page.Create_isolated_world.make_params ~frame_id:child_frame_id ()))
      in
      let%lwt iframe_title =
        call connection ~session
          (Cdp.Runtime.Evaluate.command
             (Cdp.Runtime.Evaluate.make_params ~expression:"document.title" ~context_id:world.execution_context_id ()))
      in
      let%lwt () =
        match iframe_title.result.value with
        | Some (`String "child") -> Lwt.return_unit
        | _unexpected -> Alcotest.fail "the isolated world is not in the iframe"
      in
      let waiting_in_iframe =
        call connection ~session
          (Cdp.Runtime.Evaluate.command
             (Cdp.Runtime.Evaluate.make_params ~expression:never_settling_promise ~await_promise:true
                ~context_id:world.execution_context_id ()))
      in
      let%lwt (_removed : Cdp.Runtime.Evaluate.result) =
        evaluate connection ~session ~await_promise:false "document.querySelector('iframe').remove(); 'removed'"
      in
      let%lwt evaluate_failure =
        Browser_helpers.wait_for_failure ~seconds:10.0
          ~hang_message:"a removed iframe left its waiting evaluate hanging" waiting_in_iframe
      in
      expect_context_gone ~session ~context:"the evaluate in the removed iframe" evaluate_failure;
      let%lwt title = evaluate connection ~session ~await_promise:false "document.title" in
      match title.result.value with
      | Some (`String "parent") -> Lwt.return_unit
      | _unexpected -> Alcotest.fail "the parent page stopped working"))

let () =
  Browser_helpers.use_private_temp_dir ();
  Lwt_main.run
    (Alcotest_lwt.run "browser crash"
       [
         ( "tab",
           [
             Browser_helpers.define_test "a closed tab fails its event wait typed" test_closed_tab_fails_event_wait;
             Browser_helpers.define_test "a closed tab's session refuses later calls and waits at once"
               test_closed_tab_refuses_later_calls_and_waits;
             Browser_helpers.define_test "a closed tab's iframe session gets its own detach, and no waiter is left"
               test_closed_tab_detaches_iframe_session;
             Browser_helpers.define_test "a tab crash fails the call waiting on that tab"
               test_tab_crash_fails_waiting_call;
             Browser_helpers.define_test "later calls on a crashed tab are refused, it closes, and a new tab works"
               test_crashed_tab_is_replaced;
             Browser_helpers.define_test "a closed tab fails the call waiting on it" test_closed_tab_fails_waiting_call;
             Browser_helpers.define_test "a reload during an evaluate fails it typed, and the tab keeps working"
               test_reload_during_evaluate;
             Browser_helpers.define_test "a navigation during an evaluate fails it typed, and the new page works"
               test_navigation_during_evaluate;
             Browser_helpers.define_test "an evaluate during a stalled navigation times out on time, the browser lives"
               test_stalled_navigation_times_out;
             Browser_helpers.define_test "a removed iframe fails the evaluate waiting in it, and the page works"
               test_removed_iframe_fails_waiting_evaluate;
           ] );
         ( "browser",
           [
             Browser_helpers.define_test "a browser crash fails every call and wait, and later calls at once"
               test_browser_crash_fails_everything;
             Browser_helpers.define_test "a stopped browser fails every call and wait, and later calls at once"
               test_stopped_browser_fails_everything;
           ] );
       ])
