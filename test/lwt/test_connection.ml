(* Connection logic tests over an in-memory fake transport: no browser, no
   network. The fake records what was sent and lets the test inject incoming
   messages or close the pipe. *)

type fake = {
  transport : Cdp_lwt.Transport.t;
  sent : string list ref;
  inject : string -> unit;
  kill : unit -> unit;
}

exception Fake_transport_failure
exception Fake_callback_failure

let make_fake () =
  let incoming, push_incoming = Lwt_stream.create () in
  let sent = ref [] in
  let transport =
    {
      Cdp_lwt.Transport.send =
        (fun payload ->
          sent := payload :: !sent;
          Lwt.return_unit);
      receive = (fun () -> Lwt_stream.get incoming);
      close =
        (fun () ->
          push_incoming None;
          Lwt.return_unit);
    }
  in
  { transport; sent; inject = (fun raw -> push_incoming (Some raw)); kill = (fun () -> push_incoming None) }

(* let the connection's read loop run over the injected messages *)
let settle () = Lwt.pause ()

let get_version = Cdp.Browser.Get_version.command
let enable_security = Cdp.Security.Enable.command

(* one round of a speed test: CPU seconds spent in the timed part, and how many events or detaches it handled *)
type timed_round = {
  seconds : float;
  items : int;
}

let minimum_run_seconds = 0.1
let maximum_time_ratio = 4.

(* repeats [run_round] until its timed parts add up to 0.1 s, three times; the best of the three, in seconds per item *)
let measure_best_time_per_item ~run_round =
  let rec measure_one_run total =
    match total.seconds >= minimum_run_seconds with
    | true -> Lwt.return (total.seconds /. Float.of_int total.items)
    | false ->
      let%lwt { seconds; items } = run_round () in
      measure_one_run { seconds = total.seconds +. seconds; items = total.items + items }
  in
  let%lwt times_per_item = Lwt_list.map_s (fun _run -> measure_one_run { seconds = 0.; items = 0 }) [ 1; 2; 3 ] in
  times_per_item |> List.fold_left Float.min Float.infinity |> Lwt.return

(* runs [timed_part] and returns the CPU seconds it took, with [items] *)
let time_round ~items timed_part =
  let started = Sys.time () in
  let%lwt () = timed_part () in
  Lwt.return { seconds = Sys.time () -. started; items }

let burst_size = 1_000

(* seconds per Page.loadEventFired for session-0 or the last session, whichever is slower; one on_event per session *)
let measure_event_time ~session_count =
  let fake = make_fake () in
  let connection = Cdp_lwt.Connection.create fake.transport in
  let delivery_counts = Array.make session_count 0 in
  List.init session_count Fun.id
  |> List.iter (fun session_index ->
    let session = session_index |> Printf.sprintf "session-%d" |> Cdp.Target.Session_id.of_string in
    let (_unsubscribe : unit -> unit) =
      Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (fun _fired ->
        delivery_counts.(session_index) <- delivery_counts.(session_index) + 1)
    in
    ());
  assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = session_count);
  let measure_target_time target_index =
    let target_event =
      Printf.sprintf {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"session-%d"}|}
        target_index
    in
    let run_round () =
      let expected_delivery_counts =
        delivery_counts
        |> Array.mapi (fun session_index delivery_count ->
          match Int.equal session_index target_index with
          | false -> delivery_count
          | true -> delivery_count + burst_size)
      in
      let%lwt round =
        time_round ~items:burst_size (fun () ->
          for _event = 1 to burst_size do
            fake.inject target_event
          done;
          settle ())
      in
      assert (delivery_counts = expected_delivery_counts);
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = session_count);
      Lwt.return round
    in
    measure_best_time_per_item ~run_round
  in
  let%lwt target_times = [ 0; session_count - 1 ] |> List.sort_uniq Int.compare |> Lwt_list.map_s measure_target_time in
  target_times |> List.fold_left Float.max 0. |> Lwt.return

let subscribed_events =
  List.init 10 (fun index -> { Cdp.Event.name = Printf.sprintf "Demo.event%d" index; parse = ignore })

(* the same items in a random order drawn from [random_state], e.g. [3; 1; 2] for [1; 2; 3] *)
let shuffle_items ~random_state items =
  let shuffled = Array.of_list items in
  for index = Array.length shuffled - 1 downto 1 do
    let swapped_index = Random.State.int random_state (index + 1) in
    let item = shuffled.(index) in
    shuffled.(index) <- shuffled.(swapped_index);
    shuffled.(swapped_index) <- item
  done;
  Array.to_list shuffled

(* seconds per detach of [session_count] sessions, 10 on_event each, in a fixed shuffled order; session-kept stays *)
let measure_detach_time ~session_count =
  let session_names = List.init session_count (Printf.sprintf "session-%d") in
  let detaches =
    session_names
    |> List.map (Printf.sprintf {|{"method":"Target.detachedFromTarget","params":{"sessionId":"%s"}}|})
    |> shuffle_items ~random_state:(Random.State.make [| 42 |])
  in
  let subscribed_event_names = subscribed_events |> List.map (fun { Cdp.Event.name; parse = _ } -> name) in
  let kept_session_events =
    subscribed_event_names |> List.map (Printf.sprintf {|{"method":"%s","params":{},"sessionId":"session-kept"}|})
  in
  let handlers_per_session = List.length subscribed_events in
  let run_round () =
    let fake = make_fake () in
    let connection = Cdp_lwt.Connection.create fake.transport in
    let kept_session_deliveries = ref [] in
    let detached_session_delivery_count = ref 0 in
    "session-kept" :: session_names
    |> List.iter (fun session_name ->
      let session = Cdp.Target.Session_id.of_string session_name in
      let is_kept_session = String.equal session_name "session-kept" in
      subscribed_events
      |> List.iter (fun event ->
        let record_delivery () =
          match is_kept_session with
          | false -> incr detached_session_delivery_count
          | true -> kept_session_deliveries := event.Cdp.Event.name :: !kept_session_deliveries
        in
        let (_unsubscribe : unit -> unit) = Cdp_lwt.Connection.on_event connection ~session event record_delivery in
        ()));
    assert (
      Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = handlers_per_session * (session_count + 1));
    let%lwt round =
      time_round ~items:session_count (fun () ->
        List.iter fake.inject detaches;
        settle ())
    in
    assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = handlers_per_session);
    List.iter fake.inject kept_session_events;
    let%lwt () = settle () in
    assert (List.rev !kept_session_deliveries = subscribed_event_names);
    assert (!detached_session_delivery_count = 0);
    fake.kill ();
    let%lwt () = Cdp_lwt.Connection.closed connection in
    Lwt.return round
  in
  measure_best_time_per_item ~run_round

(* measures both sizes and fails when an item costs more than 4 times as much with the larger one *)
let check_cost_growth ~item ~small_session_count ~large_session_count measure_time_per_item =
  let%lwt small_time = measure_time_per_item ~session_count:small_session_count in
  let%lwt large_time = measure_time_per_item ~session_count:large_session_count in
  let ratio = large_time /. small_time in
  let report =
    Printf.sprintf "%s costs %.1f us with %d sessions and %.1f us with %d: %.1f times as much, the limit is %g" item
      (large_time *. 1e6) large_session_count (small_time *. 1e6) small_session_count ratio maximum_time_ratio
  in
  print_endline report;
  match ratio > maximum_time_ratio with
  | false -> Lwt.return_unit
  | true -> failwith report

(* the timestamps seen by the handler that ran first on the first event, and by the other one *)
type handler_run_order = {
  seen_by_first_runner : float list ref;
  seen_by_second_runner : float list ref;
}

(* on the first event, whichever handler runs first unsubscribes the other and subscribes a late one *)
let check_handler_changes_during_delivery ~older_session ~newer_session ~event_session =
  let fake = make_fake () in
  let connection = Cdp_lwt.Connection.create fake.transport in
  let session_field =
    match event_session with
    | None -> ""
    | Some session -> session |> Cdp.Target.Session_id.to_string |> Printf.sprintf {|,"sessionId":"%s"|}
  in
  let inject_event timestamp =
    Printf.sprintf {|{"method":"Page.loadEventFired","params":{"timestamp":%.1f}%s}|} timestamp session_field
    |> fake.inject
  in
  let seen_by_older = ref [] in
  let seen_by_newer = ref [] in
  let seen_by_late = ref [] in
  let record_timestamp seen { Cdp.Page.Load_event_fired.timestamp } =
    seen := Cdp.Network.Monotonic_time.to_float timestamp :: !seen
  in
  let unsubscribe_older = ref (fun () -> ()) in
  let unsubscribe_newer = ref (fun () -> ()) in
  let run_order = ref None in
  let record_and_replace_other ~seen ~seen_by_other ~unsubscribe_other fired =
    record_timestamp seen fired;
    match !run_order with
    | Some _run_order -> ()
    | None ->
      run_order := Some { seen_by_first_runner = seen; seen_by_second_runner = seen_by_other };
      !unsubscribe_other ();
      let (_unsubscribe_late : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (record_timestamp seen_by_late)
      in
      ()
  in
  unsubscribe_older :=
    Cdp_lwt.Connection.on_event connection ?session:older_session Cdp.Page.Load_event_fired.event
      (record_and_replace_other ~seen:seen_by_older ~seen_by_other:seen_by_newer ~unsubscribe_other:unsubscribe_newer);
  unsubscribe_newer :=
    Cdp_lwt.Connection.on_event connection ?session:newer_session Cdp.Page.Load_event_fired.event
      (record_and_replace_other ~seen:seen_by_newer ~seen_by_other:seen_by_older ~unsubscribe_other:unsubscribe_older);
  inject_event 1.0;
  let%lwt () = settle () in
  assert (!seen_by_older = [ 1.0 ]);
  assert (!seen_by_newer = [ 1.0 ]);
  assert (!seen_by_late = []);
  inject_event 2.0;
  let%lwt () = settle () in
  assert (!seen_by_late = [ 2.0 ]);
  match !run_order with
  | None -> failwith "no handler ran on the first event"
  | Some { seen_by_first_runner; seen_by_second_runner } ->
    assert (!seen_by_first_runner = [ 2.0; 1.0 ]);
    assert (!seen_by_second_runner = [ 1.0 ]);
    Lwt.return_unit

(* a handler cancels the wait when it runs, then one event arrives; the wait must still end with that event *)
let check_wait_cancelled_during_delivery ~handler_registered_first =
  let fake = make_fake () in
  let connection = Cdp_lwt.Connection.create fake.transport in
  let part_name =
    match handler_registered_first with
    | false -> "wait first"
    | true -> "handler first"
  in
  let cancel_wait = ref (fun () -> ()) in
  let handler_runs = ref 0 in
  let subscribe_cancelling_handler () =
    let (_unsubscribe : unit -> unit) =
      Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired ->
        incr handler_runs;
        !cancel_wait ())
    in
    ()
  in
  let start_wait () =
    let wait = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
    (cancel_wait := fun () -> Lwt.cancel wait);
    wait
  in
  let wait =
    match handler_registered_first with
    | true ->
      subscribe_cancelling_handler ();
      start_wait ()
    | false ->
      let wait = start_wait () in
      subscribe_cancelling_handler ();
      wait
  in
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0}}|};
  let%lwt () = settle () in
  match Lwt.state wait with
  | Lwt.Sleep -> Printf.sprintf "%s: the wait still waits after the event" part_name |> failwith
  | Lwt.Fail failure ->
    Printf.sprintf "%s: the wait failed with %s instead of getting the event" part_name (Printexc.to_string failure)
    |> failwith
  | Lwt.Return { Cdp.Page.Load_event_fired.timestamp } ->
    assert (Cdp.Network.Monotonic_time.to_float timestamp = 1.0);
    assert (!handler_runs = 1);
    Lwt.return_unit

(* what the connection holds and what went to Chrome, to check that a step changed nothing *)
type connection_contents = {
  pending_calls : int;
  event_waiters : int;
  sessions_with_waiters : int;
  crashed_sessions : int;
  sent_payloads : string list;
}

let collect_connection_contents ~fake connection =
  {
    pending_calls = Cdp_lwt.Connection.For_testing.count_pending_calls connection;
    event_waiters = Cdp_lwt.Connection.For_testing.count_all_event_waiters connection;
    sessions_with_waiters = Cdp_lwt.Connection.For_testing.count_sessions_with_waiters connection;
    crashed_sessions = Cdp_lwt.Connection.For_testing.count_crashed_sessions connection;
    sent_payloads = !(fake.sent);
  }

(* calls Page.navigate on a fresh connection, answers it with [reply] and returns the exception the call fails with *)
let get_refused_call_failure ~session ~reply =
  let fake = make_fake () in
  let connection = Cdp_lwt.Connection.create fake.transport in
  let navigate = Cdp.Page.Navigate.make_params ~url:"https://example.com/" () |> Cdp.Page.Navigate.command in
  let refused = Cdp_lwt.Connection.call connection ?session navigate in
  fake.inject reply;
  match%lwt refused with
  | exception failure -> Lwt.return failure
  | (_navigated : Cdp.Page.Navigate.result) -> assert false

(* asserts that [promise] has already failed with Session_detached [session], e.g. a call on a forgotten session *)
let expect_session_detached_at_once ~session promise =
  assert (promise |> Lwt.map ignore |> Lwt.state = Lwt.Fail (Cdp_lwt.Connection.Session_detached session))

(* forgets the sessions "<prefix>1" to "<prefix><count>", e.g. "s1" to "s4097" *)
let forget_numbered_sessions connection ~prefix ~count =
  List.init count (fun offset -> Printf.sprintf "%s%d" prefix (offset + 1))
  |> List.iter (fun session_name ->
    session_name |> Cdp.Target.Session_id.of_string |> Cdp_lwt.Connection.forget_session connection)

(* a wait and calls on [session] fail at once, its on_event does nothing, and live-session still works *)
let check_refused_session ~fake connection ~session ~live_call_id =
  let live = Cdp.Target.Session_id.of_string "live-session" in
  let contents_before_refused = collect_connection_contents ~fake connection in
  expect_session_detached_at_once ~session
    (Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event);
  expect_session_detached_at_once ~session (Cdp_lwt.Connection.call connection ~session enable_security);
  (* a timeout of 0 is refused before the session is looked at *)
  (match Cdp_lwt.Connection.call connection ~session ~timeout:0. enable_security |> Lwt.state with
  | Lwt.Fail (Invalid_argument reason) ->
    assert (String.starts_with ~prefix:"Cdp_lwt.Connection.call Security.enable: timeout" reason)
  | Lwt.Fail _ | Lwt.Return () | Lwt.Sleep -> assert false);
  assert (collect_connection_contents ~fake connection = contents_before_refused);
  let live_call = Cdp_lwt.Connection.call connection ~session:live enable_security in
  let live_wait = Cdp_lwt.Connection.next_event connection ~session:live Cdp.Page.Load_event_fired.event in
  let contents_with_live_work = collect_connection_contents ~fake connection in
  assert (List.length contents_with_live_work.sent_payloads = List.length contents_before_refused.sent_payloads + 1);
  assert (contents_with_live_work.event_waiters = contents_before_refused.event_waiters + 1);
  assert (contents_with_live_work.sessions_with_waiters = contents_before_refused.sessions_with_waiters + 1);
  let refused_handler_runs = ref 0 in
  let unsubscribe_refused_handler =
    Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (fun _fired ->
      incr refused_handler_runs)
  in
  assert (collect_connection_contents ~fake connection = contents_with_live_work);
  session
  |> Cdp.Target.Session_id.to_string
  |> Printf.sprintf {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"%s"}|}
  |> fake.inject;
  let%lwt () = settle () in
  assert (!refused_handler_runs = 0);
  unsubscribe_refused_handler ();
  assert (collect_connection_contents ~fake connection = contents_with_live_work);
  assert (live_wait |> Lwt.map ignore |> Lwt.state = Lwt.Sleep);
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"live-session"}|};
  Printf.sprintf {|{"id":%d,"result":{}}|} live_call_id |> fake.inject;
  let%lwt { Cdp.Page.Load_event_fired.timestamp } = live_wait in
  assert (Cdp.Network.Monotonic_time.to_float timestamp = 2.0);
  let%lwt () = live_call in
  assert (!refused_handler_runs = 0);
  Lwt.return_unit

(* a wait and a call that a handler started on one session *)
type started_work = {
  started_wait : unit Lwt.t;
  started_call : unit Lwt.t;
}

let tests =
  [
    (* first in the list: no case has paused yet, so forget_session runs outside any Lwt callback *)
    Alcotest_lwt.test_case_sync
      "forget_session outside Lwt fails calls answered during the forget and refuses a wait started then" `Quick
      (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session = Cdp.Target.Session_id.of_string "session-s" in
      let first_call = Cdp_lwt.Connection.call connection ~session enable_security in
      let second_call = Cdp_lwt.Connection.call connection ~session enable_security in
      let wait_started_during_forget = ref Lwt.return_unit in
      let replies_injected = ref false in
      (* the first call to fail starts a wait and injects the replies to both calls *)
      let start_wait_and_inject_replies _call_failure =
        match !replies_injected with
        | true -> ()
        | false ->
          replies_injected := true;
          wait_started_during_forget :=
            Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event |> Lwt.map ignore;
          fake.inject {|{"id":1,"result":{}}|};
          fake.inject {|{"id":2,"result":{}}|}
      in
      Lwt.on_failure first_call start_wait_and_inject_replies;
      Lwt.on_failure second_call start_wait_and_inject_replies;
      Cdp_lwt.Connection.forget_session connection session;
      (match Lwt.state !wait_started_during_forget with
      | Lwt.Fail failure when failure = Cdp_lwt.Connection.Session_detached session -> ()
      | Lwt.Sleep -> failwith "the wait started during the forget still waits"
      | Lwt.Return () -> failwith "forget_session ran inside an Lwt callback: no call's failure handler has run yet"
      | Lwt.Fail failure ->
        Printf.sprintf "the wait started during the forget failed with %s" (Printexc.to_string failure) |> failwith);
      assert (Lwt.state first_call = Lwt.Fail (Cdp_lwt.Connection.Session_detached session));
      assert (Lwt.state second_call = Lwt.Fail (Cdp_lwt.Connection.Session_detached session)));
    Lwt_test_helpers.define_test "out-of-order responses reach the right callers" (fun () ->
      (* out-of-order responses: two calls, answers arrive reversed *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let first = Cdp_lwt.Connection.call connection get_version in
      let second = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":2,"result":{}}|};
      fake.inject
        {|{"id":1,"result":{"protocolVersion":"1.3","product":"Chrome/1","revision":"r","userAgent":"u","jsVersion":"14"}}|};
      let%lwt version = first in
      let%lwt () = second in
      assert (version.product = "Chrome/1");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "event interleaved between request and response" (fun () ->
      (* an event interleaved between request and response *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let waiting_event = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      let waiting_call = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.5}}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt fired = waiting_event in
      let%lwt () = waiting_call in
      assert (Cdp.Network.Monotonic_time.to_float fired.timestamp = 1.5);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "connection death rejects everything in flight, nothing hangs" (fun () ->
      (* connection death with two calls and an event wait in flight *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let first = Cdp_lwt.Connection.call connection get_version in
      let second = Cdp_lwt.Connection.call connection enable_security in
      let waiting_event = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      fake.kill ();
      let all_rejected promise =
        match%lwt promise with
        | exception Cdp_lwt.Connection.Connection_closed -> Lwt.return_true
        | exception _other -> Lwt.return_false
        | _result -> Lwt.return_false
      in
      let%lwt first_rejected = all_rejected (Lwt.map ignore first) in
      let%lwt second_rejected = all_rejected second in
      let%lwt event_rejected = all_rejected (Lwt.map ignore waiting_event) in
      assert (first_rejected && second_rejected && event_rejected);
      let%lwt () = Cdp_lwt.Connection.closed connection in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "protocol error becomes Protocol_error with the code" (fun () ->
      (* a protocol error becomes a typed exception *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let failing = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":1,"error":{"code":-32601,"message":"Security.enable was not found"}}|};
      let%lwt () =
        match%lwt failing with
        | exception
            Cdp_lwt.Connection.Protocol_error
              { command_name = _; session = _; error = { code = -32601; message = _; data = _ } } ->
          Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a refused call carries its command, its session and Chrome's error" (fun () ->
      let session = Cdp.Target.Session_id.of_string "8E2C5D1A" in
      let%lwt failure =
        get_refused_call_failure ~session:(Some session)
          ~reply:{|{"id":1,"sessionId":"8E2C5D1A","error":{"code":-32000,"message":"Not attached to an active page"}}|}
      in
      (match failure with
      | Cdp_lwt.Connection.Protocol_error
          {
            command_name = "Page.navigate";
            session = Some carried_session;
            error = { code = -32000; message = "Not attached to an active page"; data = None };
          }
        when Cdp.Target.Session_id.equal carried_session session ->
        ()
      | _other_failure -> assert false);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a refused call without a session carries None and Chrome's data" (fun () ->
      let%lwt failure =
        get_refused_call_failure ~session:None
          ~reply:
            {|{"id":1,"error":{"code":-32602,"message":"Invalid parameters","data":"Failed to deserialize params.url"}}|}
      in
      (match failure with
      | Cdp_lwt.Connection.Protocol_error
          {
            command_name = "Page.navigate";
            session = None;
            error =
              {
                code = -32602;
                message = "Invalid parameters";
                data = Some (`String "Failed to deserialize params.url");
              };
          } ->
        ()
      | _other_failure -> assert false);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "Protocol_error prints the command and the session" (fun () ->
      let%lwt failure =
        get_refused_call_failure
          ~session:(Some (Cdp.Target.Session_id.of_string "8E2C5D1A"))
          ~reply:{|{"id":1,"sessionId":"8E2C5D1A","error":{"code":-32000,"message":"Not attached to an active page"}}|}
      in
      Alcotest.(check string)
        "printed failure"
        "Cdp_lwt.Connection.Protocol_error: Page.navigate on session 8E2C5D1A: -32000 Not attached to an active page"
        (Printexc.to_string failure);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "Protocol_error prints Chrome's data as JSON" (fun () ->
      let%lwt failure =
        get_refused_call_failure ~session:None
          ~reply:
            {|{"id":1,"error":{"code":-32602,"message":"Invalid parameters","data":"Failed to deserialize params.url"}}|}
      in
      Alcotest.(check string)
        "printed failure"
        {|Cdp_lwt.Connection.Protocol_error: Page.navigate: -32602 Invalid parameters; data: "Failed to deserialize params.url"|}
        (Printexc.to_string failure);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "events are routed by session" (fun () ->
      (* events are routed by session *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session_a = Cdp.Target.Session_id.of_string "A" in
      let for_a = Cdp_lwt.Connection.next_event connection ~session:session_a Cdp.Page.Load_event_fired.event in
      let for_anyone = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.5},"sessionId":"B"}|};
      let%lwt () = settle () in
      assert (Lwt.state for_a = Lwt.Sleep);
      let%lwt anyone = for_anyone in
      assert (Cdp.Network.Monotonic_time.to_float anyone.timestamp = 2.5);
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":3.5},"sessionId":"A"}|};
      let%lwt fired_a = for_a in
      assert (Cdp.Network.Monotonic_time.to_float fired_a.timestamp = 3.5);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "sent envelope carries id, method, and session" (fun () ->
      (* what went on the wire is a correct envelope *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let (_ignored : unit Lwt.t) =
        Cdp_lwt.Connection.call connection ~session:(Cdp.Target.Session_id.of_string "S1") enable_security
      in
      let%lwt () = settle () in
      (match !(fake.sent) with
      | [ raw ] ->
        assert (
          Yojson.Basic.from_string raw
          = `Assoc [ "id", `Int 1; "method", `String "Security.enable"; "sessionId", `String "S1" ])
      | _unexpected -> assert false);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "timeout raises Call_timeout; the late response is dropped" (fun () ->
      (* timeout fires, and the late response is dropped harmlessly *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let slow = Cdp_lwt.Connection.call connection ~timeout:0.05 get_version in
      let%lwt () =
        match%lwt Lwt.map ignore slow with
        | exception Cdp_lwt.Connection.Call_timeout "Browser.getVersion" -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      fake.inject
        {|{"id":1,"result":{"protocolVersion":"1.3","product":"late","revision":"r","userAgent":"u","jsVersion":"14"}}|};
      let followup = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = followup in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "unparseable result rejects one call, the connection survives" (fun () ->
      (* a response that fails to parse rejects that call only *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let poisoned = Cdp_lwt.Connection.call connection get_version in
      fake.inject {|{"id":1,"result":{"unexpected":"shape"}}|};
      let%lwt () =
        match%lwt Lwt.map ignore poisoned with
        | exception Cdp_lwt.Connection.Protocol_error _classified -> assert false
        | exception _parse_failure -> Lwt.return_unit
        | () -> assert false
      in
      let survivor = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = survivor in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "garbage on the wire is ignored, the connection keeps working" (fun () ->
      (* wire garbage is ignored and the connection keeps working *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let resilient = Cdp_lwt.Connection.call connection enable_security in
      fake.inject "this is not even json";
      fake.inject {|{"neither":"response","nor":"event"}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = resilient in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "call and next_event on a closed connection fail fast" (fun () ->
      (* calling on a closed connection fails fast instead of hanging *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      fake.kill ();
      let%lwt () = Cdp_lwt.Connection.closed connection in
      let%lwt () =
        match%lwt Cdp_lwt.Connection.call connection enable_security with
        | exception Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      let%lwt () =
        match%lwt Lwt.map ignore (Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event) with
        | exception Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "concurrent waiters both fire; other events are undisturbed" (fun () ->
      (* two waiters on one event both fire; another event is undisturbed *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let first_waiter = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      let second_waiter = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      let other_event = Cdp_lwt.Connection.next_event connection Cdp.Page.Frame_detached.event in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":4.5}}|};
      let%lwt first_fired = first_waiter in
      let%lwt second_fired = second_waiter in
      assert (Cdp.Network.Monotonic_time.to_float first_fired.timestamp = 4.5);
      assert (Cdp.Network.Monotonic_time.to_float second_fired.timestamp = 4.5);
      let%lwt () = settle () in
      assert (Lwt.state (Lwt.map ignore other_event) = Lwt.Sleep);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "re-armed waiters see events in order" (fun () ->
      (* re-armed one-shot waiters see events in order *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let first_round = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0}}|};
      let%lwt first_seen = first_round in
      let second_round = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0}}|};
      let%lwt second_seen = second_round in
      assert (Cdp.Network.Monotonic_time.to_float first_seen.timestamp = 1.0);
      assert (Cdp.Network.Monotonic_time.to_float second_seen.timestamp = 2.0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "local close rejects in-flight calls and resolves closed" (fun () ->
      (* local close (not remote death) rejects in-flight work and resolves closed *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let in_flight = Cdp_lwt.Connection.call connection enable_security in
      let%lwt () = Cdp_lwt.Connection.close connection in
      let%lwt () =
        match%lwt in_flight with
        | exception Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      let%lwt () = Cdp_lwt.Connection.closed connection in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a cancelled call cleans up and the connection keeps working" (fun () ->
      (* Lwt.cancel on a call cleans up; the connection keeps working *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let cancelled = Cdp_lwt.Connection.call connection get_version in
      let%lwt () = settle () in
      Lwt.cancel cancelled;
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      fake.inject
        {|{"id":1,"result":{"protocolVersion":"1.3","product":"late","revision":"r","userAgent":"u","jsVersion":"14"}}|};
      let survivor = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = survivor in
      assert (Lwt.state (Lwt.map ignore cancelled) = Lwt.Fail Lwt.Canceled);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "on_event sees every occurrence until unsubscribed" (fun () ->
      (* persistent on_event sees every occurrence until unsubscribed;
           one-shot waiters alongside it are unaffected *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let seen = ref [] in
      let unsubscribe =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun fired ->
          seen := Cdp.Network.Monotonic_time.to_float fired.timestamp :: !seen)
      in
      let one_shot = Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0}}|};
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0}}|};
      let%lwt first_shot = one_shot in
      assert (Cdp.Network.Monotonic_time.to_float first_shot.timestamp = 1.0);
      let%lwt () = settle () in
      assert (!seen = [ 2.0; 1.0 ]);
      unsubscribe ();
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":3.0}}|};
      let%lwt () = settle () in
      assert (!seen = [ 2.0; 1.0 ]);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a transport's own error reaches in-flight calls typed" (fun () ->
      (* a transport that dies with its own error delivers it to in-flight
           work, instead of the generic Connection_closed *)
      let incoming, push_incoming = Lwt_stream.create () in
      let dying_transport =
        {
          Cdp_lwt.Transport.send = (fun _payload -> Lwt.return_unit);
          receive =
            (fun () ->
              match%lwt Lwt_stream.get incoming with
              | Some _ as message -> Lwt.return message
              | None -> Lwt.fail Fake_transport_failure);
          close =
            (fun () ->
              push_incoming None;
              Lwt.return_unit);
        }
      in
      let connection = Cdp_lwt.Connection.create dying_transport in
      let in_flight = Cdp_lwt.Connection.call connection enable_security in
      push_incoming None;
      let%lwt () =
        match%lwt in_flight with
        | exception Fake_transport_failure -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      let%lwt () = Cdp_lwt.Connection.closed connection in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a lone-surrogate message is repaired, not dropped" (fun () ->
      (* a message the json parser rejects only for an unpaired surrogate
       escape is repaired and delivered, not silently dropped *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let awaiting = Cdp_lwt.Connection.call connection enable_security in
      fake.inject "{\"id\":1,\"result\":{},\"note\":\"\\ud83d\"}";
      let%lwt () = awaiting in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "an oversized-integer message is delivered, not dropped" (fun () ->
      (* a message holding an integer past OCaml's 63 bits is reparsed
       tolerantly and delivered, not silently dropped *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let awaiting = Cdp_lwt.Connection.call connection enable_security in
      fake.inject "{\"id\":1,\"result\":{},\"big\":4611686018427387904}";
      let%lwt () = awaiting in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a detached session fails its calls and waiters; the rest survives" (fun () ->
      (* a detached session fails ITS in-flight work typed; work on other
       sessions (and the root) survives untouched *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session = Cdp.Target.Session_id.of_string "dead-session" in
      let session_call = Cdp_lwt.Connection.call connection ~session enable_security in
      let session_event = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
      let surviving_session = Cdp.Target.Session_id.of_string "surviving-session" in
      let surviving_session_event =
        Cdp_lwt.Connection.next_event connection ~session:surviving_session Cdp.Page.Load_event_fired.event
      in
      let root_call = Cdp_lwt.Connection.call connection get_version in
      let second_session_call = Cdp_lwt.Connection.call connection ~session enable_security in
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"dead-session","targetId":"t"}}|};
      let expect_detached call_on_session =
        match%lwt call_on_session with
        | exception Cdp_lwt.Connection.Session_detached detached ->
          assert (Cdp.Target.Session_id.to_string detached = "dead-session");
          Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      let%lwt () = expect_detached session_call in
      let%lwt () = expect_detached second_session_call in
      let%lwt () =
        match%lwt Lwt.map ignore session_event with
        | exception Cdp_lwt.Connection.Session_detached _detached -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      fake.inject
        {|{"id":2,"result":{"protocolVersion":"1.3","product":"alive","revision":"r","userAgent":"u","jsVersion":"14"}}|};
      let%lwt version = root_call in
      assert (version.product = "alive");
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      (* surviving-session waits on the same event as dead-session did, and still gets it *)
      assert (
        Cdp_lwt.Connection.For_testing.count_event_waiters connection ~event_name:Cdp.Page.Load_event_fired.event.name
        = 1);
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"surviving-session"}|};
      let%lwt { Cdp.Page.Load_event_fired.timestamp } = surviving_session_event in
      assert (Cdp.Network.Monotonic_time.to_float timestamp = 1.0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a detached session refuses later waits and calls, and on_event on it does nothing"
      (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"detached-session","targetId":"t"}}|};
      let%lwt () = settle () in
      let detached = Cdp.Target.Session_id.of_string "detached-session" in
      (* the refused calls take no id, so live-session's call is id 1 *)
      check_refused_session ~fake connection ~session:detached ~live_call_id:1);
    Lwt_test_helpers.define_test "work started while a detach fails things is refused" (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session = Cdp.Target.Session_id.of_string "session-s" in
      let detached_from_target = (Cdp.Target.Detached_from_target.event [@alert "-experimental"]) in
      let start_wait_and_call started_session =
        {
          started_wait =
            Cdp_lwt.Connection.next_event connection ~session:started_session Cdp.Page.Load_event_fired.event
            |> Lwt.map ignore;
          started_call = Cdp_lwt.Connection.call connection ~session:started_session enable_security;
        }
      in
      let in_flight_call = Cdp_lwt.Connection.call connection ~session enable_security in
      let in_flight_wait = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
      let started_by_call_failure = ref None in
      let started_by_wait_failure = ref None in
      let started_by_detach_handler = ref None in
      Lwt.on_failure in_flight_call (fun _call_failure -> started_by_call_failure := Some (start_wait_and_call session));
      Lwt.on_failure in_flight_wait (fun _wait_failure -> started_by_wait_failure := Some (start_wait_and_call session));
      let (_unsubscribe_detach : unit -> unit) =
        Cdp_lwt.Connection.on_event connection detached_from_target (fun detach ->
          started_by_detach_handler := Some (start_wait_and_call detach.session_id))
      in
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"session-s","targetId":"t"}}|};
      let%lwt () = settle () in
      expect_session_detached_at_once ~session in_flight_call;
      expect_session_detached_at_once ~session in_flight_wait;
      let expect_refused ~handler_name started_work =
        match started_work with
        | None -> Printf.sprintf "the %s did not run" handler_name |> failwith
        | Some { started_wait; started_call } ->
          expect_session_detached_at_once ~session started_wait;
          expect_session_detached_at_once ~session started_call
      in
      expect_refused ~handler_name:"in-flight call's failure handler" !started_by_call_failure;
      expect_refused ~handler_name:"in-flight wait's failure handler" !started_by_wait_failure;
      expect_refused ~handler_name:"detach handler" !started_by_detach_handler;
      (* only the in-flight call went to Chrome *)
      (match !(fake.sent) with
      | [ in_flight_payload ] ->
        assert (
          Yojson.Basic.from_string in_flight_payload
          = `Assoc [ "id", `Int 1; "method", `String "Security.enable"; "sessionId", `String "session-s" ])
      | _unexpected -> assert false);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a forgotten session refuses later waits and calls, also one the connection never saw"
      (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let forgotten = Cdp.Target.Session_id.of_string "forgotten-session" in
      let never_seen = Cdp.Target.Session_id.of_string "never-seen-session" in
      let count_load_waiters () =
        Cdp_lwt.Connection.For_testing.count_event_waiters connection ~event_name:Cdp.Page.Load_event_fired.event.name
      in
      let count_sessions_with_waiters () = Cdp_lwt.Connection.For_testing.count_sessions_with_waiters connection in
      let count_detached_sessions () = Cdp_lwt.Connection.For_testing.count_detached_sessions connection in
      let in_flight_call = Cdp_lwt.Connection.call connection ~session:forgotten enable_security in
      let in_flight_wait =
        Cdp_lwt.Connection.next_event connection ~session:forgotten Cdp.Page.Load_event_fired.event
      in
      let stopped_handler_runs = ref 0 in
      let (_unsubscribe_stopped_handler : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:forgotten Cdp.Page.Load_event_fired.event (fun _fired ->
          incr stopped_handler_runs)
      in
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 1);
      assert (count_load_waiters () = 2);
      assert (count_sessions_with_waiters () = 1);
      assert (count_detached_sessions () = 0);
      Cdp_lwt.Connection.forget_session connection forgotten;
      expect_session_detached_at_once ~session:forgotten in_flight_wait;
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      assert (count_load_waiters () = 0);
      assert (count_sessions_with_waiters () = 0);
      assert (count_detached_sessions () = 1);
      (* one pause, nothing injected: the in-flight call has failed by the next pause *)
      let%lwt () = settle () in
      expect_session_detached_at_once ~session:forgotten in_flight_call;
      (* the in-flight call took id 1 and refused calls take none, so live-session's calls are 2, then 3 *)
      let%lwt () = check_refused_session ~fake connection ~session:forgotten ~live_call_id:2 in
      assert (!stopped_handler_runs = 0);
      Cdp_lwt.Connection.forget_session connection forgotten;
      assert (count_detached_sessions () = 1);

      Cdp_lwt.Connection.forget_session connection never_seen;
      assert (count_detached_sessions () = 2);
      let%lwt () = check_refused_session ~fake connection ~session:never_seen ~live_call_id:3 in
      Cdp_lwt.Connection.forget_session connection never_seen;
      assert (count_detached_sessions () = 2);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "the connection remembers the last 4,096 closed sessions" (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      (* forgets s1 to s4097 in order, so s1 is the one pushed out *)
      forget_numbered_sessions connection ~prefix:"s" ~count:4_097;
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions connection = 4_096);
      [ "s2"; "s4097" ]
      |> List.iter (fun session_name ->
        let session = Cdp.Target.Session_id.of_string session_name in
        expect_session_detached_at_once ~session
          (Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event);
        expect_session_detached_at_once ~session (Cdp_lwt.Connection.call connection ~session enable_security));
      assert (!(fake.sent) = []);
      let first_session = Cdp.Target.Session_id.of_string "s1" in
      let first_session_wait =
        Cdp_lwt.Connection.next_event connection ~session:first_session Cdp.Page.Load_event_fired.event
      in
      let first_session_call = Cdp_lwt.Connection.call connection ~session:first_session enable_security in
      (* the refused calls took no id, so s1's call is id 1 *)
      (match !(fake.sent) with
      | [ first_session_payload ] ->
        assert (
          Yojson.Basic.from_string first_session_payload
          = `Assoc [ "id", `Int 1; "method", `String "Security.enable"; "sessionId", `String "s1" ])
      | _unexpected -> assert false);
      let%lwt () = settle () in
      assert (first_session_wait |> Lwt.map ignore |> Lwt.state = Lwt.Sleep);
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"s1"}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt (_fired : Cdp.Page.Load_event_fired.params) = first_session_wait in
      let%lwt () = first_session_call in

      (* on a fresh connection, a session that detaches and is then forgotten is remembered once *)
      let fresh_fake = make_fake () in
      let fresh_connection = Cdp_lwt.Connection.create fresh_fake.transport in
      fresh_fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"detached-then-forgotten"}}|};
      let%lwt () = settle () in
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions fresh_connection = 1);
      let detached_then_forgotten = Cdp.Target.Session_id.of_string "detached-then-forgotten" in
      Cdp_lwt.Connection.forget_session fresh_connection detached_then_forgotten;
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions fresh_connection = 1);
      (* 4,095 more forgotten sessions fill the 4,096 places, and detached-then-forgotten is still refused *)
      forget_numbered_sessions fresh_connection ~prefix:"other-" ~count:4_095;
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions fresh_connection = 4_096);
      expect_session_detached_at_once ~session:detached_then_forgotten
        (Cdp_lwt.Connection.next_event fresh_connection ~session:detached_then_forgotten Cdp.Page.Load_event_fired.event);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "on a closed connection, a remembered session fails with Connection_closed" (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let remembered = Cdp.Target.Session_id.of_string "remembered-session" in
      let expect_closed promise =
        assert (promise |> Lwt.map ignore |> Lwt.state = Lwt.Fail Cdp_lwt.Connection.Connection_closed)
      in
      Cdp_lwt.Connection.forget_session connection remembered;
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions connection = 1);
      fake.kill ();
      let%lwt () = settle () in
      expect_closed (Cdp_lwt.Connection.call connection ~session:remembered enable_security);
      expect_closed (Cdp_lwt.Connection.next_event connection ~session:remembered Cdp.Page.Load_event_fired.event);
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions connection = 0);
      Cdp_lwt.Connection.forget_session connection remembered;
      Cdp_lwt.Connection.forget_session connection (Cdp.Target.Session_id.of_string "new-session");
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions connection = 0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "on_event with a session filters to that session until unsubscribed" (fun () ->
      (* on_event ~session sees only its session's events, and only until
       unsubscribed; an unfiltered subscription alongside sees everything *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session_a = Cdp.Target.Session_id.of_string "session-a" in
      let seen_a = ref [] in
      let seen_all = ref [] in
      let unsubscribe_a =
        Cdp_lwt.Connection.on_event connection ~session:session_a Cdp.Page.Load_event_fired.event (fun fired ->
          seen_a := Cdp.Network.Monotonic_time.to_float fired.timestamp :: !seen_a)
      in
      let (_unsubscribe_all : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun fired ->
          seen_all := Cdp.Network.Monotonic_time.to_float fired.timestamp :: !seen_all)
      in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"session-a"}|};
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"session-b"}|};
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":3.0}}|};
      let%lwt () = settle () in
      assert (!seen_a = [ 1.0 ]);
      assert (!seen_all = [ 3.0; 2.0; 1.0 ]);
      unsubscribe_a ();
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":4.0},"sessionId":"session-a"}|};
      let%lwt () = settle () in
      assert (!seen_a = [ 1.0 ]);
      assert (!seen_all = [ 4.0; 3.0; 2.0; 1.0 ]);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a lone low surrogate arrives repaired, not as invalid utf-8" (fun () ->
      (* a lone LOW surrogate parses without error, so only a pre-parse
       repair keeps invalid UTF-8 bytes out of delivered strings *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let awaiting = Cdp_lwt.Connection.call connection get_version in
      fake.inject
        "{\"id\":1,\"result\":{\"protocolVersion\":\"1.3\",\"product\":\"\\udc00\",\"revision\":\"r\",\"userAgent\":\"u\",\"jsVersion\":\"14\"}}";
      let%lwt version = awaiting in
      assert (String.is_valid_utf_8 version.product);
      assert (version.product = "\239\191\189");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "with_connection closes on normal return and on a raising callback" (fun () ->
      (* with_connection closes on both exits: a returned value and a
       raised exception *)
      let fake = make_fake () in
      let seen = ref None in
      let%lwt result =
        Cdp_lwt.Connection.with_connection fake.transport (fun connection ->
          seen := Some connection;
          assert (not (Cdp_lwt.Connection.is_closed connection));
          Lwt.return 42)
      in
      assert (result = 42);
      let%lwt () =
        match !seen with
        | Some connection -> Cdp_lwt.Connection.closed connection
        | None -> assert false
      in
      let fake = make_fake () in
      let seen = ref None in
      let%lwt () =
        try%lwt
          Cdp_lwt.Connection.with_connection fake.transport (fun connection ->
            seen := Some connection;
            Lwt.fail Fake_callback_failure)
        with Fake_callback_failure -> Lwt.return_unit
      in
      let%lwt () =
        match !seen with
        | Some connection -> Cdp_lwt.Connection.closed connection
        | None -> assert false
      in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "an infinite timeout is a clean opt-out of the default" (fun () ->
      (* ~timeout:Float.infinity opts out of the 180s default: no timer is
       armed and the call still completes *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let awaiting = Cdp_lwt.Connection.call connection ~timeout:Float.infinity enable_security in
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = awaiting in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a refused send surfaces as Connection_closed through call, and leaves nothing pending"
      (fun () ->
      (* a transport refusing a send because it closed surfaces through
       call as Connection_closed — the documented failure, not a transport
       internal *)
      let incoming, push_incoming = Lwt_stream.create () in
      let refusing_transport =
        {
          Cdp_lwt.Transport.send = (fun _payload -> Lwt.fail Cdp_lwt.Transport.Closed);
          receive = (fun () -> Lwt_stream.get incoming);
          close =
            (fun () ->
              push_incoming None;
              Lwt.return_unit);
        }
      in
      let connection = Cdp_lwt.Connection.create refusing_transport in
      let%lwt () =
        match%lwt Cdp_lwt.Connection.call connection enable_security with
        | exception Cdp_lwt.Connection.Connection_closed -> Lwt.return_unit
        | exception _other -> assert false
        | () -> assert false
      in
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "on_event on a closed connection is a harmless no-op" (fun () ->
      (* on_event on a closed connection is a silent no-op: no exception,
       a callable no-op unsubscribe, and a handler that can never run *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      fake.kill ();
      let%lwt () = Cdp_lwt.Connection.closed connection in
      let unsubscribe =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> assert false)
      in
      unsubscribe ();
      Lwt.return_unit);
    Lwt_test_helpers.define_test "malformed detach events are dropped, the connection survives" (fun () ->
      (* hostile detach shapes must not kill the loop: params absent, and
       params of a non-object type *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let surviving = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"method":"Target.detachedFromTarget"}|};
      fake.inject {|{"method":"Target.detachedFromTarget","params":"not an object"}|};
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":42}}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = surviving in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a raising event handler is contained; the loop and other subscribers live on"
      (fun () ->
      (* a raising on_event handler must not kill the loop; later events
       still reach other subscribers and calls keep working *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let seen = ref [] in
      let (_unsubscribe_raising : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired ->
          failwith "handler exploded")
      in
      let (_unsubscribe_watching : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun fired ->
          seen := Cdp.Network.Monotonic_time.to_float fired.timestamp :: !seen)
      in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0}}|};
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0}}|};
      let%lwt () = settle () in
      assert (!seen = [ 2.0; 1.0 ]);
      let after_explosions = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = after_explosions in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a broken error fails only its own call, at once; the other call still succeeds"
      (fun () ->
      (* a broken error fails only its own call, at once; ~timeout:1. makes a regression fail fast, not hang *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let broken = Cdp_lwt.Connection.call connection ~timeout:1. get_version in
      let fine = Cdp_lwt.Connection.call connection ~timeout:1. enable_security in
      fake.inject {|{"id":1,"error":{"code":-32000}}|};
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () =
        match%lwt broken with
        | exception Cdp_lwt.Connection.Malformed_reply { id = 1; session = None; reason = _; raw_error = _ } ->
          Lwt.return_unit
        | _version -> failwith "a broken error must fail its call with Malformed_reply"
      in
      let%lwt () = fine in
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "a command with infinity or NaN in it fails at once, unsent, and the connection keeps working" (fun () ->
      (* a command with infinity or NaN in it fails at once, is never sent, and leaves nothing pending *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let expect_refused number =
        let scale =
          { Cdp.Command.name = "Demo.setScale"; params = Some (`Assoc [ "scale", `Float number ]); parse = ignore }
        in
        match%lwt Cdp_lwt.Connection.call connection ~timeout:1. scale with
        | () -> failwith "a command with infinity or NaN in it must fail with Invalid_argument"
        | exception Invalid_argument message ->
          assert (String.starts_with ~prefix:"Cdp_lwt.Connection.call Demo.setScale: " message);
          Lwt.return_unit
      in
      let%lwt () = expect_refused Float.infinity in
      let%lwt () = expect_refused Float.neg_infinity in
      let%lwt () = expect_refused Float.nan in
      assert (!(fake.sent) = []);
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      (* the 3 refused calls used ids 1 to 3 *)
      let survivor = Cdp_lwt.Connection.call connection ~timeout:1. enable_security in
      fake.inject {|{"id":4,"result":{}}|};
      let%lwt () = survivor in
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "a NaN, 0 or negative timeout fails at once and sends nothing; Float.infinity still works" (fun () ->
      (* a timeout that is NaN, 0 or negative fails at once and sends nothing; Float.infinity still waits *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let expect_rejected timeout =
        let rejected =
          match%lwt Cdp_lwt.Connection.call connection ~timeout enable_security with
          | () -> failwith (Printf.sprintf "timeout %g must fail with Invalid_argument" timeout)
          | exception Invalid_argument message ->
            assert (String.starts_with ~prefix:"Cdp_lwt.Connection.call Security.enable: timeout" message);
            Lwt.return_unit
        in
        let hung =
          let%lwt () = Lwt_unix.sleep 2. in
          failwith (Printf.sprintf "timeout %g must fail at once" timeout)
        in
        Lwt.pick [ rejected; hung ]
      in
      let%lwt () = expect_rejected Float.nan in
      let%lwt () = expect_rejected 0. in
      let%lwt () = expect_rejected (-1.) in
      let%lwt () = expect_rejected Float.neg_infinity in
      assert (!(fake.sent) = []);
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      let waiting_forever = Cdp_lwt.Connection.call connection ~timeout:Float.infinity enable_security in
      (* the rejected calls took no id *)
      assert (
        !(fake.sent)
        |> List.map (fun payload -> payload |> Yojson.Basic.from_string |> Yojson.Basic.Util.member "id")
        = [ `Int 1 ]);
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = waiting_forever in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "the timeout covers the send too, and cancels it" (fun () ->
      (* the timeout covers a send that never finishes, not only the wait for the reply *)
      let fake = make_fake () in
      let stuck_send, _never_finished = Lwt.task () in
      let connection =
        Cdp_lwt.Connection.create { fake.transport with Cdp_lwt.Transport.send = (fun _payload -> stuck_send) }
      in
      let timed_call =
        match%lwt Cdp_lwt.Connection.call connection ~timeout:0.05 enable_security with
        | () -> failwith "a call whose send never finishes must time out"
        | exception Cdp_lwt.Connection.Call_timeout "Security.enable" -> Lwt.return_unit
      in
      let%lwt () =
        Lwt.pick
          [
            timed_call;
            (let%lwt () = Lwt_unix.sleep 2. in
             failwith "the timeout did not cover the send");
          ]
      in
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      assert (Lwt.state stuck_send = Lwt.Fail Lwt.Canceled);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a detach while the send still waits fails the call at once" (fun () ->
      (* a detach while the send still waits fails the call at once with Session_detached, not Call_timeout *)
      let fake = make_fake () in
      let stuck_send, _never_finished = Lwt.task () in
      let connection =
        Cdp_lwt.Connection.create { fake.transport with Cdp_lwt.Transport.send = (fun _payload -> stuck_send) }
      in
      let doomed =
        Cdp_lwt.Connection.call connection
          ~session:(Cdp.Target.Session_id.of_string "doomed")
          ~timeout:1. enable_security
      in
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"doomed"}}|};
      let%lwt () = settle () in
      assert (
        Lwt.state (Lwt.map ignore doomed)
        = Lwt.Fail (Cdp_lwt.Connection.Session_detached (Cdp.Target.Session_id.of_string "doomed")));
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a send that fails at once leaves no timer behind" (fun () ->
      (* a send that fails at once disarms the timer instead of leaving it to fire later *)
      let fake = make_fake () in
      let connection =
        Cdp_lwt.Connection.create
          { fake.transport with Cdp_lwt.Transport.send = (fun _payload -> raise Fake_transport_failure) }
      in
      let sleepers_before = Lwt_engine.timer_count () in
      let%lwt () =
        match%lwt Cdp_lwt.Connection.call connection ~timeout:30. enable_security with
        | () -> failwith "a send that raises must fail the call"
        | exception Fake_transport_failure -> Lwt.return_unit
      in
      assert (Lwt_engine.timer_count () = sleepers_before);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a reply does not cancel a send still flushing" (fun () ->
      (* a reply that arrives while sends are still flushing does not cancel them *)
      let fake = make_fake () in
      let flushed, finish_flush = Lwt.task () in
      let connection =
        Cdp_lwt.Connection.create { fake.transport with Cdp_lwt.Transport.send = (fun _payload -> flushed) }
      in
      let first = Cdp_lwt.Connection.call connection ~timeout:1. enable_security in
      let second = Cdp_lwt.Connection.call connection ~timeout:1. enable_security in
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = first in
      assert (Lwt.state flushed = Lwt.Sleep);
      Lwt.wakeup_later finish_flush ();
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = second in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "cancelling a call ends it even when its send cannot be cancelled" (fun () ->
      (* with no timeout, cancelling a call whose send cannot be cancelled still ends the call *)
      let fake = make_fake () in
      let unstoppable_send, _never_finished = Lwt.wait () in
      let connection =
        Cdp_lwt.Connection.create { fake.transport with Cdp_lwt.Transport.send = (fun _payload -> unstoppable_send) }
      in
      let endless = Cdp_lwt.Connection.call connection ~timeout:Float.infinity enable_security in
      Lwt.cancel endless;
      assert (Lwt.state endless = Lwt.Fail Lwt.Canceled);
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a call that times out while queued is never sent, and the next call still goes out"
      (fun () ->
      (* a call that times out while queued behind a slow send is never sent, and the next call still goes out *)
      let fake = make_fake () in
      let send_lock = Lwt_mutex.create () in
      let wire = ref [] in
      let slow_send_done, finish_slow_send = Lwt.wait () in
      let locking_send payload =
        Cdp_lwt.Curl_transport.For_testing.send_whole_frame ~send_lock (fun () ->
          let%lwt () =
            match !wire with
            | [] -> slow_send_done
            | _already_sent -> Lwt.return_unit
          in
          wire := payload :: !wire;
          Lwt.return_unit)
      in
      let connection = Cdp_lwt.Connection.create { fake.transport with Cdp_lwt.Transport.send = locking_send } in
      let slow = Cdp_lwt.Connection.call connection ~timeout:Float.infinity enable_security in
      let%lwt () =
        match%lwt Cdp_lwt.Connection.call connection ~timeout:0.05 get_version with
        | _version -> failwith "a call queued behind a slow send must time out"
        | exception Cdp_lwt.Connection.Call_timeout "Browser.getVersion" -> Lwt.return_unit
      in
      Lwt.wakeup_later finish_slow_send ();
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = slow in
      let next = Cdp_lwt.Connection.call connection ~timeout:1. enable_security in
      fake.inject {|{"id":3,"result":{}}|};
      let%lwt () = next in
      let sent_ids =
        !wire |> List.rev |> List.map (fun payload -> Yojson.Basic.from_string payload |> Yojson.Basic.Util.member "id")
      in
      assert (sent_ids = [ `Int 1; `Int 3 ]);
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "a crashed tab fails its in-flight calls and waits, and every later call on it; on_event on a crashed tab \
       registers nothing; a detach forgets a crashed session" (fun () ->
      (* a crashed tab fails its in-flight calls and waits, and every later call on it; other sessions keep working *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let crashed = Cdp.Target.Session_id.of_string "crashed-session" in
      let healthy = Cdp.Target.Session_id.of_string "healthy-session" in
      let target_crashed = (Cdp.Inspector.Target_crashed.event [@alert "-experimental"]) in
      let expect_crashed promise =
        assert (promise |> Lwt.map ignore |> Lwt.state = Lwt.Fail (Cdp_lwt.Connection.Target_crashed (Some crashed)))
      in
      let in_flight_call = Cdp_lwt.Connection.call connection ~session:crashed enable_security in
      let in_flight_wait = Cdp_lwt.Connection.next_event connection ~session:crashed Cdp.Page.Load_event_fired.event in
      let healthy_call = Cdp_lwt.Connection.call connection ~session:healthy enable_security in
      let call_from_crash_handler = ref None in
      let (_unsubscribe : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:crashed target_crashed (fun _params ->
          call_from_crash_handler := Some (Cdp_lwt.Connection.call connection ~session:crashed enable_security))
      in
      fake.inject {|{"method":"Inspector.targetCrashed","params":{},"sessionId":"crashed-session"}|};
      let%lwt () = settle () in
      expect_crashed in_flight_call;
      expect_crashed in_flight_wait;
      (match !call_from_crash_handler with
      | Some handler_call -> expect_crashed handler_call
      | None -> assert false);
      expect_crashed (Cdp_lwt.Connection.call connection ~session:crashed enable_security);
      expect_crashed (Cdp_lwt.Connection.next_event connection ~session:crashed Cdp.Page.Load_event_fired.event);
      assert (List.length !(fake.sent) = 2);
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = healthy_call in
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);

      (* a subscription on a crashed tab does nothing, like one on a closed connection *)
      let (_unsubscribe : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:crashed target_crashed (fun _params -> ())
      in
      assert (Cdp_lwt.Connection.For_testing.count_event_waiters connection ~event_name:target_crashed.name = 0);

      (* once Chrome reports the crashed tab detached, the connection forgets it *)
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"crashed-session"}}|};
      let%lwt () = settle () in
      (* a later call and wait on it fail with Session_detached, not Target_crashed, and send nothing *)
      let sent_count_before_refused = List.length !(fake.sent) in
      expect_session_detached_at_once ~session:crashed
        (Cdp_lwt.Connection.call connection ~session:crashed enable_security);
      expect_session_detached_at_once ~session:crashed
        (Cdp_lwt.Connection.next_event connection ~session:crashed Cdp.Page.Load_event_fired.event);
      assert (List.length !(fake.sent) = sent_count_before_refused);
      assert (Cdp_lwt.Connection.For_testing.count_crashed_sessions connection = 0);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a reload subscriber's call on the reloaded tab goes out" (fun () ->
      (* a subscriber to the reload hears it with the crash already cleared, so its call on that tab goes out *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let crashed = Cdp.Target.Session_id.of_string "crashed-session" in
      let call_from_reload_handler = ref None in
      let reloaded_after_crash = (Cdp.Inspector.Target_reloaded_after_crash.event [@alert "-experimental"]) in
      let (_unsubscribe : unit -> unit) =
        Cdp_lwt.Connection.on_event connection reloaded_after_crash (fun _params ->
          call_from_reload_handler := Some (Cdp_lwt.Connection.call connection ~session:crashed enable_security))
      in
      fake.inject {|{"method":"Inspector.targetCrashed","params":{},"sessionId":"crashed-session"}|};
      fake.inject {|{"method":"Inspector.targetReloadedAfterCrash","params":{},"sessionId":"crashed-session"}|};
      let%lwt () = settle () in
      let%lwt () = settle () in
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () =
        match !call_from_reload_handler with
        | Some handler_call -> handler_call
        | None -> assert false
      in
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "a crash on a direct page connection fails its calls; a reload after a crash lets calls through again" (fun () ->
      (* a connection made straight to a page: the crash event has no session *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let page_call = Cdp_lwt.Connection.call connection enable_security in
      let (_unsubscribe_page : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> ())
      in
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 1);
      fake.inject {|{"method":"Inspector.targetCrashed","params":{}}|};
      let%lwt () = settle () in
      let expect_page_crashed promise =
        assert (promise |> Lwt.map ignore |> Lwt.state = Lwt.Fail (Cdp_lwt.Connection.Target_crashed None))
      in
      expect_page_crashed page_call;
      expect_page_crashed (Cdp_lwt.Connection.call connection enable_security);
      (* the crash of the page also ends the subscriptions without a session *)
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 0);

      (* a tab reloaded after its crash, e.g. from Chrome's window, takes calls again *)
      fake.inject {|{"method":"Inspector.targetReloadedAfterCrash","params":{}}|};
      let%lwt () = settle () in
      let reloaded_call = Cdp_lwt.Connection.call connection enable_security in
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = reloaded_call in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a Malformed_reply with an infinite number still prints the error message" (fun () ->
      let malformed =
        {
          Cdp.Envelope.id = 1;
          session = None;
          reason = "the error needs a whole-number code and a string message";
          raw_error = `Assoc [ "message", `String "boom"; "data", `Float infinity ];
        }
      in
      assert (
        String.equal
          (Printexc.to_string (Cdp_lwt.Connection.Malformed_reply malformed))
          {|Cdp_lwt.Connection.Malformed_reply: call 1: the error needs a whole-number code and a string message: {"message":"boom","data":"inf"}|});
      Lwt.return_unit);
    Lwt_test_helpers.define_test "an event costs the same with 1 and 1,000 subscribed sessions" (fun () ->
      check_cost_growth ~item:"an event" ~small_session_count:1 ~large_session_count:1_000 measure_event_time);
    Lwt_test_helpers.define_test "a detach costs the same with 100 and 1,000 sessions" (fun () ->
      check_cost_growth ~item:"a detach" ~small_session_count:100 ~large_session_count:1_000 measure_detach_time);
    Lwt_test_helpers.define_test "on_event handlers run in the order they subscribed, with or without a session"
      (fun () ->
      (* A and C listen on session-s, B on every session, so one event for session-s reaches all three *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session = Cdp.Target.Session_id.of_string "session-s" in
      let run_order = ref [] in
      let record_run handler_name _fired = run_order := handler_name :: !run_order in
      (* fails unless the handlers ran in [expected] order since the last check, e.g. "expected A, B, C, got C, B, A" *)
      let check_run_order ~expected =
        let seen_order = List.rev !run_order in
        run_order := [];
        match List.equal String.equal seen_order expected with
        | true -> ()
        | false ->
          Printf.sprintf "expected %s, got %s" (String.concat ", " expected) (String.concat ", " seen_order) |> failwith
      in
      let (_unsubscribe_a : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (record_run "A")
      in
      let (_unsubscribe_b : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (record_run "B")
      in
      let (_unsubscribe_c : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (record_run "C")
      in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"session-s"}|};
      let%lwt () = settle () in
      check_run_order ~expected:[ "A"; "B"; "C" ];
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"session-s"}|};
      let%lwt () = settle () in
      check_run_order ~expected:[ "A"; "B"; "C" ];
      (* D listens on every session too, so an event without a session reaches B, then D *)
      let (_unsubscribe_d : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (record_run "D")
      in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":3.0}}|};
      let%lwt () = settle () in
      check_run_order ~expected:[ "B"; "D" ];
      Lwt.return_unit);
    Lwt_test_helpers.define_test "unsubscribing or subscribing during delivery leaves the current event alone"
      (fun () ->
      (* first both handlers on every session, then the older one on session-s and both events sent to session-s *)
      let%lwt () = check_handler_changes_during_delivery ~older_session:None ~newer_session:None ~event_session:None in
      let session = Some (Cdp.Target.Session_id.of_string "session-s") in
      check_handler_changes_during_delivery ~older_session:session ~newer_session:None ~event_session:session);
    Lwt_test_helpers.define_test "a session whose last waiter goes leaves no table behind" (fun () ->
      (* a session's last waiter goes by an unsubscribe, a delivered or cancelled next_event, a detach or a forget *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let count_sessions () = Cdp_lwt.Connection.For_testing.count_sessions_with_waiters connection in
      (* a handler without a session stays for the whole case, so the count starts at 1 *)
      let (_unsubscribe_everywhere : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event ignore
      in
      let sessions_before = count_sessions () in
      assert (sessions_before = 1);

      (* a session with handlers on two events keeps its table until the second one unsubscribes *)
      let unsubscribed = Cdp.Target.Session_id.of_string "unsubscribed-session" in
      let unsubscribe_load =
        Cdp_lwt.Connection.on_event connection ~session:unsubscribed Cdp.Page.Load_event_fired.event ignore
      in
      let unsubscribe_frame =
        Cdp_lwt.Connection.on_event connection ~session:unsubscribed Cdp.Page.Frame_detached.event ignore
      in
      assert (count_sessions () = sessions_before + 1);
      unsubscribe_load ();
      assert (count_sessions () = sessions_before + 1);
      unsubscribe_frame ();
      assert (count_sessions () = sessions_before);
      unsubscribe_frame ();
      assert (count_sessions () = sessions_before);

      let delivered = Cdp.Target.Session_id.of_string "delivered-session" in
      let delivered_wait =
        Cdp_lwt.Connection.next_event connection ~session:delivered Cdp.Page.Load_event_fired.event
      in
      assert (count_sessions () = sessions_before + 1);
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"delivered-session"}|};
      let%lwt (_fired : Cdp.Page.Load_event_fired.params) = delivered_wait in
      assert (count_sessions () = sessions_before);

      let cancelled = Cdp.Target.Session_id.of_string "cancelled-session" in
      let cancelled_wait =
        Cdp_lwt.Connection.next_event connection ~session:cancelled Cdp.Page.Load_event_fired.event
      in
      assert (count_sessions () = sessions_before + 1);
      Lwt.cancel cancelled_wait;
      assert (count_sessions () = sessions_before);

      (* a detach takes the whole table; the handler's unsubscribe afterwards changes nothing *)
      let detached = Cdp.Target.Session_id.of_string "detached-session" in
      let unsubscribe_detached =
        Cdp_lwt.Connection.on_event connection ~session:detached Cdp.Page.Load_event_fired.event ignore
      in
      let detached_wait = Cdp_lwt.Connection.next_event connection ~session:detached Cdp.Page.Frame_detached.event in
      assert (count_sessions () = sessions_before + 1);
      fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"detached-session"}}|};
      let%lwt () = settle () in
      assert (count_sessions () = sessions_before);
      assert (Lwt.state (Lwt.map ignore detached_wait) = Lwt.Fail (Cdp_lwt.Connection.Session_detached detached));
      unsubscribe_detached ();
      assert (count_sessions () = sessions_before);

      (* forget_session takes the whole table too, with no message from Chrome *)
      let forgotten = Cdp.Target.Session_id.of_string "forgotten-session" in
      let unsubscribe_forgotten =
        Cdp_lwt.Connection.on_event connection ~session:forgotten Cdp.Page.Load_event_fired.event ignore
      in
      let forgotten_wait = Cdp_lwt.Connection.next_event connection ~session:forgotten Cdp.Page.Frame_detached.event in
      assert (count_sessions () = sessions_before + 1);
      Cdp_lwt.Connection.forget_session connection forgotten;
      assert (count_sessions () = sessions_before);
      assert (Lwt.state (Lwt.map ignore forgotten_wait) = Lwt.Fail (Cdp_lwt.Connection.Session_detached forgotten));
      unsubscribe_forgotten ();
      assert (count_sessions () = sessions_before);
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 1);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a next_event wait gets its event even when a handler cancels it during that delivery"
      (fun () ->
      let%lwt () = check_wait_cancelled_during_delivery ~handler_registered_first:true in
      check_wait_cancelled_during_delivery ~handler_registered_first:false);
    Lwt_test_helpers.define_test
      "forget_session fails one session's calls and waits and drops its handlers, and sends nothing" (fun () ->
      (* session-a and session-b each have a handler, a wait and a call; only session-a is forgotten *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session_a = Cdp.Target.Session_id.of_string "session-a" in
      let session_b = Cdp.Target.Session_id.of_string "session-b" in
      let handler_runs_a = ref 0 in
      let handler_runs_b = ref 0 in
      let (_unsubscribe_a : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:session_a Cdp.Page.Load_event_fired.event (fun _fired ->
          incr handler_runs_a)
      in
      let (_unsubscribe_b : unit -> unit) =
        Cdp_lwt.Connection.on_event connection ~session:session_b Cdp.Page.Load_event_fired.event (fun _fired ->
          incr handler_runs_b)
      in
      let wait_a = Cdp_lwt.Connection.next_event connection ~session:session_a Cdp.Page.Load_event_fired.event in
      let wait_b = Cdp_lwt.Connection.next_event connection ~session:session_b Cdp.Page.Load_event_fired.event in
      let call_a = Cdp_lwt.Connection.call connection ~session:session_a enable_security in
      let call_b = Cdp_lwt.Connection.call connection ~session:session_b enable_security in
      let sent_before = !(fake.sent) in
      assert (List.length sent_before = 2);
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 4);
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 2);
      Cdp_lwt.Connection.forget_session connection session_a;
      assert (Lwt.state (Lwt.map ignore wait_a) = Lwt.Fail (Cdp_lwt.Connection.Session_detached session_a));
      assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 2);
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 1);
      (* one pause, nothing injected: the call has failed by the next pause *)
      let%lwt () = settle () in
      assert (Lwt.state call_a = Lwt.Fail (Cdp_lwt.Connection.Session_detached session_a));
      assert (Lwt.state (Lwt.map ignore wait_b) = Lwt.Sleep);
      assert (Lwt.state call_b = Lwt.Sleep);
      (* session-b's event comes second, so when its wait ends the event for session-a was handled *)
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"session-a"}|};
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"session-b"}|};
      let%lwt { Cdp.Page.Load_event_fired.timestamp } = wait_b in
      assert (Cdp.Network.Monotonic_time.to_float timestamp = 2.0);
      assert (!handler_runs_a = 0);
      assert (!handler_runs_b = 1);
      fake.inject {|{"id":2,"result":{}}|};
      let%lwt () = call_b in
      assert (Cdp_lwt.Connection.For_testing.count_pending_calls connection = 0);
      assert (!(fake.sent) = sent_before);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "forget_session twice, on an unknown session, and on a crashed session" (fun () ->
      (* kept-session's wait and call show that the extra forgets fail nothing *)
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let kept = Cdp.Target.Session_id.of_string "kept-session" in
      let kept_wait = Cdp_lwt.Connection.next_event connection ~session:kept Cdp.Page.Load_event_fired.event in
      let kept_call = Cdp_lwt.Connection.call connection ~session:kept enable_security in
      let forgotten = Cdp.Target.Session_id.of_string "forgotten-session" in
      let forgotten_wait =
        Cdp_lwt.Connection.next_event connection ~session:forgotten Cdp.Page.Load_event_fired.event
      in
      Cdp_lwt.Connection.forget_session connection forgotten;
      assert (Lwt.state (Lwt.map ignore forgotten_wait) = Lwt.Fail (Cdp_lwt.Connection.Session_detached forgotten));
      let contents_after_forget = collect_connection_contents ~fake connection in
      assert (contents_after_forget.pending_calls = 1);
      assert (contents_after_forget.event_waiters = 1);
      assert (contents_after_forget.sessions_with_waiters = 1);
      assert (contents_after_forget.crashed_sessions = 0);
      Cdp_lwt.Connection.forget_session connection forgotten;
      assert (collect_connection_contents ~fake connection = contents_after_forget);
      let detached_before_unknown_forget = Cdp_lwt.Connection.For_testing.count_detached_sessions connection in
      Cdp_lwt.Connection.forget_session connection (Cdp.Target.Session_id.of_string "unknown-session");
      assert (collect_connection_contents ~fake connection = contents_after_forget);
      assert (Cdp_lwt.Connection.For_testing.count_detached_sessions connection = detached_before_unknown_forget + 1);
      assert (Lwt.state (Lwt.map ignore kept_wait) = Lwt.Sleep);
      assert (Lwt.state kept_call = Lwt.Sleep);

      (* a crash mark refuses calls on its session; forget_session clears it, and calls fail with Session_detached *)
      let crashed = Cdp.Target.Session_id.of_string "crashed-session" in
      fake.inject {|{"method":"Inspector.targetCrashed","params":{},"sessionId":"crashed-session"}|};
      let%lwt () = settle () in
      assert (Cdp_lwt.Connection.For_testing.count_crashed_sessions connection = 1);
      assert (
        Lwt.state (Cdp_lwt.Connection.call connection ~session:crashed enable_security)
        = Lwt.Fail (Cdp_lwt.Connection.Target_crashed (Some crashed)));
      Cdp_lwt.Connection.forget_session connection crashed;
      assert (Cdp_lwt.Connection.For_testing.count_crashed_sessions connection = 0);
      expect_session_detached_at_once ~session:crashed
        (Cdp_lwt.Connection.call connection ~session:crashed enable_security);
      assert (List.length !(fake.sent) = List.length contents_after_forget.sent_payloads);
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"kept-session"}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt (_fired : Cdp.Page.Load_event_fired.params) = kept_wait in
      let%lwt () = kept_call in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "an old unsubscribe after a detach or a forget leaves the session's new handler alone"
      (fun () ->
      let fake = make_fake () in
      let connection = Cdp_lwt.Connection.create fake.transport in
      let session = Cdp.Target.Session_id.of_string "session-s" in
      (* session-s gets a handler, [drop_session] drops it, a new handler comes, then the old one unsubscribes *)
      let check_old_unsubscribe_after_drop ~other_session_prefix ~drop_session =
        let old_handler_runs = ref 0 in
        let new_handler_runs = ref 0 in
        let unsubscribe_old_handler =
          Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (fun _fired ->
            incr old_handler_runs)
        in
        let%lwt () = drop_session () in
        (* forgets 4,096 sessions named "<other_session_prefix>-N", which pushes session-s out of the remembered ones *)
        forget_numbered_sessions connection ~prefix:(other_session_prefix ^ "-") ~count:4_096;
        let unsubscribe_new_handler =
          Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (fun _fired ->
            incr new_handler_runs)
        in
        unsubscribe_old_handler ();
        fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"session-s"}|};
        let%lwt () = settle () in
        assert (!new_handler_runs = 1);
        assert (!old_handler_runs = 0);
        assert (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection = 1);
        unsubscribe_new_handler ();
        Lwt.return_unit
      in
      let%lwt () =
        check_old_unsubscribe_after_drop ~other_session_prefix:"after-detach" ~drop_session:(fun () ->
          fake.inject {|{"method":"Target.detachedFromTarget","params":{"sessionId":"session-s"}}|};
          settle ())
      in
      check_old_unsubscribe_after_drop ~other_session_prefix:"after-forget" ~drop_session:(fun () ->
        Cdp_lwt.Connection.forget_session connection session;
        Lwt.return_unit));
  ]

(* the reason Cdp.Envelope.parse_string gives for [raw], e.g. "cdp: message is not JSON: ..." *)
let get_parse_error raw =
  match Cdp.Envelope.parse_string raw with
  | Error reason -> reason
  | Ok (_message : Cdp.Envelope.incoming) -> Alcotest.fail ("Cdp.Envelope.parse_string read " ^ raw)

module Recorded_drops = struct
  (* the values a connection gave its on_dropped, e.g. two Handler_raised for scenario 1 *)
  type t = { drops_newest_first : Cdp_lwt.Connection.dropped list ref }

  let create () = { drops_newest_first = ref [] }

  (* the on_dropped to pass to create or with_connection *)
  let record_drop recorded dropped = recorded.drops_newest_first := dropped :: !(recorded.drops_newest_first)

  (* the recorded values, oldest first *)
  let get_drops recorded = List.rev !(recorded.drops_newest_first)
end

module Recorded_async_exceptions = struct
  (* the exceptions that reached Lwt.async_exception_hook while a scenario ran *)
  type t = { exceptions_newest_first : exn list ref }

  (* runs [scenario] with Lwt.async_exception_hook recording into a fresh t, then restores the old hook,
     also when [scenario] fails *)
  let record scenario =
    let recorded = { exceptions_newest_first = ref [] } in
    let old_hook = !Lwt.async_exception_hook in
    Lwt.finalize
      (fun () ->
        (Lwt.async_exception_hook :=
           fun async_exception ->
             recorded.exceptions_newest_first := async_exception :: !(recorded.exceptions_newest_first));
        scenario recorded)
      (fun () ->
        Lwt.async_exception_hook := old_hook;
        Lwt.return_unit)

  (* the recorded exceptions, oldest first, e.g. [Exit; Exit] for scenario 8 *)
  let get_exceptions recorded = List.rev !(recorded.exceptions_newest_first)
end

module Captured_stderr = struct
  (* what descriptor 2 got while a scenario ran, e.g. the three lines of scenario 6 *)
  type t = { lines : string list }

  let read_lines file_name =
    In_channel.with_open_bin file_name (fun channel ->
      let rec read_next_line lines_newest_first =
        match In_channel.input_line channel with
        | None -> List.rev lines_newest_first
        | Some line -> read_next_line (line :: lines_newest_first)
      in
      read_next_line [])

  (* runs [scenario] with descriptor 2 sent to a temporary file, then returns the file's lines; flushes stderr before
     it moves descriptor 2 and after it puts it back, never in between, so a line the printer did not flush itself is
     missing from t; restores descriptor 2 and removes the file also when [scenario] fails *)
  let capture scenario =
    let file_name = Filename.temp_file "cdp_lwt_stderr" ".txt" in
    Lwt.finalize
      (fun () ->
        flush stderr;
        let saved_stderr = Unix.dup Unix.stderr in
        let%lwt () =
          Lwt.finalize
            (fun () ->
              let file_descriptor = Unix.openfile file_name [ Unix.O_WRONLY ] 0 in
              Unix.dup2 file_descriptor Unix.stderr;
              Unix.close file_descriptor;
              scenario ())
            (fun () ->
              Unix.dup2 saved_stderr Unix.stderr;
              Unix.close saved_stderr;
              flush stderr;
              Lwt.return_unit)
        in
        Lwt.return { lines = read_lines file_name })
      (fun () ->
        Sys.remove file_name;
        Lwt.return_unit)
end

module Refusing_stderr = struct
  (* runs [scenario] with descriptor 2 pointed at an unconnected UDP socket, so every write fails with Sys_error and
     keeps its bytes in stderr's buffer, then restores descriptor 2 and flushes what the failed write left, also when
     [scenario] fails; no type t, it keeps nothing the test reads *)
  let run_scenario scenario =
    flush stderr;
    let saved_stderr = Unix.dup Unix.stderr in
    let socket = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Lwt.finalize
      (fun () ->
        Unix.dup2 socket Unix.stderr;
        scenario ())
      (fun () ->
        Unix.dup2 saved_stderr Unix.stderr;
        Unix.close saved_stderr;
        Unix.close socket;
        flush stderr;
        Lwt.return_unit)
end

(* fails the case with the line of each drop, e.g. "expected 2 Handler_raised, got: ..." *)
let fail_with_drops ~expected drops =
  drops
  |> List.map Cdp_lwt.Connection.dropped_to_string
  |> String.concat "\n"
  |> Printf.sprintf "expected %s, got:\n%s" expected
  |> Alcotest.fail

(* checks that a drop came on session 8E2C5D1A *)
let check_session session =
  Alcotest.(check (option string)) "session" (Some "8E2C5D1A") (Option.map Cdp.Target.Session_id.to_string session)

(* checks one Handler_raised of a Page.loadEventFired handler that raised Not_found on session 8E2C5D1A *)
let check_handler_raised dropped =
  match dropped with
  | Cdp_lwt.Connection.Event_not_parsed _ | Message_not_read _ | Message_not_handled _ ->
    fail_with_drops ~expected:"Handler_raised" [ dropped ]
  | Handler_raised { event_name; session; exn; backtrace = _ } ->
    Alcotest.(check string) "event name" "Page.loadEventFired" event_name;
    check_session session;
    Alcotest.(check string) "exception" "Not_found" (Printexc.to_string exn)

(* the exception Page.loadEventFired's parse raises on [params], e.g. on {"timestamp":"soon"} *)
let get_load_event_parse_failure params =
  match Cdp.Page.Load_event_fired.event.Cdp.Event.parse params with
  | exception parse_failure -> parse_failure
  | (_fired : Cdp.Page.Load_event_fired.params) -> Alcotest.fail (Yojson.Basic.to_string params ^ " parsed")

(* checks one Event_not_parsed of Page.loadEventFired on session 8E2C5D1A, e.g. for {"timestamp":"soon"} *)
let check_load_event_not_parsed ~params_text dropped =
  let expected_failure = params_text |> Yojson.Basic.from_string |> get_load_event_parse_failure in
  match dropped with
  | Cdp_lwt.Connection.Handler_raised _ | Message_not_read _ | Message_not_handled _ ->
    fail_with_drops ~expected:"Event_not_parsed" [ dropped ]
  | Event_not_parsed { event_name; session; params; exn } ->
    Alcotest.(check string) "event name" "Page.loadEventFired" event_name;
    check_session session;
    Alcotest.(check string) "params" params_text (Yojson.Basic.to_string params);
    Alcotest.(check string) "exception" (Printexc.to_string expected_failure) (Printexc.to_string exn)

let check_message_not_read ~reason ~message dropped =
  match dropped with
  | Cdp_lwt.Connection.Handler_raised _ | Event_not_parsed _ | Message_not_handled _ ->
    fail_with_drops ~expected:"Message_not_read" [ dropped ]
  | Message_not_read { reason = dropped_reason; message = dropped_message } ->
    Alcotest.(check string) "reason" reason dropped_reason;
    Alcotest.(check string) "message" message dropped_message

(* scenario 6's input on a connection from [create_connection], then a call that must get its reply *)
let run_drops_of_each_kind ~(create_connection : Cdp_lwt.Transport.t -> Cdp_lwt.Connection.t) =
  let fake = make_fake () in
  let connection = create_connection fake.transport in
  let (_unsubscribe_load : unit -> unit) =
    Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> raise Not_found)
  in
  let (_unsubscribe_dom_content : unit -> unit) =
    Cdp_lwt.Connection.on_event connection Cdp.Page.Dom_content_event_fired.event (fun _fired -> raise Not_found)
  in
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"8E2C5D1A"}|};
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0}}|};
  fake.inject {|{"method":"Page.domContentEventFired","params":{"timestamp":3.0},"sessionId":"8E2C5D1A"}|};
  fake.inject "this is not even json";
  fake.inject "this is not even json";
  let%lwt () = settle () in
  let after_drops = Cdp_lwt.Connection.call connection enable_security in
  fake.inject {|{"id":1,"result":{}}|};
  after_drops

(* a raising and a counting Page.loadEventFired handler, two events on 8E2C5D1A, a call; the counting handler's runs *)
let run_raising_and_counting_handlers ~(fake : fake) connection =
  let counting_handler_runs = ref 0 in
  let (_unsubscribe_raising : unit -> unit) =
    Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> raise Not_found)
  in
  let (_unsubscribe_counting : unit -> unit) =
    Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> incr counting_handler_runs)
  in
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"8E2C5D1A"}|};
  fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"8E2C5D1A"}|};
  let%lwt () = settle () in
  let after_drops = Cdp_lwt.Connection.call connection enable_security in
  fake.inject {|{"id":1,"result":{}}|};
  let%lwt () = after_drops in
  Lwt.return !counting_handler_runs

(* checks that there are exactly two drops and runs [check_drop] on each *)
let check_two_drops ~expected check_drop drops =
  match drops with
  | [ first_drop; second_drop ] ->
    check_drop first_drop;
    check_drop second_drop
  | other_drops -> fail_with_drops ~expected other_drops

(* fails the case with the exceptions, e.g. "expected [Exit; Exit] in Lwt.async_exception_hook, got [Not_found]" *)
let fail_with_async_exceptions ~expected async_exceptions =
  async_exceptions
  |> List.map Printexc.to_string
  |> String.concat "; "
  |> Printf.sprintf "expected %s in Lwt.async_exception_hook, got [%s]" expected
  |> Alcotest.fail

let dropped_tests =
  [
    Lwt_test_helpers.define_test
      "a raising handler is reported with its event and session, and the next handler still runs" (fun () ->
      let fake = make_fake () in
      let recorded = Recorded_drops.create () in
      let connection = Cdp_lwt.Connection.create ~on_dropped:(Recorded_drops.record_drop recorded) fake.transport in
      let%lwt counting_handler_runs = run_raising_and_counting_handlers ~fake connection in
      recorded |> Recorded_drops.get_drops |> check_two_drops ~expected:"2 Handler_raised" check_handler_raised;
      Alcotest.(check int) "runs of the counting handler" 2 counting_handler_runs;
      Alcotest.(check int)
        "handlers still subscribed" 2
        (Cdp_lwt.Connection.For_testing.count_event_waiters connection ~event_name:"Page.loadEventFired");
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "params that do not parse are reported once per handler, and not when no handler wants the event" (fun () ->
      let fake = make_fake () in
      let recorded = Recorded_drops.create () in
      let connection = Cdp_lwt.Connection.create ~on_dropped:(Recorded_drops.record_drop recorded) fake.transport in
      let first_handler_runs = ref 0 in
      let second_handler_runs = ref 0 in
      let (_unsubscribe_first : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> incr first_handler_runs)
      in
      let (_unsubscribe_second : unit -> unit) =
        Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> incr second_handler_runs)
      in
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":"soon"},"sessionId":"8E2C5D1A"}|};
      fake.inject {|{"method":"Page.domContentEventFired","params":{"timestamp":"soon"},"sessionId":"8E2C5D1A"}|};
      let%lwt () = settle () in
      recorded
      |> Recorded_drops.get_drops
      |> check_two_drops ~expected:"2 Event_not_parsed"
           (check_load_event_not_parsed ~params_text:{|{"timestamp":"soon"}|});
      Alcotest.(check int) "runs of the first handler" 0 !first_handler_runs;
      Alcotest.(check int) "runs of the second handler" 0 !second_handler_runs;
      fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":2.0},"sessionId":"8E2C5D1A"}|};
      let%lwt () = settle () in
      Alcotest.(check int) "runs of the first handler after a good event" 1 !first_handler_runs;
      Alcotest.(check int) "runs of the second handler after a good event" 1 !second_handler_runs;
      Alcotest.(check int) "drops after a good event" 2 (recorded |> Recorded_drops.get_drops |> List.length);
      Lwt.return_unit);
    Lwt_test_helpers.define_test
      "a message that is not CDP is reported with the parser's reason, and the call still gets its reply" (fun () ->
      let fake = make_fake () in
      let recorded = Recorded_drops.create () in
      let connection = Cdp_lwt.Connection.create ~on_dropped:(Recorded_drops.record_drop recorded) fake.transport in
      let in_flight = Cdp_lwt.Connection.call connection enable_security in
      fake.inject "this is not even json";
      fake.inject {|{"neither":"response","nor":"event"}|};
      fake.inject {|{"id":1,"result":{}}|};
      let%lwt () = in_flight in
      (match Recorded_drops.get_drops recorded with
      | [ not_json_drop; not_cdp_drop ] ->
        check_message_not_read
          ~reason:"cdp: message is not JSON: Line 1, bytes 0-21:\nInvalid token 'this is not even json'"
          ~message:"this is not even json" not_json_drop;
        check_message_not_read
          ~reason:{|cdp: message is not a valid response or event: {"neither":"response","nor":"event"}|}
          ~message:{|{"neither":"response","nor":"event"}|} not_cdp_drop
      | drops -> fail_with_drops ~expected:"2 Message_not_read" drops);
      Lwt.return_unit);
    Alcotest_lwt.test_case_sync "dropped_to_string gives one fixed line per kind" `Quick (fun () ->
      let session = Some (Cdp.Target.Session_id.of_string "8E2C5D1A") in
      let backtrace = Printexc.get_callstack 0 in
      let unparsed_params = Yojson.Basic.from_string {|{"timestamp":"soon"}|} in
      let parse_failure = get_load_event_parse_failure unparsed_params in
      let not_json = "this is not even json" in
      let not_cdp = {|{"neither":"response","nor":"event"}|} in
      let check_line label expected dropped =
        Alcotest.(check string) label expected (Cdp_lwt.Connection.dropped_to_string dropped)
      in
      check_line "Handler_raised"
        "Cdp_lwt.Connection: an on_event handler of Page.loadEventFired on session 8E2C5D1A raised Not_found"
        (Cdp_lwt.Connection.Handler_raised { event_name = "Page.loadEventFired"; session; exn = Not_found; backtrace });
      check_line "Event_not_parsed"
        {expected|Cdp_lwt.Connection: Page.loadEventFired on session 8E2C5D1A did not parse for an on_event handler: Jsonkit.Of_json_error(Json_error {|expected float but got string: "soon"|})|expected}
        (Cdp_lwt.Connection.Event_not_parsed
           { event_name = "Page.loadEventFired"; session; params = unparsed_params; exn = parse_failure });
      check_line "Message_not_read, not JSON"
        {|Cdp_lwt.Connection: dropped a message: cdp: message is not JSON: Line 1, bytes 0-21:\nInvalid token 'this is not even json'; message: this is not even json|}
        (Cdp_lwt.Connection.Message_not_read { reason = get_parse_error not_json; message = not_json });
      check_line "Message_not_read, neither a reply nor an event"
        {|Cdp_lwt.Connection: dropped a message: cdp: message is not a valid response or event: {"neither":"response","nor":"event"}; message: {"neither":"response","nor":"event"}|}
        (Cdp_lwt.Connection.Message_not_read { reason = get_parse_error not_cdp; message = not_cdp });
      check_line "Message_not_handled"
        {|Cdp_lwt.Connection: handling a message raised Not_found; message: {"method":"Page.loadEventFired","params":{"timestamp":1.0}}|}
        (Cdp_lwt.Connection.Message_not_handled
           { exn = Not_found; backtrace; message = {|{"method":"Page.loadEventFired","params":{"timestamp":1.0}}|} });
      check_line "Handler_raised without a session"
        "Cdp_lwt.Connection: an on_event handler of Page.loadEventFired raised Not_found"
        (Cdp_lwt.Connection.Handler_raised
           { event_name = "Page.loadEventFired"; session = None; exn = Not_found; backtrace }));
    Alcotest_lwt.test_case_sync
      "dropped_to_string cuts each part to 200 bytes and escapes control characters, C1 ones too" `Quick (fun () ->
      (* ESC, then U+009B in UTF-8, then 297 letters: 300 bytes *)
      let message = "\x1b\xc2\x9b" ^ String.make 297 'a' in
      Alcotest.(check string)
        "an ESC and a C1 character are escaped, and the message is cut to 200 bytes"
        ({|Cdp_lwt.Connection: dropped a message: cdp: test; message: \x1b\xc2\x9b|}
        ^ String.make 197 'a'
        ^ "... (300 bytes)")
        (Cdp_lwt.Connection.dropped_to_string (Cdp_lwt.Connection.Message_not_read { reason = "cdp: test"; message }));
      Alcotest.(check string)
        "newline, return, tab, NUL and DEL are escaped, é and £ stay"
        {|Cdp_lwt.Connection: dropped a message: cdp: a\nb\rc\td\x00e\x7f; message: café £5|}
        (Cdp_lwt.Connection.dropped_to_string
           (Cdp_lwt.Connection.Message_not_read { reason = "cdp: a\nb\rc\td\x00e\x7f"; message = "café £5" })));
    Lwt_test_helpers.define_test
      "without a hook, stderr gets the first drop of each kind and event name, once per connection" (fun () ->
      let%lwt { Captured_stderr.lines } =
        Captured_stderr.capture (fun () ->
          let%lwt () = run_drops_of_each_kind ~create_connection:Cdp_lwt.Connection.create in
          run_drops_of_each_kind ~create_connection:Cdp_lwt.Connection.create)
      in
      let lines_of_one_connection =
        [
          "Cdp_lwt.Connection: an on_event handler of Page.loadEventFired on session 8E2C5D1A raised Not_found; later \
           drops like this one on this connection are not printed";
          "Cdp_lwt.Connection: an on_event handler of Page.domContentEventFired on session 8E2C5D1A raised Not_found; \
           later drops like this one on this connection are not printed";
          {|Cdp_lwt.Connection: dropped a message: cdp: message is not JSON: Line 1, bytes 0-21:\nInvalid token 'this is not even json'; message: this is not even json; later drops like this one on this connection are not printed|};
        ]
      in
      Alcotest.(check (list string))
        "stderr of two connections"
        (lines_of_one_connection @ lines_of_one_connection)
        lines;
      Lwt.return_unit);
    Lwt_test_helpers.define_test "without a hook, a failed write to stderr is ignored" (fun () ->
      Recorded_async_exceptions.record (fun recorded_exceptions ->
        let%lwt is_own_flush_refused =
          Refusing_stderr.run_scenario (fun () ->
            let fake = make_fake () in
            let connection = Cdp_lwt.Connection.create fake.transport in
            let (_unsubscribe_raising : unit -> unit) =
              Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> raise Not_found)
            in
            fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"8E2C5D1A"}|};
            let%lwt () = settle () in
            let after_drop = Cdp_lwt.Connection.call connection enable_security in
            fake.inject {|{"id":1,"result":{}}|};
            let%lwt () = after_drop in
            (* fails only while the printer's line is still in stderr's buffer *)
            match flush stderr with
            | () -> Lwt.return false
            | exception Sys_error _refused_write -> Lwt.return true)
        in
        Alcotest.(check bool) "flush stderr on the socket raised Sys_error" true is_own_flush_refused;
        (match Recorded_async_exceptions.get_exceptions recorded_exceptions with
        | [] -> ()
        | async_exceptions -> fail_with_async_exceptions ~expected:"nothing" async_exceptions);
        Lwt.return_unit));
    (* with Lwt's default Lwt.async_exception_hook, this input ends the program *)
    Lwt_test_helpers.define_test "a hook that raises goes to Lwt.async_exception_hook, once per drop" (fun () ->
      Recorded_async_exceptions.record (fun recorded_exceptions ->
        let fake = make_fake () in
        let recorded_drops = Recorded_drops.create () in
        let record_drop_then_raise dropped =
          Recorded_drops.record_drop recorded_drops dropped;
          raise Exit
        in
        let connection = Cdp_lwt.Connection.create ~on_dropped:record_drop_then_raise fake.transport in
        let%lwt counting_handler_runs = run_raising_and_counting_handlers ~fake connection in
        (match Recorded_async_exceptions.get_exceptions recorded_exceptions with
        | [ Exit; Exit ] -> ()
        | async_exceptions -> fail_with_async_exceptions ~expected:"[Exit; Exit]" async_exceptions);
        recorded_drops |> Recorded_drops.get_drops |> check_two_drops ~expected:"2 Handler_raised" check_handler_raised;
        Alcotest.(check int) "runs of the counting handler" 2 counting_handler_runs;
        Lwt.return_unit));
    Lwt_test_helpers.define_test "with_connection passes on_dropped on" (fun () ->
      let fake = make_fake () in
      let recorded = Recorded_drops.create () in
      let%lwt () =
        Cdp_lwt.Connection.with_connection ~on_dropped:(Recorded_drops.record_drop recorded) fake.transport
          (fun connection ->
          let (_unsubscribe_raising : unit -> unit) =
            Cdp_lwt.Connection.on_event connection Cdp.Page.Load_event_fired.event (fun _fired -> raise Not_found)
          in
          let after_drop = Cdp_lwt.Connection.call connection enable_security in
          fake.inject {|{"method":"Page.loadEventFired","params":{"timestamp":1.0},"sessionId":"8E2C5D1A"}|};
          fake.inject {|{"id":1,"result":{}}|};
          after_drop)
      in
      (match Recorded_drops.get_drops recorded with
      | [ only_drop ] -> check_handler_raised only_drop
      | drops -> fail_with_drops ~expected:"1 Handler_raised" drops);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "on_dropped:ignore keeps stderr empty" (fun () ->
      let%lwt { Captured_stderr.lines } =
        Captured_stderr.capture (fun () ->
          run_drops_of_each_kind ~create_connection:(Cdp_lwt.Connection.create ~on_dropped:ignore))
      in
      Alcotest.(check (list string)) "stderr" [] lines;
      Lwt.return_unit);
  ]

let () = Lwt_main.run (Alcotest_lwt.run "cdp-lwt connection" [ "connection", tests; "dropped", dropped_tests ])
