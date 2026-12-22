(* A long run shaped like a crawler: workers open a tab, load a page, read its HTML and close the tab, each with its own
   Chrome restarted every 80 pages, with faults mixed in. A line every 10 seconds shows the numbers that must stay flat;
   the run fails if one of them drifts. Usage: soak.exe --duration 3600 --workers 4 --seed 1 [--csv soak.csv] *)

let pages_per_browser = 80
let report_interval = 10.0
let call_timeout = 10.0

(* above the worst case of every call in one page timing out on time *)
let page_cycle_limit = 180.0
let page_text = "soak page"
let page_html = "<title>soak</title><p>" ^ page_text ^ "</p>"
let console_flood_size = 2000

let console_flood_html =
  Printf.sprintf "<title>flood</title><script>for (let i = 0; i < %d; i++) console.log('flood ' + i)</script>"
    console_flood_size

type stats = {
  started : float;
  mutable pages_done : int;
  (* pages whose HTML was read back, the crawler's actual work *)
  mutable pages_read : int;
  mutable browsers_started : int;
  mutable calls_ok : int;
  (* durations of the calls since the last report, in seconds *)
  mutable recent_call_durations : float list;
  errors_by_kind : (string, int) Hashtbl.t;
  mutable unexpected_outcomes : string list;
  (* timeouts where only the stall fault expects one: a busy machine, or a lost reply *)
  mutable unexpected_timeouts : string list;
  mutable leaks : string list;
  mutable overlong_calls : int;
  mutable lost_console_events : int;
  mutable live_connections : Cdp_lwt.Connection.t list;
  mutable highest_load : float;
}

let create_stats () =
  {
    started = Unix.gettimeofday ();
    pages_done = 0;
    pages_read = 0;
    browsers_started = 0;
    calls_ok = 0;
    recent_call_durations = [];
    errors_by_kind = Hashtbl.create 8;
    unexpected_outcomes = [];
    unexpected_timeouts = [];
    leaks = [];
    overlong_calls = 0;
    lost_console_events = 0;
    live_connections = [];
    highest_load = 0.0;
  }

let increment_count table ~key = Hashtbl.replace table key (1 + (Hashtbl.find_opt table key |> Option.value ~default:0))

(* e.g. "call_timeout=3 cancelled=15" *)
let describe_counts table =
  Hashtbl.fold (fun key count described -> Printf.sprintf "%s=%d" key count :: described) table []
  |> List.sort String.compare
  |> String.concat " "

(* e.g. "[  123s] create a tab: Call_timeout" *)
let stamp stats message = Printf.sprintf "[%5.0fs] %s" (Unix.gettimeofday () -. stats.started) message
let record_unexpected stats message = stats.unexpected_outcomes <- stamp stats message :: stats.unexpected_outcomes
let record_unexpected_timeout stats message =
  stats.unexpected_timeouts <- stamp stats message :: stats.unexpected_timeouts

let describe_failure failure =
  match failure with
  | Cdp_lwt.Connection.Call_timeout _command -> "call_timeout"
  | Cdp_lwt.Connection.Target_crashed _session -> "target_crashed"
  | Cdp_lwt.Connection.Session_detached _session -> "session_detached"
  | Cdp_lwt.Connection.Protocol_error _error -> "protocol_error"
  | Cdp_lwt.Connection.Connection_closed -> "connection_closed"
  | Cdp_lwt.Curl_transport.Transport_failure _failure -> "transport_failure"
  | Cdp_lwt.Transport.Message_too_large _cap -> "message_too_large"
  | Lwt.Canceled -> "cancelled"
  | _other_failure -> "other"

(* runs one call, records its duration and outcome, and returns the outcome *)
let call stats connection ?session ~timeout command =
  let started = Unix.gettimeofday () in
  let record_duration () =
    let elapsed = Unix.gettimeofday () -. started in
    stats.recent_call_durations <- elapsed :: stats.recent_call_durations;
    match elapsed > timeout +. 1.0 with
    | false -> ()
    | true -> stats.overlong_calls <- stats.overlong_calls + 1
  in
  match%lwt Cdp_lwt.Connection.call connection ?session ~timeout command with
  | result ->
    record_duration ();
    stats.calls_ok <- stats.calls_ok + 1;
    Lwt.return (Ok result)
  | exception failure ->
    record_duration ();
    increment_count stats.errors_by_kind ~key:(describe_failure failure);
    Lwt.return (Error failure)

let evaluate stats connection ~session ~timeout ~await_promise expression =
  call stats connection ~session ~timeout
    (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression ~await_promise ()))

(* the result, or None after recording why not *)
let expect_ok stats ~context outcome =
  match outcome with
  | Ok result -> Some result
  | Error (Cdp_lwt.Connection.Call_timeout _command) ->
    record_unexpected_timeout stats context;
    None
  | Error failure ->
    record_unexpected stats (context ^ ": " ^ Printexc.to_string failure);
    None

let navigate_and_wait_for_load stats connection ~session ~url =
  let loaded = Cdp_lwt.Connection.next_event connection ~session Cdp.Page.Load_event_fired.event in
  let%lwt navigated =
    call stats connection ~session ~timeout:call_timeout
      (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url ()))
  in
  match expect_ok stats ~context:("navigate to " ^ url) navigated with
  | None ->
    Lwt.cancel loaded;
    Lwt.return_false
  | Some navigated ->
  match navigated.Cdp.Page.Navigate.error_text with
  | Some error ->
    Lwt.cancel loaded;
    record_unexpected stats ("navigate to " ^ url ^ ": " ^ error);
    Lwt.return_false
  | None ->
  match%lwt Browser_helpers.fail_after ~seconds:call_timeout ~hang_message:"no load event" (Lwt.map ignore loaded) with
  | () -> Lwt.return_true
  | exception Failure _no_load_event ->
    Lwt.cancel loaded;
    record_unexpected_timeout stats ("load of " ^ url);
    Lwt.return_false

(* the normal page: read its HTML, like a crawler *)
let read_page_html stats connection ~session =
  let%lwt html =
    evaluate stats connection ~session ~timeout:call_timeout ~await_promise:false "document.documentElement.outerHTML"
  in
  match expect_ok stats ~context:"read the html" html with
  | None -> Lwt.return_unit
  | Some { result = { value = Some (`String text); _ }; exception_details = _ }
    when Browser_helpers.contains ~needle:page_text text ->
    stats.pages_read <- stats.pages_read + 1;
    Lwt.return_unit
  | Some _other_document ->
    record_unexpected stats "read the html: not the soak page";
    Lwt.return_unit

(* chrome://crash kills the tab's renderer; the call waiting on it must fail with Target_crashed *)
let crash_tab stats connection ~session =
  let waiting =
    evaluate stats connection ~session ~timeout:20.0 ~await_promise:true Browser_helpers.never_settling_promise
  in
  let (_crash_navigation : (Cdp.Page.Navigate.result, exn) result Lwt.t) =
    call stats connection ~session ~timeout:call_timeout
      (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url:"chrome://crash" ()))
  in
  match%lwt waiting with
  | Error (Cdp_lwt.Connection.Target_crashed _session) -> Lwt.return_unit
  | Error (Cdp_lwt.Connection.Call_timeout _command) ->
    record_unexpected_timeout stats "crash: no Target_crashed";
    Lwt.return_unit
  | Error failure ->
    record_unexpected stats ("crash: " ^ Printexc.to_string failure);
    Lwt.return_unit
  | Ok (_settled : Cdp.Runtime.Evaluate.result) ->
    record_unexpected stats "crash: the never-settling promise answered";
    Lwt.return_unit

(* the page heads to a server that never answers; a new evaluate times out, or answers if it raced the navigation *)
let stall_navigation stats connection ~session =
  let%lwt leaving =
    evaluate stats connection ~session ~timeout:call_timeout ~await_promise:false "location.href = '/stall'; 'leaving'"
  in
  let (_ : Cdp.Runtime.Evaluate.result option) = expect_ok stats ~context:"leave for /stall" leaving in
  let%lwt () = Lwt_unix.sleep 0.3 in
  match%lwt evaluate stats connection ~session ~timeout:2.0 ~await_promise:false "document.title" with
  | Ok (_raced_the_navigation : Cdp.Runtime.Evaluate.result) -> Lwt.return_unit
  | Error (Cdp_lwt.Connection.Call_timeout _command) -> Lwt.return_unit
  | Error failure ->
    record_unexpected stats ("stall: " ^ Printexc.to_string failure);
    Lwt.return_unit

(* the page reloads during an evaluate; Chrome fails the evaluate *)
let reload_during_evaluate stats connection ~session =
  match%lwt
    evaluate stats connection ~session ~timeout:call_timeout ~await_promise:true
      ("location.reload(); " ^ Browser_helpers.never_settling_promise)
  with
  | Error (Cdp_lwt.Connection.Protocol_error { command_name = _; session = _; error = { code = _; message; data = _ } })
    when List.exists (String.equal message)
           [ "Inspected target navigated or closed"; "Execution context was destroyed." ] ->
    Lwt.return_unit
  | Error (Cdp_lwt.Connection.Call_timeout _command) ->
    record_unexpected_timeout stats "reload: the evaluate was not failed";
    Lwt.return_unit
  | Error failure ->
    record_unexpected stats ("reload: " ^ Printexc.to_string failure);
    Lwt.return_unit
  | Ok (_settled : Cdp.Runtime.Evaluate.result) ->
    record_unexpected stats "reload: the evaluate answered";
    Lwt.return_unit

(* a call is cancelled at a random moment; the next call on the tab must still work *)
let cancel_call stats connection ~session ~random =
  let slow =
    evaluate stats connection ~session ~timeout:call_timeout ~await_promise:true
      "new Promise(resolve => setTimeout(() => resolve('late'), 300))"
  in
  let%lwt () = Lwt_unix.sleep (Random.State.float random 0.3) in
  Lwt.cancel slow;
  let%lwt () =
    match%lwt slow with
    | Ok (_finished_first : Cdp.Runtime.Evaluate.result) -> Lwt.return_unit
    | Error Lwt.Canceled -> Lwt.return_unit
    | Error failure ->
      record_unexpected stats ("cancelled call: " ^ Printexc.to_string failure);
      Lwt.return_unit
  in
  let%lwt sum = evaluate stats connection ~session ~timeout:call_timeout ~await_promise:false "1 + 1" in
  match expect_ok stats ~context:"call after a cancel" sum with
  | None -> Lwt.return_unit
  | Some { result = { value = Some (`Int 2); _ }; exception_details = _ } -> Lwt.return_unit
  | Some _wrong_value ->
    record_unexpected stats "call after a cancel: wrong value";
    Lwt.return_unit

(* polls [condition] every [interval] seconds, at most [tries] times *)
let rec poll_until ~interval ~tries condition =
  match condition () || tries = 0 with
  | true -> Lwt.return_unit
  | false ->
    let%lwt () = Lwt_unix.sleep interval in
    poll_until ~interval ~tries:(tries - 1) condition

(* a page logs 2000 console messages; an on_event subscriber must receive every one *)
let flood_console stats connection ~session ~base_url =
  let%lwt runtime_enabled = call stats connection ~session ~timeout:call_timeout Cdp.Runtime.Enable.command in
  match expect_ok stats ~context:"Runtime.enable" runtime_enabled with
  | None -> Lwt.return_unit
  | Some () ->
    let received = ref 0 in
    let unsubscribe =
      Cdp_lwt.Connection.on_event connection ~session Cdp.Runtime.Console_api_called.event (fun _message ->
        incr received)
    in
    (match%lwt navigate_and_wait_for_load stats connection ~session ~url:(base_url ^ "/flood") with
    | false ->
      unsubscribe ();
      Lwt.return_unit
    | true ->
      let%lwt () = poll_until ~interval:0.1 ~tries:50 (fun () -> !received >= console_flood_size) in
      unsubscribe ();
      (match compare !received console_flood_size with
      | 0 -> ()
      | difference when difference < 0 ->
        stats.lost_console_events <- stats.lost_console_events + console_flood_size - !received
      | _more ->
        record_unexpected stats
          (Printf.sprintf "on_event delivered %d of %d console events" !received console_flood_size));
      Lwt.return_unit)

type fault =
  | No_fault
  | Crash_tab
  | Stall_navigation
  | Cancel_call
  | Flood_console
  | Reload_during_evaluate

(* 2% crash, 2% stall, 5% cancel, 1% flood, 1% reload, the rest plain pages *)
let choose_fault random =
  match Random.State.int random 100 with
  | roll when roll < 2 -> Crash_tab
  | roll when roll < 4 -> Stall_navigation
  | roll when roll < 9 -> Cancel_call
  | roll when roll < 10 -> Flood_console
  | roll when roll < 11 -> Reload_during_evaluate
  | _plain_page -> No_fault

let close_tab stats connection ~target_id =
  let%lwt closed =
    call stats connection ~timeout:call_timeout
      (Cdp.Target.Close_target.command (Cdp.Target.Close_target.make_params ~target_id))
  in
  let (_ : Cdp.Target.Close_target.result option) = expect_ok stats ~context:"close the tab" closed in
  Lwt.return_unit

(* attaches to a created tab and enables Page events; None after recording why not *)
let attach_to_tab stats connection ~target_id =
  let%lwt attached =
    call stats connection ~timeout:call_timeout
      (Cdp.Target.Attach_to_target.command (Cdp.Target.Attach_to_target.make_params ~target_id ~flatten:true ()))
  in
  match expect_ok stats ~context:"attach to the tab" attached with
  | None -> Lwt.return_none
  | Some { session_id } ->
    let%lwt page_enabled =
      call stats connection ~session:session_id ~timeout:call_timeout
        (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ()))
    in
    (match expect_ok stats ~context:"Page.enable" page_enabled with
    | None -> Lwt.return_none
    | Some () -> Lwt.return (Some session_id))

(* the fault on an attached tab; all but the cancel and the flood start on the loaded soak page *)
let run_fault stats connection ~session ~random ~base_url fault =
  match fault with
  | Cancel_call -> cancel_call stats connection ~session ~random
  | Flood_console -> flood_console stats connection ~session ~base_url
  | No_fault | Crash_tab | Stall_navigation | Reload_during_evaluate ->
  match%lwt navigate_and_wait_for_load stats connection ~session ~url:(base_url ^ "/page") with
  | false -> Lwt.return_unit
  | true ->
  match fault with
  | Cancel_call | Flood_console -> Lwt.return_unit
  | No_fault -> read_page_html stats connection ~session
  | Crash_tab -> crash_tab stats connection ~session
  | Stall_navigation -> stall_navigation stats connection ~session
  | Reload_during_evaluate -> reload_during_evaluate stats connection ~session

(* one crawler request: open a tab, do the page or a fault, and close the tab whatever happened after it was created *)
let run_page_cycle stats connection ~random ~base_url =
  let%lwt created =
    call stats connection ~timeout:call_timeout
      (Cdp.Target.Create_target.command (Cdp.Target.Create_target.make_params ~url:"about:blank" ()))
  in
  match expect_ok stats ~context:"create a tab" created with
  | None -> Lwt.return_unit
  | Some { target_id } ->
    let%lwt () =
      Lwt.finalize
        (fun () ->
          match%lwt attach_to_tab stats connection ~target_id with
          | None -> Lwt.return_unit
          | Some session -> random |> choose_fault |> run_fault stats connection ~session ~random ~base_url)
        (fun () -> close_tab stats connection ~target_id)
    in
    stats.pages_done <- stats.pages_done + 1;
    Lwt.return_unit

let count_connection_entries connection =
  Cdp_lwt.Connection.For_testing.count_pending_calls connection
  + Cdp_lwt.Connection.For_testing.count_all_event_waiters connection
  + Cdp_lwt.Connection.For_testing.count_crashed_sessions connection

(* the connection's own tables must be empty once every tab is closed; Chrome's detach events can trail the close by a
   moment, so they get up to 2s *)
let check_connection_leaks stats connection ~worker_id =
  let%lwt () = poll_until ~interval:0.1 ~tries:20 (fun () -> count_connection_entries connection = 0) in
  match count_connection_entries connection with
  | 0 -> Lwt.return_unit
  | _leftover ->
    stats.leaks <-
      stamp stats
        (Printf.sprintf "worker %d: %d pending calls, %d event waiters, %d crashed sessions left before a restart"
           worker_id
           (Cdp_lwt.Connection.For_testing.count_pending_calls connection)
           (Cdp_lwt.Connection.For_testing.count_all_event_waiters connection)
           (Cdp_lwt.Connection.For_testing.count_crashed_sessions connection))
      :: stats.leaks;
    Lwt.return_unit

let rec run_pages stats connection ~random ~base_url ~deadline ~pages_left =
  match pages_left = 0 || Unix.gettimeofday () >= deadline with
  | true -> Lwt.return_unit
  | false ->
    let%lwt () =
      match%lwt
        Browser_helpers.fail_after ~seconds:page_cycle_limit
          ~hang_message:(Printf.sprintf "a page cycle ran over %.0fs" page_cycle_limit)
          (run_page_cycle stats connection ~random ~base_url)
      with
      | () -> Lwt.return_unit
      | exception failure ->
        record_unexpected stats (Printexc.to_string failure);
        Lwt.return_unit
    in
    run_pages stats connection ~random ~base_url ~deadline ~pages_left:(pages_left - 1)

(* one Chrome for every pages_per_browser pages, then a fresh one, until the deadline *)
let rec run_worker stats ~worker_id ~random ~base_url ~deadline =
  match Unix.gettimeofday () >= deadline with
  | true -> Lwt.return_unit
  | false ->
  match%lwt
    Browser_helpers.with_connection ~transport_kind:Pipe ~extra_args:[] (fun connection ->
      stats.browsers_started <- stats.browsers_started + 1;
      stats.live_connections <- connection :: stats.live_connections;
      let%lwt () = run_pages stats connection ~random ~base_url ~deadline ~pages_left:pages_per_browser in
      let%lwt () = check_connection_leaks stats connection ~worker_id in
      stats.live_connections <- List.filter (fun live -> not (live == connection)) stats.live_connections;
      Lwt.return_unit)
  with
  | () -> run_worker stats ~worker_id ~random ~base_url ~deadline
  | exception failure ->
    record_unexpected stats (Printf.sprintf "worker %d stopped: %s" worker_id (Printexc.to_string failure));
    Lwt.return_unit

(* resident memory in kB, from /proc/self/status, e.g. "VmRSS:   45120 kB" *)
let read_resident_memory_kb () =
  In_channel.with_open_bin "/proc/self/status" In_channel.input_all
  |> String.split_on_char '\n'
  |> List.find_opt (String.starts_with ~prefix:"VmRSS:")
  |> Option.fold ~none:0 ~some:(fun line -> Scanf.sscanf line "VmRSS: %d kB" Fun.id)

let count_open_files () = Sys.readdir "/proc/self/fd" |> Array.length

(* open files grouped by kind, e.g. "socket=20 pipe=6 anon_inode=2 file=3" *)
let describe_open_files () =
  let kinds = Hashtbl.create 8 in
  Sys.readdir "/proc/self/fd"
  |> Array.iter (fun descriptor ->
    let kind =
      match Unix.readlink (Filename.concat "/proc/self/fd" descriptor) with
      | exception Unix.Unix_error (_error, _call, _path) -> "gone"
      | target ->
      match String.index_opt target ':' with
      | None -> "file"
      | Some colon ->
      match String.starts_with ~prefix:"/" target with
      | true -> "file"
      | false -> String.sub target 0 colon
    in
    increment_count kinds ~key:kind);
  describe_counts kinds

(* the 1-minute load average, from /proc/loadavg, e.g. "10.42 12.31 35.74 7/68277 165149" *)
let read_load_average () = Scanf.sscanf (In_channel.with_open_bin "/proc/loadavg" In_channel.input_all) "%f" Fun.id

let count_processors () =
  In_channel.with_open_bin "/proc/cpuinfo" In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (String.starts_with ~prefix:"processor")
  |> List.length

type sample = {
  seconds : float;
  resident_memory_kb : int;
  open_files : int;
  profile_dirs : int;
  chrome_processes : int;
  load : float;
}

let take_sample stats =
  let load = read_load_average () in
  stats.highest_load <- Float.max stats.highest_load load;
  {
    seconds = Unix.gettimeofday () -. stats.started;
    resident_memory_kb = read_resident_memory_kb ();
    open_files = count_open_files ();
    profile_dirs = Browser_helpers.count_profile_dirs ();
    chrome_processes = Browser_helpers.find_chrome_command_lines () |> List.length;
    load;
  }

let find_percentile sorted_durations ~percent =
  match sorted_durations with
  | [] -> 0.0
  | _some_durations ->
    let count = List.length sorted_durations in
    let index = min (count - 1) (count * percent / 100) in
    List.nth sorted_durations index

let sum_over_live_connections stats count =
  List.fold_left (fun total connection -> total + count connection) 0 stats.live_connections

let write_report stats ~sample ~csv =
  let durations = List.sort Float.compare stats.recent_call_durations in
  stats.recent_call_durations <- [];
  let median_ms = 1000.0 *. find_percentile durations ~percent:50 in
  let slowest_ms = 1000.0 *. find_percentile durations ~percent:99 in
  let pending = sum_over_live_connections stats Cdp_lwt.Connection.For_testing.count_pending_calls in
  let waiters = sum_over_live_connections stats Cdp_lwt.Connection.For_testing.count_all_event_waiters in
  let crashed = sum_over_live_connections stats Cdp_lwt.Connection.For_testing.count_crashed_sessions in
  let errors =
    match Hashtbl.length stats.errors_by_kind with
    | 0 -> "none"
    | _some_errors -> describe_counts stats.errors_by_kind
  in
  Printf.printf
    "[%5.0fs] pages %d, read %d, browsers %d, calls ok %d, errors: %s | p50 %.1fms p99 %.1fms | rss %d MB, files %d, \
     chrome %d | pending %d, waiters %d, crashed %d | load %.0f\n\
     %!"
    sample.seconds stats.pages_done stats.pages_read stats.browsers_started stats.calls_ok errors median_ms slowest_ms
    (sample.resident_memory_kb / 1024) sample.open_files sample.chrome_processes pending waiters crashed sample.load;
  match csv with
  | None -> ()
  | Some output ->
    Printf.fprintf output "%.0f,%d,%d,%d,%d,%.2f,%.2f,%d,%d,%d,%d,%d,%d,%.2f\n%!" sample.seconds stats.pages_done
      stats.pages_read stats.browsers_started stats.calls_ok median_ms slowest_ms sample.resident_memory_kb
      sample.open_files sample.chrome_processes pending waiters crashed sample.load

type verdict = {
  failed_rules : string list;
  (* unexpected timeouts on a machine that got busy: reported, not failed *)
  warnings : string list;
}

(* every rule that must hold at the end, e.g. "open files grew from 21 to 40" *)
let judge_run stats ~processors ~first ~warmed_up ~last =
  let memory_limit_kb = (warmed_up.resident_memory_kb * 5 / 4) + (16 * 1024) in
  let was_machine_busy = stats.highest_load > float_of_int processors /. 2.0 in
  let calls_made = Hashtbl.fold (fun _kind count total -> total + count) stats.errors_by_kind stats.calls_ok in
  (* a busy machine can stall a few calls; a lost reply shows up far above 1 in 1000 *)
  let are_timeouts_excused = was_machine_busy && List.length stats.unexpected_timeouts * 1000 <= calls_made in
  let timeout_lines = List.rev_map (fun timeout -> "unexpected timeout: " ^ timeout) stats.unexpected_timeouts in
  let failed_rules =
    List.concat
      [
        List.rev_map (fun outcome -> "unexpected: " ^ outcome) stats.unexpected_outcomes;
        List.rev stats.leaks;
        (match are_timeouts_excused with
        | true -> []
        | false -> timeout_lines);
        (match stats.pages_read with
        | 0 -> [ "no page was read" ]
        | _some_pages -> []);
        (match stats.overlong_calls with
        | 0 -> []
        | count -> [ Printf.sprintf "%d calls ran over their timeout" count ]);
        (match stats.lost_console_events with
        | 0 -> []
        | lost -> [ Printf.sprintf "on_event lost %d console events" lost ]);
        (match last.open_files <= first.open_files + 8 with
        | true -> []
        | false ->
          [
            Printf.sprintf "open files grew from %d to %d (now: %s)" first.open_files last.open_files
              (describe_open_files ());
          ]);
        (match last.resident_memory_kb <= memory_limit_kb with
        | true -> []
        | false ->
          [
            Printf.sprintf "memory grew from %d MB after warm-up to %d MB" (warmed_up.resident_memory_kb / 1024)
              (last.resident_memory_kb / 1024);
          ]);
        (match last.chrome_processes with
        | 0 -> []
        | count ->
          [
            Printf.sprintf "%d Chrome processes left running: %s" count
              (Browser_helpers.find_chrome_command_lines () |> String.concat " | ");
          ]);
        (match last.profile_dirs <= first.profile_dirs with
        | true -> []
        | false -> [ Printf.sprintf "%d profile folders left behind" (last.profile_dirs - first.profile_dirs) ]);
      ]
  in
  let warnings =
    match are_timeouts_excused with
    | false -> []
    | true -> timeout_lines
  in
  { failed_rules; warnings }

(* the first sample at or after the warm-up time, kept for the memory rule *)
type reporter_state = { mutable warmed_up : sample option }

let rec report_every_interval stats ~csv ~warm_up_at ~reporter =
  let%lwt () = Lwt_unix.sleep report_interval in
  let sample = take_sample stats in
  write_report stats ~sample ~csv;
  (match Option.is_none reporter.warmed_up && sample.seconds >= warm_up_at with
  | false -> ()
  | true -> reporter.warmed_up <- Some sample);
  report_every_interval stats ~csv ~warm_up_at ~reporter

let pages : Page_server.page list =
  [
    { path = "/page"; response = Html page_html };
    { path = "/flood"; response = Html console_flood_html };
    { path = "/stall"; response = Never_answer { on_request = ignore } };
  ]

let run_soak ~duration ~workers ~seed ~csv ~processors =
  let stats = create_stats () in
  let first = take_sample stats in
  let deadline = stats.started +. duration in
  let reporter = { warmed_up = None } in
  let%lwt () =
    Page_server.with_server ~pages (fun base_url ->
      let reporting = report_every_interval stats ~csv ~warm_up_at:(Float.max 10.0 (duration /. 5.0)) ~reporter in
      let%lwt () =
        List.init workers (fun worker_id ->
          let random = Random.State.make [| seed; worker_id |] in
          run_worker stats ~worker_id ~random ~base_url ~deadline)
        |> Lwt.join
      in
      (match Lwt.state reporting with
      | Lwt.Fail failure -> record_unexpected stats ("the reporter stopped: " ^ Printexc.to_string failure)
      | Lwt.Sleep | Lwt.Return () -> Lwt.cancel reporting);
      Lwt.return_unit)
  in
  (* measured once the test server has closed its clients, and Chrome's last processes had up to 10s to exit *)
  let%lwt () = poll_until ~interval:0.5 ~tries:20 (fun () -> Browser_helpers.find_chrome_command_lines () = []) in
  let last = take_sample stats in
  write_report stats ~sample:last ~csv;
  let warmed_up = Option.value ~default:first reporter.warmed_up in
  Lwt.return (judge_run stats ~processors ~first ~warmed_up ~last)

let () =
  let duration = ref 3600.0 in
  let workers = ref 4 in
  let seed = ref 1 in
  let csv_path = ref "" in
  Arg.parse
    [
      "--duration", Arg.Set_float duration, " seconds to run (default 3600)";
      "--workers", Arg.Set_int workers, " workers, each with its own Chrome (default 4)";
      "--seed", Arg.Set_int seed, " seed for the fault mix, so a run can be replayed (default 1)";
      "--csv", Arg.Set_string csv_path, " also write every report line to this CSV file";
    ]
    (fun extra -> raise (Arg.Bad ("unexpected argument " ^ extra)))
    "soak.exe [--duration s] [--workers n] [--seed n] [--csv file]";
  (match Float.is_finite !duration && !duration > 0.0 && !workers > 0 with
  | true -> ()
  | false -> failwith "soak: --duration must be seconds above 0 and --workers at least 1");
  (* Ctrl-C ends the run through at_exit, which kills the Chromes still running *)
  Sys.catch_break true;
  Browser_helpers.use_private_temp_dir ();
  let csv =
    match !csv_path with
    | "" -> None
    | path ->
      let output = open_out path in
      output_string output
        "seconds,pages,pages_read,browsers,calls_ok,p50_ms,p99_ms,rss_kb,open_files,chrome_processes,pending,waiters,crashed,load\n";
      Some output
  in
  let processors = count_processors () in
  let load = read_load_average () in
  Printf.printf "soak: %.0fs, %d workers, seed %d, machine load %.0f on %d CPUs\n%!" !duration !workers !seed load
    processors;
  (match load > float_of_int processors /. 2.0 with
  | false -> ()
  | true -> print_endline "warning: the machine is more than half busy; expect slow calls and timeouts");
  let { failed_rules; warnings } =
    Lwt_main.run (run_soak ~duration:!duration ~workers:!workers ~seed:!seed ~csv ~processors)
  in
  Option.iter close_out csv;
  List.iter (fun warning -> print_endline ("warning, the machine got busy: " ^ warning)) warnings;
  match failed_rules with
  | [] -> print_endline "soak passed"
  | rules ->
    print_endline "soak failed:";
    List.iter (fun rule -> print_endline ("- " ^ rule)) rules;
    exit 1
