(* Each group runs code right after a connect, a reply or an event, which can still be inside libcurl's callback. *)

type http_get_outcome = {
  curl_code : Curl.curlCode;
  http_status : int;
}

let connect_to_chrome (chrome : Cdp_lwt.Chrome.with_port) = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url ()

(* a plain Curl_lwt GET of [url] that drops the body *)
let get_with_curl_lwt url =
  let handle = Curl.init () in
  Curl.set_url handle url;
  Curl.set_writefunction handle String.length;
  let%lwt curl_code = Curl_lwt.perform handle in
  let http_status = Curl.get_responsecode handle in
  Curl.cleanup handle;
  Lwt.return { curl_code; http_status }

let test_two_connects () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt first_transport = connect_to_chrome chrome in
    Lwt.finalize
      (fun () ->
        let%lwt second_transport = connect_to_chrome chrome in
        second_transport.Cdp_lwt.Transport.close ())
      (fun () -> first_transport.Cdp_lwt.Transport.close ()))

let test_connect_after_a_reply () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = connect_to_chrome chrome in
    Cdp_lwt.Connection.with_connection transport (fun connection ->
      let%lwt (_version : Cdp.Browser.Get_version.result) =
        Browser_helpers.call connection Cdp.Browser.Get_version.command
      in
      let%lwt second_transport = connect_to_chrome chrome in
      second_transport.Cdp_lwt.Transport.close ()))

(* Curl_lwt.perform raises at once when it fails, so Lwt.catch turns that into the GET's failed promise *)
let test_http_get_from_handler () =
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = connect_to_chrome chrome in
    Cdp_lwt.Connection.with_connection transport (fun connection ->
      let version_url = "http://" ^ Browser_helpers.get_devtools_authority chrome ^ "/json/version" in
      let get_started, start_get = Lwt.task () in
      let unsubscribe =
        Cdp_lwt.Connection.on_event connection Cdp.Target.Target_created.event (fun _target_created ->
          match Lwt.is_sleeping get_started with
          | false -> ()
          | true -> Lwt.wakeup_later start_get (Lwt.catch (fun () -> get_with_curl_lwt version_url) Lwt.fail))
      in
      let%lwt () =
        Browser_helpers.call connection
          (Cdp.Target.Set_discover_targets.command (Cdp.Target.Set_discover_targets.make_params ~discover:true ()))
      in
      let%lwt get_request = get_started in
      unsubscribe ();
      match%lwt get_request with
      | { curl_code = Curl.CURLE_OK; http_status = 200 } -> Lwt.return_unit
      | { curl_code; http_status } ->
        Alcotest.failf "GET %s ended with %s, HTTP status %d" version_url (Curl.strerror curl_code) http_status))

type received_item =
  | Message of string
  | End_of_stream
  | Receive_failure of exn

(* the transport, with each item its receive hands over pushed on [received_newest_first] *)
let record_received_items ~received_newest_first (transport : Cdp_lwt.Transport.t) =
  {
    transport with
    receive =
      (fun () ->
        match%lwt transport.receive () with
        | exception failure ->
          received_newest_first := Receive_failure failure :: !received_newest_first;
          Lwt.fail failure
        | None ->
          received_newest_first := End_of_stream :: !received_newest_first;
          Lwt.return_none
        | Some raw as message ->
          received_newest_first := Message raw :: !received_newest_first;
          Lwt.return message);
  }

module Console_log = struct
  (* 7 for console.log(7), None when the first argument is not an int *)
  let get_first_int (logged : Cdp.Runtime.Console_api_called.params) =
    match logged.args with
    | [] -> None
    | first_arg :: _other_args ->
    match first_arg.value with
    | None -> None
    | Some (`Int logged_value) -> Some logged_value
    | Some _not_an_int -> None

  (* "7" for console.log("7"), None when the first argument is not a string *)
  let get_first_text (logged : Cdp.Runtime.Console_api_called.params) =
    match logged.args with
    | [] -> None
    | first_arg :: _other_args ->
    match first_arg.value with
    | None -> None
    | Some (`String logged_text) -> Some logged_text
    | Some _not_a_string -> None

  (* the params of a Runtime.consoleAPICalled event, None for any other message *)
  let parse_event raw =
    match Cdp.Envelope.parse_string raw with
    | Error _not_a_cdp_message -> None
    | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _) -> None
    | Ok (Cdp.Envelope.Event { name; params; session = _ }) ->
    match String.equal name Cdp.Runtime.Console_api_called.name with
    | false -> None
    | true -> params |> Cdp.Runtime.Console_api_called.event.parse |> Option.some

  (* 7 for the event of console.log(7), None for any other message *)
  let get_value raw =
    match parse_event raw with
    | None -> None
    | Some logged -> get_first_int logged

  (* "7" for the event of console.log("7"), None for any other message *)
  let get_text raw =
    match parse_event raw with
    | None -> None
    | Some logged -> get_first_text logged

  (* whether [raw] is the event of console.log(<value>) *)
  let is_event_of ~value raw = Option.equal Int.equal (get_value raw) (Some value)
end

(* "end of the stream" or "receive failed with <exception>" for each item that is not a message *)
let describe_stream_endings items =
  items
  |> List.filter_map (fun item ->
    match item with
    | Message _ -> None
    | End_of_stream -> Some "end of the stream"
    | Receive_failure failure -> Some ("receive failed with " ^ Printexc.to_string failure))

let test_messages_before_the_close () =
  let received_newest_first = ref [] in
  Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
    let%lwt transport = connect_to_chrome chrome in
    Cdp_lwt.Connection.with_connection (record_received_items ~received_newest_first transport) (fun connection ->
      let%lwt { Browser_helpers.session; target_id = _ } = Browser_helpers.open_page connection in
      let%lwt () = Browser_helpers.call connection ~session Cdp.Runtime.Enable.command in
      let is_close_sent = ref false in
      let _unsubscribe =
        Cdp_lwt.Connection.on_event connection ~session Cdp.Runtime.Console_api_called.event (fun _logged ->
          match !is_close_sent with
          | true -> ()
          | false ->
            is_close_sent := true;
            Lwt.dont_wait
              (fun () -> Browser_helpers.call connection Cdp.Browser.Close.command)
              (fun _closed_by_chrome -> ());
            Unix.sleepf 2.0)
      in
      Lwt.dont_wait
        (fun () ->
          Browser_helpers.evaluate connection ~session ~await_promise:false
            "for (let i = 0; i < 1000; i++) console.log(i)"
          |> Lwt.map ignore)
        (fun _closed_by_chrome -> ());
      let%lwt () = Lwt.protected (Cdp_lwt.Connection.closed connection) in
      let items = List.rev !received_newest_first in
      let logged_values =
        items
        |> List.filter_map (fun item ->
          match item with
          | End_of_stream | Receive_failure _ -> None
          | Message raw -> Console_log.get_value raw)
      in
      let logged_value_count = List.length logged_values in
      Printf.printf "%d console values came before the close\n%!" logged_value_count;
      Alcotest.(check (list string)) "items that end the stream" [ "end of the stream" ] (describe_stream_endings items);
      (match !received_newest_first with
      | End_of_stream :: _earlier_items -> ()
      | [] | (Message _ | Receive_failure _) :: _ -> Alcotest.fail "a message came after the end of the stream");
      match logged_values with
      | [] -> Alcotest.fail "no console value came before the close"
      | _first_value :: _later_values ->
        Alcotest.(check (list int))
          "console values in order with no gap" (List.init logged_value_count Fun.id) logged_values;
        Lwt.return_unit))

module Frozen_send_mode = struct
  type t =
    | After_reply
    | From_handler

  let to_string mode =
    match mode with
    | After_reply -> "after-reply"
    | From_handler -> "from-handler"

  let of_string argument =
    match argument with
    | "after-reply" -> After_reply
    | "from-handler" -> From_handler
    | other -> failwith ("unknown --frozen-send-child mode: " ^ other)
end

module Child_line = struct
  type t =
    | Tick of float
    | Stopped
    | Outcome of string
    | Unexpected of string

  (* "tick 1765900000.500" for Tick 1765900000.5, "outcome Not_found" for Outcome "Not_found" *)
  let to_string line =
    match line with
    | Tick tick_time -> Printf.sprintf "tick %.3f" tick_time
    | Stopped -> "stopped"
    | Outcome outcome -> "outcome " ^ outcome
    | Unexpected text -> text

  (* Tick 1765900000.5 for "tick 1765900000.500", Outcome "Not_found" for "outcome Not_found" *)
  let of_string line =
    match String.split_on_char ' ' line with
    | [ "stopped" ] -> Stopped
    | [ "tick"; seconds ] ->
      (match float_of_string_opt seconds with
      | None -> Unexpected line
      | Some tick_time -> Tick tick_time)
    | "outcome" :: outcome_words -> Outcome (String.concat " " outcome_words)
    | _other_words -> Unexpected line
end

let chrome_marker_variable = "CDP_TEST_CHROME_MARKER"
let old_libcurl_reason = "is older than 8.13.0, sends can block outside callbacks"

(* runs pkill -<signal_name> -f -- <marker> with no shell in between; true when pkill signalled a process *)
let signal_chrome ~marker ~signal_name =
  let pkill_pid =
    Unix.create_process "pkill" [| "pkill"; "-" ^ signal_name; "-f"; "--"; marker |] Unix.stdin Unix.stdout Unix.stderr
  in
  let rec wait_for_pkill () =
    match Unix.waitpid [] pkill_pid with
    | exception Unix.Unix_error (Unix.EINTR, _call, _argument) -> wait_for_pkill ()
    | _pid, Unix.WEXITED 0 -> true
    | _pid, (Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _) -> false
  in
  wait_for_pkill ()

(* prints "tick <seconds since 1970>" now and every 0.5 s after *)
let rec print_ticks () =
  Child_line.Tick (Unix.gettimeofday ()) |> Child_line.to_string |> print_endline;
  let%lwt () = Lwt_unix.sleep 0.5 in
  print_ticks ()

(* stops Chrome and sends a 64 MB Runtime.evaluate with no Lwt wait in between; resolves to how the call ended *)
let stop_chrome_and_send_large_command ~marker connection ~session =
  match%lwt
    match signal_chrome ~marker ~signal_name:"STOP" with
    | false -> Lwt.fail_with "pkill -STOP matched no Chrome"
    | true ->
      Child_line.Stopped |> Child_line.to_string |> print_endline;
      let expression = "'" ^ String.make (64 * 1024 * 1024) 'a' ^ "'.length" in
      Cdp_lwt.Connection.call connection ~session ~timeout:2.0
        (Cdp.Runtime.Evaluate.command (Cdp.Runtime.Evaluate.make_params ~expression ()))
  with
  | exception failure -> failure |> Printexc.to_string |> Lwt.return
  | (_evaluated : Cdp.Runtime.Evaluate.result) -> Lwt.return "a result, so Chrome was not stopped"

let send_after_reply ~marker connection ~session =
  let%lwt (_version : Cdp.Browser.Get_version.result) =
    Browser_helpers.call connection Cdp.Browser.Get_version.command
  in
  stop_chrome_and_send_large_command ~marker connection ~session

let send_from_handler ~marker connection ~session =
  let%lwt () = Browser_helpers.call connection ~session (Cdp.Page.Enable.command (Cdp.Page.Enable.make_params ())) in
  let send_started, start_send = Lwt.task () in
  let unsubscribe =
    Cdp_lwt.Connection.on_event connection ~session Cdp.Page.Load_event_fired.event (fun _loaded ->
      match Lwt.is_sleeping send_started with
      | false -> ()
      | true -> Lwt.wakeup_later start_send (stop_chrome_and_send_large_command ~marker connection ~session))
  in
  Lwt.dont_wait
    (fun () ->
      Browser_helpers.call connection ~session
        (Cdp.Page.Navigate.command (Cdp.Page.Navigate.make_params ~url:Browser_helpers.page_url ()))
      |> Lwt.map ignore)
    (fun _navigation_failure -> ());
  let%lwt outcome = send_started in
  unsubscribe ();
  outcome

(* the child process of a frozen send test: its lines are "tick <time>", then "stopped", then "outcome <exception>" *)
let run_frozen_send_child mode =
  let marker =
    match Sys.getenv_opt chrome_marker_variable with
    | None -> failwith (chrome_marker_variable ^ " is not set")
    | Some marker -> marker
  in
  Lwt.dont_wait print_ticks (fun _tick_failure -> ());
  Lwt_main.run
    (Cdp_lwt.Chrome.with_launch_with_port ~extra_args:[ marker ] (fun chrome ->
       let%lwt transport = connect_to_chrome chrome in
       Cdp_lwt.Connection.with_connection transport (fun connection ->
         let%lwt { Browser_helpers.session; target_id = _ } = Browser_helpers.open_page connection in
         let%lwt outcome =
           match mode with
           | Frozen_send_mode.After_reply -> send_after_reply ~marker connection ~session
           | Frozen_send_mode.From_handler -> send_from_handler ~marker connection ~session
         in
         Child_line.Outcome outcome |> Child_line.to_string |> print_endline;
         let (_is_chrome_resumed : bool) = signal_chrome ~marker ~signal_name:"CONT" in
         Lwt.return_unit)))

type child_report = {
  outcome : string;
  ticks_while_stopped : float list;
}

let read_child_line ~hang_message child_output =
  Browser_helpers.fail_after ~seconds:10.0 ~hang_message (Lwt_io.read_line_opt child_output)

type child_exit =
  | Child_exited
  | Child_still_running

(* lets the child close its Chrome and exit by itself, Child_still_running when it takes over 20 s in total *)
let wait_for_child_exit child_output =
  let rec read_until_end_of_file () =
    match%lwt Lwt_io.read_line_opt child_output with
    | None -> Lwt.return Child_exited
    | Some _later_line -> read_until_end_of_file ()
  in
  Lwt.pick
    [
      read_until_end_of_file ();
      (let%lwt () = Lwt_unix.sleep 20.0 in
       Lwt.return Child_still_running);
    ]

(* [ticks_since_stopped] is None until the child prints "stopped", then the times of its ticks since, newest first *)
let rec read_until_outcome ~ticks_since_stopped ~last_line child_output =
  let hang_message = "frozen: no line from the child for 10 s, its last line: " ^ last_line in
  match%lwt read_child_line ~hang_message child_output with
  | None -> Alcotest.failf "the child exited before its outcome, its last line: %s" last_line
  | Some line ->
  match Child_line.of_string line with
  | Child_line.Unexpected _ -> Alcotest.failf "unexpected line from the child: %S" line
  | Child_line.Stopped -> read_until_outcome ~ticks_since_stopped:(Some []) ~last_line:line child_output
  | Child_line.Tick tick_time ->
    let ticks_since_stopped = Option.map (fun ticks -> tick_time :: ticks) ticks_since_stopped in
    read_until_outcome ~ticks_since_stopped ~last_line:line child_output
  | Child_line.Outcome outcome ->
  match ticks_since_stopped with
  | Some ticks_newest_first -> Lwt.return { outcome; ticks_while_stopped = List.rev ticks_newest_first }
  | None ->
    let%lwt (_child_exit : child_exit) = wait_for_child_exit child_output in
    Alcotest.failf "the child's call ended with %s before it stopped Chrome" outcome

(* the time from each tick to the next, e.g. [0.5; 0.5] for ticks at 10.0, 10.5 and 11.0 *)
let rec list_tick_gaps ticks =
  match ticks with
  | [] | [ _ ] -> []
  | earlier :: (later :: _ as later_ticks) -> (later -. earlier) :: list_tick_gaps later_ticks

let check_child_report { outcome; ticks_while_stopped } =
  let tick_count = List.length ticks_while_stopped in
  let longest_gap = ticks_while_stopped |> list_tick_gaps |> List.fold_left Float.max 0.0 in
  Printf.printf "the call ended with %s; %d ticks while Chrome was stopped, the longest gap %.2f s\n%!" outcome
    tick_count longest_gap;
  Alcotest.(check string)
    "how the 64 MB call ended"
    (Cdp_lwt.Connection.Call_timeout "Runtime.evaluate" |> Printexc.to_string)
    outcome;
  match tick_count with
  | 0 | 1 -> Alcotest.failf "frozen: the tick count between stopped and outcome is %d, expected at least 2" tick_count
  | _at_least_two ->
  match longest_gap > 2.0 with
  | false -> ()
  | true -> Alcotest.failf "frozen: two ticks %.1f s apart while Chrome was stopped, expected at most 2 s" longest_gap

let test_frozen_send ~mode () =
  let libcurl = Curl.version_info () in
  match compare libcurl.Curl.number (8, 13, 0) < 0 with
  | true ->
    Printf.printf "skipped: libcurl %s %s\n%!" libcurl.version old_libcurl_reason;
    Alcotest.skip ()
  | false ->
    let mode_argument = Frozen_send_mode.to_string mode in
    let marker = Printf.sprintf "--cdp-frozen-send-test=%d-%s" (Unix.getpid ()) mode_argument in
    let environment = Array.append [| chrome_marker_variable ^ "=" ^ marker |] (Unix.environment ()) in
    let child =
      Lwt_process.open_process_in ~env:environment
        (Sys.executable_name, [| Sys.executable_name; "--frozen-send-child"; mode_argument |])
    in
    Lwt.finalize
      (fun () ->
        let%lwt report = read_until_outcome ~ticks_since_stopped:None ~last_line:"none" child#stdout in
        match%lwt wait_for_child_exit child#stdout with
        | Child_still_running -> Alcotest.fail "the child did not exit within 20 s after its outcome"
        | Child_exited ->
          check_child_report report;
          Lwt.return_unit)
      (fun () ->
        child#kill Sys.sigkill;
        let (_is_chrome_killed : bool) = signal_chrome ~marker ~signal_name:"KILL" in
        let%lwt (_status : Unix.process_status) = child#close in
        Lwt.return_unit)

module Wire_message = struct
  let is_response raw =
    match Cdp.Envelope.parse_string raw with
    | Error _ | Ok (Cdp.Envelope.Event _) -> false
    | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _) -> true

  (* "the reply to id 2", "a message of 120 bytes" or "the end of the stream" *)
  let describe_received_item item =
    match item with
    | None -> "the end of the stream"
    | Some raw ->
    match Cdp.Envelope.parse_string raw with
    | Ok (Cdp.Envelope.Response { id; outcome = _; session = _ }) -> Printf.sprintf "the reply to id %d" id
    | Error _ | Ok (Cdp.Envelope.Event _ | Cdp.Envelope.Malformed_response _) ->
      Printf.sprintf "a message of %d bytes" (String.length raw)

  (* "session-a" for the event Target.detachedFromTarget of session-a, None for any other message *)
  let get_detached_session raw =
    match Cdp.Envelope.parse_string raw with
    | Error _ | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _) -> None
    | Ok (Cdp.Envelope.Event { name; params; session = _ }) ->
    match String.equal name (Cdp.Target.Detached_from_target.name [@alert "-experimental"]) with
    | false -> None
    | true ->
    match Yojson.Basic.Util.member "sessionId" params with
    | exception Yojson.Basic.Util.Type_error _ -> None
    | `String detached -> Some detached
    | _no_session_id -> None

  (* whether [raw] is the event Target.detachedFromTarget of [session], e.g. of session-a *)
  let is_detach_of ~session raw = Option.equal String.equal (get_detached_session raw) (Some session)

  (* whether [raw] is a reply sent on [session], e.g. to a command sent on it *)
  let is_reply_on_session ~session raw =
    match Cdp.Envelope.parse_string raw with
    | Error _ | Ok (Cdp.Envelope.Event _ | Cdp.Envelope.Malformed_response _) -> false
    | Ok (Cdp.Envelope.Response { id = _; outcome = _; session = reply_session }) ->
      Option.equal String.equal reply_session (Some session)

  (* whether [raw] is the event [name] sent on [session], e.g. Target.targetCreated on session-a *)
  let is_event_on_session ~name ~session raw =
    match Cdp.Envelope.parse_string raw with
    | Error _ | Ok (Cdp.Envelope.Response _ | Cdp.Envelope.Malformed_response _) -> false
    | Ok (Cdp.Envelope.Event { name = event_name; params = _; session = event_session }) ->
      String.equal event_name name && Option.equal String.equal event_session (Some session)

  (* "the reply to id 12" or "Target.targetCreated" for a message whose top-level session is [session], else None *)
  let describe_on_session ~session raw =
    let describe_when_on_session ~message_session description =
      match Option.equal String.equal message_session (Some session) with
      | false -> None
      | true -> Some description
    in
    match Cdp.Envelope.parse_string raw with
    | Error _ -> None
    | Ok
        ( Cdp.Envelope.Response { id; outcome = _; session = message_session }
        | Cdp.Envelope.Malformed_response { id; session = message_session; reason = _; raw_error = _ } ) ->
      Printf.sprintf "the reply to id %d" id |> describe_when_on_session ~message_session
    | Ok (Cdp.Envelope.Event { name; params = _; session = message_session }) ->
      describe_when_on_session ~message_session name
end

module Turn_recorder = struct
  (* runs [scenario] with the number of the Lwt main loop's current turn, raised at the start of each turn *)
  let with_loop_turn_counter scenario =
    let current_turn = ref 0 in
    let hook = Lwt_main.Enter_iter_hooks.add_first (fun () -> incr current_turn) in
    Lwt.finalize
      (fun () -> scenario current_turn)
      (fun () ->
        Lwt_main.Enter_iter_hooks.remove hook;
        Lwt.return_unit)

  type t = {
    raw : string;
    loop_turn : int;
  }

  (* the transport, with each message its receive hands over pushed on [messages_newest_first] with its loop turn *)
  let record_messages ~messages_newest_first ~current_turn (transport : Cdp_lwt.Transport.t) =
    {
      transport with
      receive =
        (fun () ->
          match%lwt transport.receive () with
          | None -> Lwt.return_none
          | Some raw as message ->
            messages_newest_first := { raw; loop_turn = !current_turn } :: !messages_newest_first;
            Lwt.return message);
    }

  (* runs [scenario] on a new page of a new Chrome, with each message the connection receives recorded with its turn *)
  let with_page ~transport_kind scenario =
    with_loop_turn_counter (fun current_turn ->
      let messages_newest_first = ref [] in
      let run_on_transport transport =
        Cdp_lwt.Connection.with_connection (record_messages ~messages_newest_first ~current_turn transport)
          (fun connection ->
          let%lwt page = Browser_helpers.open_page connection in
          scenario ~messages_newest_first connection page)
      in
      match transport_kind with
      | Browser_helpers.Pipe ->
        Cdp_lwt.Chrome.with_launch (fun chrome -> run_on_transport chrome.Cdp_lwt.Chrome.transport)
      | Browser_helpers.Websocket ->
        Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
          let%lwt transport = connect_to_chrome chrome in
          run_on_transport transport))

  (* the loop turn of the newest message [is_wanted] accepts, e.g. of the newest reply for [Wire_message.is_response] *)
  let find_newest_turn ~is_wanted messages_newest_first =
    messages_newest_first
    |> List.find_map (fun { raw; loop_turn } ->
      match is_wanted raw with
      | false -> None
      | true -> Some loop_turn)
end

module Round_delivery = struct
  type t =
    | Same_turn
    | Different_turns

  (* Same_turn when both messages were found and came in one loop turn *)
  let compare_turns first_turn second_turn =
    match first_turn, second_turn with
    | None, _ | _, None -> Different_turns
    | Some first_turn, Some second_turn ->
    match first_turn = second_turn with
    | false -> Different_turns
    | true -> Same_turn

  let count_same_turn deliveries =
    deliveries
    |> List.filter (fun delivery ->
      match delivery with
      | Different_turns -> false
      | Same_turn -> true)
    |> List.length
end

let wait_round_count = 20

(* starts a console event wait, then runs console.log(round), and checks that the wait got this round's value *)
let run_wait_round connection ~session ~messages_newest_first round =
  let logged = Cdp_lwt.Connection.next_event connection ~session Cdp.Runtime.Console_api_called.event in
  let evaluated =
    Browser_helpers.evaluate connection ~session ~await_promise:false (Printf.sprintf "console.log(%d)" round)
  in
  let%lwt logged =
    Browser_helpers.fail_after ~seconds:5.0
      ~hang_message:(Printf.sprintf "round %d: the wait got no console event within 5 s" round)
      logged
  in
  let%lwt (_evaluated : Cdp.Runtime.Evaluate.result) = evaluated in
  Alcotest.(check (option int))
    (Printf.sprintf "round %d, the value the wait got" round)
    (Some round) (Console_log.get_first_int logged);
  let event_turn =
    Turn_recorder.find_newest_turn ~is_wanted:(Console_log.is_event_of ~value:round) !messages_newest_first
  in
  let reply_turn = Turn_recorder.find_newest_turn ~is_wanted:Wire_message.is_response !messages_newest_first in
  Round_delivery.compare_turns event_turn reply_turn |> Lwt.return

let test_wait_started_before_the_trigger () =
  Turn_recorder.with_page ~transport_kind:Browser_helpers.Websocket
    (fun ~messages_newest_first connection { Browser_helpers.session; target_id = _ } ->
    let%lwt () = Browser_helpers.call connection ~session Cdp.Runtime.Enable.command in
    let%lwt deliveries =
      List.init wait_round_count (fun index -> index + 1)
      |> Lwt_list.map_s (run_wait_round connection ~session ~messages_newest_first)
    in
    let same_turn_count = Round_delivery.count_same_turn deliveries in
    Printf.printf "%d of %d rounds had the event and the reply in one batch\n%!" same_turn_count wait_round_count;
    Lwt.return_unit)

type burst_close_state =
  | Waiting_for_first_event
  | Blocked_in_turn of int
  | Closing_event
  | After_closing_event

let test_close_during_a_burst () =
  Turn_recorder.with_loop_turn_counter (fun current_turn ->
    Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
      let%lwt transport = connect_to_chrome chrome in
      Cdp_lwt.Connection.with_connection transport (fun connection ->
        let%lwt { Browser_helpers.session; target_id = _ } = Browser_helpers.open_page connection in
        let%lwt () = Browser_helpers.call connection ~session Cdp.Runtime.Enable.command in
        let state = ref Waiting_for_first_event in
        let later_handler_calls = ref 0 in
        let start_console_burst () =
          Lwt.dont_wait
            (fun () ->
              Browser_helpers.evaluate connection ~session ~await_promise:false
                "for (let i = 0; i < 1000; i++) console.log(i)"
              |> Lwt.map ignore)
            (fun _closed_by_the_handler -> ())
        in
        (* starts a second burst and blocks on the first event, then closes on the first event of a later read *)
        let _unsubscribe_closer =
          Cdp_lwt.Connection.on_event connection ~session Cdp.Runtime.Console_api_called.event (fun _logged ->
            match !state with
            | Closing_event | After_closing_event -> ()
            | Waiting_for_first_event ->
              state := Blocked_in_turn !current_turn;
              start_console_burst ();
              Unix.sleepf 1.0
            | Blocked_in_turn blocked_turn ->
            match !current_turn = blocked_turn with
            | true -> ()
            | false ->
              state := Closing_event;
              Lwt.dont_wait (fun () -> Cdp_lwt.Connection.close connection) (fun _close_failure -> ()))
        in
        let _unsubscribe_counter =
          Cdp_lwt.Connection.on_event connection ~session Cdp.Runtime.Console_api_called.event (fun _logged ->
            match !state with
            | Waiting_for_first_event | Blocked_in_turn _ -> ()
            | Closing_event -> state := After_closing_event
            | After_closing_event -> incr later_handler_calls)
        in
        start_console_burst ();
        let%lwt () =
          Browser_helpers.fail_after ~seconds:20.0
            ~hang_message:"no handler closed the connection, or Connection.closed did not resolve, within 20 s"
            (Lwt.protected (Cdp_lwt.Connection.closed connection))
        in
        (match !state with
        | After_closing_event -> ()
        | Waiting_for_first_event | Blocked_in_turn _ | Closing_event ->
          Alcotest.fail "the connection closed before a handler closed it");
        Alcotest.(check int) "handler calls on events after the closing one" 0 !later_handler_calls;
        Lwt.return_unit)))

module Timed_receive = struct
  type t =
    | Received of {
        item : string option;
        loop_turn : int;
      }
    | Timed_out

  (* the item of [receive] with the loop turn it came in, or Timed_out after [seconds], which cancels [receive] *)
  let race_with_timeout ~current_turn ~seconds receive =
    Lwt.pick
      [
        receive |> Lwt.map (fun item -> Received { item; loop_turn = !current_turn });
        (let%lwt () = Lwt_unix.sleep seconds in
         Lwt.return Timed_out);
      ]

  (* the next item with the loop turn it came in, or Timed_out after [seconds] *)
  let wait_for_next ~current_turn ~seconds (transport : Cdp_lwt.Transport.t) =
    transport.receive () |> race_with_timeout ~current_turn ~seconds

  let describe outcome =
    match outcome with
    | Timed_out -> "nothing within the time limit"
    | Received { item; loop_turn = _ } -> Wire_message.describe_received_item item
end

(* "Lwt.Canceled", the exception [receive] failed with, or its item, e.g. "the reply to id 2" *)
let describe_receive_result receive =
  match%lwt receive with
  | exception Lwt.Canceled -> Lwt.return "Lwt.Canceled"
  | exception failure -> failure |> Printexc.to_string |> Lwt.return
  | item -> item |> Wire_message.describe_received_item |> Lwt.return

let send_get_version (transport : Cdp_lwt.Transport.t) ~id =
  Printf.sprintf {|{"id":%d,"method":"Browser.getVersion"}|} id |> transport.send

type pause_watch = {
  current_turn : int ref;
  mutable is_canceller_pausing : bool;
  mutable has_other_pause : bool;
}

type cancel_outcome =
  | Ended_before_cancel
  | Cancelled_in_turn of int

(* runs [scenario] with a watch that notes every pause but the canceller's own *)
let with_pause_watch scenario =
  Turn_recorder.with_loop_turn_counter (fun current_turn ->
    let watch = { current_turn; is_canceller_pausing = false; has_other_pause = false } in
    Lwt.register_pause_notifier (fun _paused_count ->
      match watch.is_canceller_pausing with
      | true -> ()
      | false -> watch.has_other_pause <- true);
    Lwt.finalize
      (fun () -> scenario watch)
      (fun () ->
        Lwt.register_pause_notifier ignore;
        Lwt.return_unit))

(* wakes first in each turn's pause phase and cancels [waiting] in the first turn where another pause was taken *)
let rec cancel_in_pause_turn watch waiting =
  watch.is_canceller_pausing <- true;
  let paused = Lwt.pause () in
  watch.is_canceller_pausing <- false;
  let%lwt () = paused in
  match Lwt.state waiting, watch.has_other_pause with
  | (Lwt.Return _ | Lwt.Fail _), _any_pause -> Lwt.return Ended_before_cancel
  | Lwt.Sleep, false -> cancel_in_pause_turn watch waiting
  | Lwt.Sleep, true ->
    Lwt.cancel waiting;
    Lwt.return (Cancelled_in_turn !(watch.current_turn))

let check_cancel_while_waiting ~current_turn (transport : Cdp_lwt.Transport.t) =
  let nothing_received = "nothing within the time limit" in
  let waiting_receive = transport.receive () in
  let%lwt waited = Timed_receive.race_with_timeout ~current_turn ~seconds:0.3 waiting_receive in
  Alcotest.(check string) "case 1, a receive with nothing queued" nothing_received (Timed_receive.describe waited);
  let%lwt () = send_get_version transport ~id:1 in
  let%lwt next = Timed_receive.wait_for_next ~current_turn ~seconds:2.0 transport in
  Alcotest.(check string) "case 1, the next receive" "the reply to id 1" (Timed_receive.describe next);
  let%lwt cancelled =
    waiting_receive
    |> describe_receive_result
    |> Browser_helpers.fail_after ~seconds:1.0
         ~hang_message:"case 1: the timed-out receive was still waiting 1 s after the next receive got the reply"
  in
  Alcotest.(check string) "case 1, the timed-out receive" "Lwt.Canceled" cancelled;
  let%lwt further = Timed_receive.wait_for_next ~current_turn ~seconds:0.3 transport in
  Alcotest.(check string) "case 1, one more receive" nothing_received (Timed_receive.describe further);
  Lwt.return_unit

type pause_cancel_attempt =
  | Reached
  | Not_reached of string

(* Reached when the next receive gets the reply in the cancel's own turn: no read came between, so it was queued *)
let try_cancel_during_pause watch (transport : Cdp_lwt.Transport.t) ~id =
  let reply = Printf.sprintf "the reply to id %d" id in
  let waiting_receive = transport.receive () in
  watch.has_other_pause <- false;
  let canceller = cancel_in_pause_turn watch waiting_receive in
  let%lwt () = send_get_version transport ~id in
  match%lwt
    Browser_helpers.fail_after ~seconds:5.0
      ~hang_message:(Printf.sprintf "case 2, id %d: no pause and no reply within 5 s" id)
      canceller
  with
  | Ended_before_cancel ->
    let%lwt received = describe_receive_result waiting_receive in
    Alcotest.(check string) (Printf.sprintf "case 2, id %d, the receive that ended before the cancel" id) reply received;
    Lwt.return (Not_reached "the receive ended before the cancel")
  | Cancelled_in_turn cancel_turn ->
    let%lwt cancelled = describe_receive_result waiting_receive in
    Alcotest.(check string) (Printf.sprintf "case 2, id %d, the cancelled receive" id) "Lwt.Canceled" cancelled;
    let%lwt next = Timed_receive.wait_for_next ~current_turn:watch.current_turn ~seconds:2.0 transport in
    (match next with
    | Timed_receive.Timed_out ->
      Alcotest.failf "case 2, id %d: the next receive got nothing within 2 s, the cancel lost the reply" id
    | Timed_receive.Received { item; loop_turn } ->
      Alcotest.(check string)
        (Printf.sprintf "case 2, id %d, the next receive" id)
        reply
        (Wire_message.describe_received_item item);
      let%lwt further = Timed_receive.wait_for_next ~current_turn:watch.current_turn ~seconds:1.0 transport in
      Alcotest.(check string)
        (Printf.sprintf "case 2, id %d, one more receive" id)
        "nothing within the time limit" (Timed_receive.describe further);
      (match loop_turn = cancel_turn with
      | false -> Lwt.return (Not_reached "the next receive got the reply in a later loop turn")
      | true -> Lwt.return Reached))

(* tries case 2 with each of [ids] until one attempt reaches it, and fails when none does *)
let rec check_cancel_during_pause watch transport ~ids ~reasons_newest_first =
  match ids with
  | [] -> Alcotest.failf "case 2 was never reached: %s" (reasons_newest_first |> List.rev |> String.concat "; ")
  | id :: later_ids ->
  match%lwt try_cancel_during_pause watch transport ~id with
  | Reached ->
    Printf.printf "case 2 reached with id %d\n%!" id;
    Lwt.return_unit
  | Not_reached reason ->
    let reasons_newest_first = Printf.sprintf "id %d: %s" id reason :: reasons_newest_first in
    check_cancel_during_pause watch transport ~ids:later_ids ~reasons_newest_first

let test_cancelled_receive () =
  with_pause_watch (fun watch ->
    Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
      let%lwt transport = connect_to_chrome chrome in
      Lwt.finalize
        (fun () ->
          let%lwt () = check_cancel_while_waiting ~current_turn:watch.current_turn transport in
          check_cancel_during_pause watch transport ~ids:[ 2; 3; 4; 5; 6; 7; 8; 9; 10; 11 ] ~reasons_newest_first:[])
        (fun () -> transport.Cdp_lwt.Transport.close ())))

(* "Lwt.Canceled", the exception connect failed with, or "the transport" *)
let describe_connect_result attempt =
  match%lwt attempt with
  | exception Lwt.Canceled -> Lwt.return "Lwt.Canceled"
  | exception failure -> failure |> Printexc.to_string |> Lwt.return
  | (_transport : Cdp_lwt.Transport.t) -> Lwt.return "the transport"

(* during the handshake connect takes no pause, so the first other pause is the one right after the handshake *)
let test_cancelled_connect () =
  with_pause_watch (fun watch ->
    Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
      let has_chained_code_run = ref false in
      watch.has_other_pause <- false;
      let attempt = connect_to_chrome chrome in
      let chained =
        let%lwt transport = attempt in
        has_chained_code_run := true;
        transport.Cdp_lwt.Transport.close ()
      in
      match%lwt
        Browser_helpers.fail_after ~seconds:5.0 ~hang_message:"no handshake within 5 s"
          (cancel_in_pause_turn watch attempt)
      with
      | Ended_before_cancel -> Alcotest.fail "connect ended before the cancel"
      | Cancelled_in_turn _cancel_turn ->
        let%lwt cancelled = describe_connect_result attempt in
        Alcotest.(check string) "the connect cancelled in the pause after the handshake" "Lwt.Canceled" cancelled;
        let%lwt () = try%lwt chained with Lwt.Canceled -> Lwt.return_unit in
        Alcotest.(check bool) "the code chained after connect ran" false !has_chained_code_run;
        Lwt.return_unit))

let two_waits_round_count = 10

module Logged_value_check = struct
  type t =
    | Got
    | Missed of string

  (* the round's [value] or what the wait got instead *)
  let check ~round ~value logged =
    match logged with
    | None -> Missed (Printf.sprintf "round %d got nothing within 2 s" round)
    | Some logged ->
    match Console_log.get_first_int logged with
    | Some logged_value when logged_value = value -> Got
    | Some logged_value -> Missed (Printf.sprintf "round %d got %d" round logged_value)
    | None -> Missed (Printf.sprintf "round %d got an event with no int" round)

  let get_missed_description logged_value_check =
    match logged_value_check with
    | Got -> None
    | Missed description -> Some description

  (* "the first wait missed the round's first value in 1 of 10 rounds: round 1 got 3", None when no round missed *)
  let describe_missed_rounds ~ordinal missed_rounds =
    match missed_rounds with
    | [] -> None
    | _first_missed :: _later_missed ->
      Printf.sprintf "the %s wait missed the round's %s value in %d of %d rounds: %s" ordinal ordinal
        (List.length missed_rounds) two_waits_round_count
        (missed_rounds |> String.concat "; ")
      |> Option.some
end

type two_waits_round = {
  first_wait_result : Logged_value_check.t;
  second_wait_result : Logged_value_check.t;
  events_delivery : Round_delivery.t;
}

(* logs 2 * round and 2 * round + 1 in one evaluate, and starts the second wait as soon as the first gets its event *)
let run_two_waits_round connection ~session ~messages_newest_first round =
  let first_value = 2 * round in
  let second_value = first_value + 1 in
  let wait_for_console_event () =
    Cdp_lwt.Connection.next_event connection ~session Cdp.Runtime.Console_api_called.event
  in
  let first_wait = wait_for_console_event () in
  Lwt.dont_wait
    (fun () ->
      Printf.sprintf "console.log(%d); console.log(%d)" first_value second_value
      |> Browser_helpers.evaluate connection ~session ~await_promise:false
      |> Lwt.map ignore)
    (fun _evaluate_failure -> ());
  (* block so Chrome's messages pile up and arrive in one read *)
  Unix.sleepf 0.3;
  let%lwt first_logged =
    Browser_helpers.fail_after ~seconds:5.0
      ~hang_message:(Printf.sprintf "round %d: the first wait got no console event within 5 s" round)
      first_wait
  in
  let second_wait = wait_for_console_event () |> Lwt.map Option.some in
  let%lwt second_logged =
    Lwt.pick
      [
        second_wait;
        (let%lwt () = Lwt_unix.sleep 2.0 in
         Lwt.return_none);
      ]
  in
  let find_value_turn value =
    Turn_recorder.find_newest_turn ~is_wanted:(Console_log.is_event_of ~value) !messages_newest_first
  in
  Lwt.return
    {
      first_wait_result = first_logged |> Option.some |> Logged_value_check.check ~round ~value:first_value;
      second_wait_result = Logged_value_check.check ~round ~value:second_value second_logged;
      events_delivery = Round_delivery.compare_turns (find_value_turn first_value) (find_value_turn second_value);
    }

let test_second_wait_after_the_first_event ~transport_kind () =
  Turn_recorder.with_page ~transport_kind
    (fun ~messages_newest_first connection { Browser_helpers.session; target_id = _ } ->
    let%lwt () = Browser_helpers.call connection ~session Cdp.Runtime.Enable.command in
    let%lwt rounds =
      List.init two_waits_round_count (fun index -> index + 1)
      |> Lwt_list.map_s (run_two_waits_round connection ~session ~messages_newest_first)
    in
    let missed_first_rounds =
      rounds
      |> List.filter_map (fun { first_wait_result; second_wait_result = _; events_delivery = _ } ->
        Logged_value_check.get_missed_description first_wait_result)
    in
    let missed_second_rounds =
      rounds
      |> List.filter_map (fun { first_wait_result = _; second_wait_result; events_delivery = _ } ->
        Logged_value_check.get_missed_description second_wait_result)
    in
    let same_turn_count =
      rounds
      |> List.map (fun { first_wait_result = _; second_wait_result = _; events_delivery } -> events_delivery)
      |> Round_delivery.count_same_turn
    in
    Printf.printf "%d of %d rounds had both events in one batch\n%!" same_turn_count two_waits_round_count;
    Printf.printf "%d of %d rounds, the first wait got the round's first value\n%!"
      (two_waits_round_count - List.length missed_first_rounds)
      two_waits_round_count;
    Printf.printf "%d of %d rounds, the second wait got the round's second value\n%!"
      (two_waits_round_count - List.length missed_second_rounds)
      two_waits_round_count;
    let misses =
      [
        Logged_value_check.describe_missed_rounds ~ordinal:"first" missed_first_rounds;
        Logged_value_check.describe_missed_rounds ~ordinal:"second" missed_second_rounds;
      ]
      |> List.filter_map Fun.id
    in
    match misses, same_turn_count with
    | _first_miss :: _later_misses, _any_count -> Alcotest.fail (misses |> String.concat "\n")
    | [], 0 -> Alcotest.fail "no round had both events in one batch, so the run tested nothing"
    | [], _at_least_one -> Lwt.return_unit)

type listen_round = {
  round : int;
  is_event_handled_at_return : bool;
  event_and_reply_delivery : Round_delivery.t;
}

let listen_round_count = 20

(* evaluates console.log("<round>"), 1 and looks, with no wait, whether the handler already has the round's event *)
let run_listen_round connection ~session ~messages_newest_first ~handled_texts_newest_first round =
  let round_text = string_of_int round in
  let evaluated =
    Printf.sprintf {|console.log("%s"), 1|} round_text
    |> Browser_helpers.evaluate connection ~session ~await_promise:false
  in
  (* block so Chrome's messages pile up and arrive in one read *)
  Unix.sleepf 0.3;
  let%lwt (_evaluated : Cdp.Runtime.Evaluate.result) = evaluated in
  let is_event_handled_at_return = List.exists (String.equal round_text) !handled_texts_newest_first in
  let is_round_event raw = Option.equal String.equal (Console_log.get_text raw) (Some round_text) in
  let event_turn = Turn_recorder.find_newest_turn ~is_wanted:is_round_event !messages_newest_first in
  let reply_turn = Turn_recorder.find_newest_turn ~is_wanted:Wire_message.is_response !messages_newest_first in
  Lwt.return
    { round; is_event_handled_at_return; event_and_reply_delivery = Round_delivery.compare_turns event_turn reply_turn }

let test_event_before_the_reply ~transport_kind () =
  Turn_recorder.with_page ~transport_kind
    (fun ~messages_newest_first connection { Browser_helpers.session; target_id = _ } ->
    let%lwt () = Browser_helpers.call connection ~session Cdp.Runtime.Enable.command in
    let handled_texts_newest_first = ref [] in
    let _unsubscribe =
      Cdp_lwt.Connection.on_event connection ~session Cdp.Runtime.Console_api_called.event (fun logged ->
        match Console_log.get_first_text logged with
        | None -> ()
        | Some logged_text -> handled_texts_newest_first := logged_text :: !handled_texts_newest_first)
    in
    let%lwt rounds =
      List.init listen_round_count (fun index -> index + 1)
      |> Lwt_list.map_s (run_listen_round connection ~session ~messages_newest_first ~handled_texts_newest_first)
    in
    let late_rounds =
      rounds
      |> List.filter_map (fun { round; is_event_handled_at_return; event_and_reply_delivery = _ } ->
        match is_event_handled_at_return with
        | true -> None
        | false -> Some (string_of_int round))
    in
    let same_turn_count =
      rounds
      |> List.map (fun { round = _; is_event_handled_at_return = _; event_and_reply_delivery } ->
        event_and_reply_delivery)
      |> Round_delivery.count_same_turn
    in
    Printf.printf "%d of %d rounds had the event and the reply in one batch\n%!" same_turn_count listen_round_count;
    Printf.printf "%d of %d rounds, the handler had the round's event when the call returned\n%!"
      (listen_round_count - List.length late_rounds)
      listen_round_count;
    match late_rounds, same_turn_count with
    | _first_late :: _later_late, _any_count ->
      Alcotest.failf "the handler had no event when the call returned, rounds %s" (String.concat ", " late_rounds)
    | [], 0 -> Alcotest.fail "no round had the event and the reply in one batch, so the run tested nothing"
    | [], _at_least_one -> Lwt.return_unit)

(* where the run's reply or event came, compared with the detach of its session *)
type detach_delivery =
  | In_the_detach_turn
  | In_an_earlier_turn
  | Not_before_the_detach

type wire_before_detach = {
  wanted_count : int;
  newest_wanted_turn : int option;
  detach_turn : int option;
}

type detach_run = {
  run : int;
  session : string;
  delivery : detach_delivery;
  failure : string option;
}

type detach_run_case =
  | Reply_run of detach_run
  | Event_run of detach_run

type session_call_outcome =
  | Answered
  | Failed_with of exn

let detach_run_count = 40

(* how many messages [is_wanted] accepts came before the detach of [session], the newest one's turn and the detach's *)
let read_wire_before_detach ~is_wanted ~session messages_newest_first =
  let rec scan wire messages =
    match messages with
    | [] -> wire
    | { Turn_recorder.raw; loop_turn } :: later_messages ->
    match Wire_message.is_detach_of ~session raw with
    | true -> { wire with detach_turn = Some loop_turn }
    | false ->
    match is_wanted raw with
    | false -> scan wire later_messages
    | true ->
      scan { wire with wanted_count = wire.wanted_count + 1; newest_wanted_turn = Some loop_turn } later_messages
  in
  messages_newest_first |> List.rev |> scan { wanted_count = 0; newest_wanted_turn = None; detach_turn = None }

let find_detach_delivery { wanted_count = _; newest_wanted_turn; detach_turn } =
  match newest_wanted_turn, detach_turn with
  | None, _ | _, None -> Not_before_the_detach
  | Some wanted_turn, Some detach_turn ->
  match wanted_turn = detach_turn with
  | false -> In_an_earlier_turn
  | true -> In_the_detach_turn

(* each message of [session] handed over after its Target.detachedFromTarget, oldest first *)
let describe_messages_after_detach ~session messages_oldest_first =
  let rec skip_to_detach messages =
    match messages with
    | [] -> []
    | { Turn_recorder.raw; loop_turn = _ } :: later_messages ->
    match Wire_message.is_detach_of ~session raw with
    | false -> skip_to_detach later_messages
    | true ->
      later_messages
      |> List.filter_map (fun { Turn_recorder.raw; loop_turn = _ } -> Wire_message.describe_on_session ~session raw)
  in
  skip_to_detach messages_oldest_first

let capture_call_outcome call =
  match%lwt call with
  | exception failure -> Lwt.return (Failed_with failure)
  | () -> Lwt.return Answered

(* starts [send_session_command] and the browser's detach of [session] with no wait in between, then waits for both *)
let send_then_detach connection ~session ~send_session_command =
  let detached_event =
    Cdp_lwt.Connection.next_event connection (Cdp.Target.Detached_from_target.event [@alert "-experimental"])
  in
  let session_call = send_session_command () |> capture_call_outcome in
  let detach_call =
    Browser_helpers.call connection
      (Cdp.Target.Detach_from_target.command (Cdp.Target.Detach_from_target.make_params ~session_id:session ()))
  in
  let%lwt () =
    detached_event
    |> Lwt.map ignore
    |> Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"no Target.detachedFromTarget within 10 s"
  in
  let%lwt () =
    Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"no reply to Target.detachFromTarget within 10 s" detach_call
  in
  Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the call on the session did not end within 10 s" session_call

(* Chrome's browser process answers Target.getTargetInfo itself, so its reply goes out just before the detach *)
let get_session_target_info connection ~session () =
  Browser_helpers.call connection ~session
    (Cdp.Target.Get_target_info.command (Cdp.Target.Get_target_info.make_params ()) [@alert "-experimental"])
  |> Lwt.map ignore

(* Chrome sends the reply before the detach, so the transport must hand it over first and the call must return it *)
let run_reply_then_detach connection ~session ~messages_newest_first run =
  let session_text = Cdp.Target.Session_id.to_string session in
  let%lwt outcome =
    send_then_detach connection ~session ~send_session_command:(get_session_target_info connection ~session)
  in
  let delivery =
    !messages_newest_first
    |> read_wire_before_detach ~is_wanted:(Wire_message.is_reply_on_session ~session:session_text) ~session:session_text
    |> find_detach_delivery
  in
  let failure =
    match delivery, outcome with
    | (In_the_detach_turn | In_an_earlier_turn), Answered -> None
    | (In_the_detach_turn | In_an_earlier_turn), Failed_with failure ->
      Some ("the reply came before the detach, but the call ended with " ^ Printexc.to_string failure)
    | Not_before_the_detach, Answered -> Some "the call returned a reply that did not come before the detach"
    | Not_before_the_detach, Failed_with failure ->
      Some
        ("the reply, which Chrome sends first, was not handed over before the detach; the call ended with "
        ^ Printexc.to_string failure)
  in
  Lwt.return (Reply_run { run; session = session_text; delivery; failure })

(* Target.setDiscoverTargets sent on the session makes the browser send Target.targetCreated on it before its reply *)
let run_event_then_detach connection ~session ~messages_newest_first run =
  let session_text = Cdp.Target.Session_id.to_string session in
  let handled_count = ref 0 in
  let _unsubscribe =
    Cdp_lwt.Connection.on_event connection ~session Cdp.Target.Target_created.event (fun _created -> incr handled_count)
  in
  let%lwt (_discover_outcome : session_call_outcome) =
    send_then_detach connection ~session ~send_session_command:(fun () ->
      Browser_helpers.call connection ~session
        (Cdp.Target.Set_discover_targets.command (Cdp.Target.Set_discover_targets.make_params ~discover:true ())))
  in
  let wire =
    read_wire_before_detach
      ~is_wanted:(Wire_message.is_event_on_session ~name:Cdp.Target.Target_created.name ~session:session_text)
      ~session:session_text !messages_newest_first
  in
  let failure =
    match wire.wanted_count, wire.wanted_count = !handled_count with
    | 0, _any_match -> Some "no Target.targetCreated, which Chrome sends first, was handed over before the detach"
    | _at_least_one, true -> None
    | _at_least_one, false ->
      Some (Printf.sprintf "%d events came before the detach, the handler got %d" wire.wanted_count !handled_count)
  in
  Lwt.return (Event_run { run; session = session_text; delivery = find_detach_delivery wire; failure })

(* attaches a new session to the page, then runs a reply case on even runs and an event case on odd runs *)
let run_detach_round connection ~target_id ~messages_newest_first run =
  let%lwt attached =
    Browser_helpers.call connection
      (Cdp.Target.Attach_to_target.command (Cdp.Target.Attach_to_target.make_params ~target_id ~flatten:true ()))
  in
  let session = attached.session_id in
  match run mod 2 with
  | 0 -> run_reply_then_detach connection ~session ~messages_newest_first run
  | _odd -> run_event_then_detach connection ~session ~messages_newest_first run

let get_detach_run run_case =
  match run_case with
  | Reply_run detach_run | Event_run detach_run -> detach_run

module Detach_tally = struct
  type t = {
    in_the_detach_turn : int;
    in_an_earlier_turn : int;
    not_before_the_detach : int;
  }

  let count_deliveries runs =
    runs
    |> List.fold_left
         (fun tally { run = _; session = _; delivery; failure = _ } ->
           match delivery with
           | In_the_detach_turn -> { tally with in_the_detach_turn = tally.in_the_detach_turn + 1 }
           | In_an_earlier_turn -> { tally with in_an_earlier_turn = tally.in_an_earlier_turn + 1 }
           | Not_before_the_detach -> { tally with not_before_the_detach = tally.not_before_the_detach + 1 })
         { in_the_detach_turn = 0; in_an_earlier_turn = 0; not_before_the_detach = 0 }

  (* "8 of 20 runs had the reply in the detach's batch, 10 in an earlier batch, 2 none before the detach" *)
  let describe ~sent ~run_count { in_the_detach_turn; in_an_earlier_turn; not_before_the_detach } =
    Printf.sprintf "%d of %d runs had the %s in the detach's batch, %d in an earlier batch, %d none before the detach"
      in_the_detach_turn run_count sent in_an_earlier_turn not_before_the_detach
end

let test_messages_before_a_detach () =
  Turn_recorder.with_page ~transport_kind:Browser_helpers.Websocket
    (fun ~messages_newest_first connection { Browser_helpers.session = _; target_id } ->
    let%lwt runs =
      List.init detach_run_count Fun.id
      |> Lwt_list.map_s (run_detach_round connection ~target_id ~messages_newest_first)
    in
    let reply_runs =
      runs
      |> List.filter_map (fun run_case ->
        match run_case with
        | Event_run _ -> None
        | Reply_run detach_run -> Some detach_run)
    in
    let event_runs =
      runs
      |> List.filter_map (fun run_case ->
        match run_case with
        | Reply_run _ -> None
        | Event_run detach_run -> Some detach_run)
    in
    let reply_tally = Detach_tally.count_deliveries reply_runs in
    let event_tally = Detach_tally.count_deliveries event_runs in
    Printf.printf "reply then detach: %s\n%!"
      (Detach_tally.describe ~sent:"reply" ~run_count:(List.length reply_runs) reply_tally);
    Printf.printf "event then detach: %s\n%!"
      (Detach_tally.describe ~sent:"events" ~run_count:(List.length event_runs) event_tally);
    (* one more reply, so a message held back behind the last run's detach is recorded too *)
    let%lwt (_version : Cdp.Browser.Get_version.result) =
      Browser_helpers.call connection Cdp.Browser.Get_version.command
    in
    let messages_oldest_first = List.rev !messages_newest_first in
    let late_messages =
      runs
      |> List.concat_map (fun run_case ->
        let { run; session; delivery = _; failure = _ } = get_detach_run run_case in
        messages_oldest_first
        |> describe_messages_after_detach ~session
        |> List.map (Printf.sprintf "run %d: %s was handed over after the detach" run))
    in
    Printf.printf "%d messages of a run's session came after its detach\n%!" (List.length late_messages);
    let run_failures =
      runs
      |> List.filter_map (fun run_case ->
        let { run; session = _; delivery = _; failure } = get_detach_run run_case in
        failure |> Option.map (Printf.sprintf "run %d: %s" run))
    in
    let failures = List.concat [ run_failures; late_messages ] in
    match failures, reply_tally.Detach_tally.in_the_detach_turn, event_tally.Detach_tally.in_the_detach_turn with
    | _first_failure :: _later_failures, _reply_count, _event_count -> Alcotest.fail (String.concat "; " failures)
    | [], 0, _event_count -> Alcotest.fail "no reply came in the detach's batch, so the reply runs tested nothing"
    | [], _reply_count, 0 -> Alcotest.fail "no event came in the detach's batch, so the event runs tested nothing"
    | [], _reply_count, _event_count -> Lwt.return_unit)

let link_count = 2000
let query_time_limit = 30.0

(* a body of 2,000 <div><a href="/i">link i</a></div>, the page chromedp's TestLargeQuery serves *)
let links_page_expression =
  Printf.sprintf
    {|document.body.innerHTML = Array.from({ length: %d }, (_, i) => `<div><a href="/${i}">link ${i}</a></div>`).join("")|}
    link_count

(* how many of [messages], oldest first, [is_counted] accepts before the first reply *)
let count_before_first_reply ~is_counted messages =
  let rec count_from ~counted messages =
    match messages with
    | [] -> counted
    | { Turn_recorder.raw; loop_turn = _ } :: later_messages ->
    match Wire_message.is_response raw with
    | true -> counted
    | false ->
    match is_counted raw with
    | false -> count_from ~counted later_messages
    | true -> count_from ~counted:(counted + 1) later_messages
  in
  count_from ~counted:0 messages

let test_reply_behind_a_burst () =
  Turn_recorder.with_page ~transport_kind:Browser_helpers.Websocket
    (fun ~messages_newest_first connection { Browser_helpers.session; target_id = _ } ->
    let session_text = Cdp.Target.Session_id.to_string session in
    let%lwt (_built : Cdp.Runtime.Evaluate.result) =
      Browser_helpers.evaluate connection ~session ~await_promise:false links_page_expression
      |> Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the page of links was not built within 10 s"
    in
    let%lwt { Cdp.Dom.Get_document.root } =
      Browser_helpers.call connection ~session (Cdp.Dom.Get_document.command (Cdp.Dom.Get_document.make_params ()))
      |> Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"no reply to DOM.getDocument within 10 s"
    in
    let handled_count = ref 0 in
    let _unsubscribe =
      Cdp_lwt.Connection.on_event connection ~session Cdp.Dom.Set_child_nodes.event (fun _set_child_nodes ->
        incr handled_count)
    in
    let earlier_message_count = List.length !messages_newest_first in
    let started_at = Unix.gettimeofday () in
    let%lwt { Cdp.Dom.Query_selector_all.node_ids } =
      Cdp_lwt.Connection.call connection ~session ~timeout:Float.infinity
        (Cdp.Dom.Query_selector_all.command
           (Cdp.Dom.Query_selector_all.make_params ~node_id:root.node_id ~selector:"a"))
      |> Browser_helpers.fail_after ~seconds:query_time_limit
           ~hang_message:(Printf.sprintf "no reply to DOM.querySelectorAll within %.0f s" query_time_limit)
    in
    let handled_at_reply = !handled_count in
    let query_seconds = Unix.gettimeofday () -. started_at in
    let events_before_reply =
      !messages_newest_first
      |> List.rev
      |> List.filteri (fun index _message -> index >= earlier_message_count)
      |> count_before_first_reply
           ~is_counted:(Wire_message.is_event_on_session ~name:Cdp.Dom.Set_child_nodes.name ~session:session_text)
    in
    Printf.printf "%d DOM.setChildNodes events came before the reply, the handler counted %d, the call took %.2f s\n%!"
      events_before_reply handled_at_reply query_seconds;
    Alcotest.(check int) "links the query found" link_count (List.length node_ids);
    Alcotest.(check int) "events the handler counted when the reply came" events_before_reply handled_at_reply;
    (match events_before_reply >= link_count with
    | true -> ()
    | false ->
      Alcotest.failf "%d DOM.setChildNodes events came before the reply, expected %d or more" events_before_reply
        link_count);
    (* a late reply the timer misses, e.g. after one loop turn that ran past the limit *)
    (match query_seconds < query_time_limit with
    | true -> ()
    | false -> Alcotest.failf "the reply took %.2f s, over %.0f s" query_seconds query_time_limit);
    let%lwt (_next : Cdp.Runtime.Evaluate.result) =
      Browser_helpers.evaluate connection ~session ~await_promise:false "1"
      |> Browser_helpers.fail_after ~seconds:10.0 ~hang_message:"the next call got no reply within 10 s"
    in
    Lwt.return_unit)

let run_tests () =
  Lwt_main.run
    (Alcotest_lwt.run "browser curl callbacks"
       [
         ( "two connects",
           [ Browser_helpers.define_test "a connect right after another connect succeeds" test_two_connects ] );
         ( "connect after a reply",
           [ Browser_helpers.define_test "a connect right after a call's reply succeeds" test_connect_after_a_reply ] );
         ( "http get from a handler",
           [
             Browser_helpers.define_test "a Curl_lwt GET started in an on_event handler gets HTTP 200"
               test_http_get_from_handler;
           ] );
         ( "messages before the close",
           [
             Browser_helpers.define_test "console messages come in order, then the end of the stream once"
               test_messages_before_the_close;
           ] );
         ( "frozen send after a reply",
           [
             Browser_helpers.define_test "a 64 MB send right after a call's reply times out while timers keep running"
               (test_frozen_send ~mode:Frozen_send_mode.After_reply);
           ] );
         ( "frozen send from a handler",
           [
             Browser_helpers.define_test "a 64 MB send from an on_event handler times out while timers keep running"
               (test_frozen_send ~mode:Frozen_send_mode.From_handler);
           ] );
         ( "wait started before the trigger",
           [
             Browser_helpers.define_test
               "a next_event wait started before its command gets the event sent with the reply"
               test_wait_started_before_the_trigger;
           ] );
         ( "close during a burst",
           [
             Browser_helpers.define_test "a close from an on_event handler stops the handlers of every later event"
               test_close_during_a_burst;
           ] );
         ( "cancelled receive",
           [
             Browser_helpers.define_test "the next receive gets the item a cancelled receive did not take, once"
               test_cancelled_receive;
           ] );
         ( "cancelled connect",
           [
             Browser_helpers.define_test
               "a connect cancelled in the pause after the handshake fails with Lwt.Canceled, and the code after it \
                does not run"
               test_cancelled_connect;
           ] );
         ( "second wait after the first event",
           [
             Browser_helpers.define_test
               "a next_event wait started when the first of two events in one read arrives gets the second"
               (test_second_wait_after_the_first_event ~transport_kind:Browser_helpers.Websocket);
           ] );
         ( "event before the reply",
           [
             Browser_helpers.define_test "an on_event handler has a call's console event when the call returns"
               (test_event_before_the_reply ~transport_kind:Browser_helpers.Websocket);
           ] );
         ( "second wait after the first event, over the pipe",
           [
             Browser_helpers.define_test
               "over the pipe, a next_event wait started when the first of two events in one read arrives gets the \
                second"
               (test_second_wait_after_the_first_event ~transport_kind:Browser_helpers.Pipe);
           ] );
         ( "event before the reply, over the pipe",
           [
             Browser_helpers.define_test
               "over the pipe, an on_event handler has a call's console event when the call returns"
               (test_event_before_the_reply ~transport_kind:Browser_helpers.Pipe);
           ] );
         ( "messages before a detach",
           [
             Browser_helpers.define_test
               "a session's reply or event that comes before its detach in one read reaches the caller"
               test_messages_before_a_detach;
           ] );
         ( "reply behind a burst",
           [
             Browser_helpers.define_test "a reply behind 2,000 events comes within 30 s, then the next call returns"
               test_reply_behind_a_burst;
           ] );
       ])

let () =
  match Sys.argv with
  | [| _program; "--frozen-send-child"; mode_argument |] ->
    mode_argument |> Frozen_send_mode.of_string |> run_frozen_send_child
  | _alcotest_arguments -> run_tests ()
