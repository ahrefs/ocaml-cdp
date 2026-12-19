type protocol_error = {
  command_name : string;
  session : Cdp.Target.Session_id.t option;
  error : Cdp.Envelope.error;
}

exception Protocol_error of protocol_error

exception Malformed_reply of Cdp.Envelope.malformed_response

exception Connection_closed

exception Call_timeout of string

exception Session_detached of Cdp.Target.Session_id.t

exception Target_crashed of Cdp.Target.Session_id.t option

(* " on session 8E2C5D1A", or "" for no session *)
let format_session_part session =
  match session with
  | None -> ""
  | Some session_id -> " on session " ^ Cdp.Target.Session_id.to_string session_id

(* "; data: \"Failed to deserialize params.url\"" with the data as JSON, or "" when Chrome sent no data *)
let format_data_part data =
  match data with
  | None -> ""
  | Some chrome_data -> "; data: " ^ Cdp.Json.show chrome_data

let () =
  Printexc.register_printer (function
    | Call_timeout command_name -> Some ("Cdp_lwt.Connection.Call_timeout: " ^ command_name)
    | Protocol_error { command_name; session; error = { code; message; data } } ->
      Some
        (Printf.sprintf "Cdp_lwt.Connection.Protocol_error: %s%s: %d %s%s" command_name (format_session_part session)
           code message (format_data_part data))
    | Malformed_reply { id; session = _; reason; raw_error } ->
      Some (Printf.sprintf "Cdp_lwt.Connection.Malformed_reply: call %d: %s: %s" id reason (Cdp.Json.show raw_error))
    | Session_detached session ->
      Some ("Cdp_lwt.Connection.Session_detached: " ^ Cdp.Target.Session_id.to_string session)
    | Target_crashed (Some session) ->
      Some ("Cdp_lwt.Connection.Target_crashed: " ^ Cdp.Target.Session_id.to_string session)
    | Target_crashed None -> Some "Cdp_lwt.Connection.Target_crashed: the page this connection is attached to"
    | _other_exception -> None)

type dropped =
  | Handler_raised of {
      event_name : string;
      session : Cdp.Target.Session_id.t option;
      exn : exn;
      backtrace : Printexc.raw_backtrace;
    }
  | Event_not_parsed of {
      event_name : string;
      session : Cdp.Target.Session_id.t option;
      params : Cdp.Json.t;
      exn : exn;
    }
  | Message_not_read of {
      reason : string;
      message : string;
    }
  | Message_not_handled of {
      exn : exn;
      backtrace : Printexc.raw_backtrace;
      message : string;
    }

let max_shown_bytes = 200

(* the first 200 bytes and "... (300 bytes)" for a text of 300 bytes; a text of 200 bytes or less stays whole *)
let cut_text text =
  match String.length text <= max_shown_bytes with
  | true -> text
  | false -> Printf.sprintf "%s... (%d bytes)" (String.sub text 0 max_shown_bytes) (String.length text)

(* "\n", "\r", "\t", "\x1b" for ESC, "\x7f" for DEL, "\xc2\x9b" for the UTF-8 form of U+009B; other bytes as they are *)
let escape_control_characters text =
  let starts_c1_character index =
    index >= 0
    && index + 1 < String.length text
    && Char.equal text.[index] '\xc2'
    && Char.code text.[index + 1] >= 0x80
    && Char.code text.[index + 1] <= 0x9f
  in
  let escaped = Buffer.create (String.length text) in
  let add_hex_escape byte = Printf.bprintf escaped "\\x%02x" (Char.code byte) in
  String.iteri
    (fun index byte ->
      match byte with
      | '\n' -> Buffer.add_string escaped "\\n"
      | '\r' -> Buffer.add_string escaped "\\r"
      | '\t' -> Buffer.add_string escaped "\\t"
      | '\x00' .. '\x1f' | '\x7f' -> add_hex_escape byte
      | _printable_or_non_ascii ->
      match starts_c1_character index || starts_c1_character (index - 1) with
      | true -> add_hex_escape byte
      | false -> Buffer.add_char escaped byte)
    text;
  Buffer.contents escaped

(* one line per kind, texts of scenario 4; cut_text on each outside part, then escape_control_characters on the whole *)
let dropped_to_string dropped =
  let format_exception exn = exn |> Printexc.to_string |> cut_text in
  (match dropped with
    | Handler_raised { event_name; session; exn; backtrace = _ } ->
      Printf.sprintf "Cdp_lwt.Connection: an on_event handler of %s%s raised %s" event_name
        (format_session_part session) (format_exception exn)
    | Event_not_parsed { event_name; session; params = _; exn } ->
      Printf.sprintf "Cdp_lwt.Connection: %s%s did not parse for an on_event handler: %s" event_name
        (format_session_part session) (format_exception exn)
    | Message_not_read { reason; message } ->
      Printf.sprintf "Cdp_lwt.Connection: dropped a message: %s; message: %s" (cut_text reason) (cut_text message)
    | Message_not_handled { exn; backtrace = _; message } ->
      Printf.sprintf "Cdp_lwt.Connection: handling a message raised %s; message: %s" (format_exception exn)
        (cut_text message))
  |> escape_control_characters

(* what can happen to a command that was sent *)
type outcome =
  | Result of Cdp_json.t
  | Protocol_failure of Cdp.Envelope.error
  | Malformed_failure of Cdp.Envelope.malformed_response
  | Died of exn

(* a command waiting for its reply, already sent or still queued to send *)
type pending_call = {
  session : string option;
  deliver_outcome : outcome -> unit;
}

let max_detached_sessions = 4_096

(* session ids that are gone, the last 4,096, e.g. "8E2C5D1A" once its tab closed or forget_session dropped it *)
type detached_sessions = {
  members : (string, unit) Hashtbl.t;
  oldest_first : string Queue.t;
}

type t = {
  transport : Transport.t;
  next_id : int ref;
  (* id -> the call waiting for that reply *)
  pending : (int, pending_call) Hashtbl.t;
  event_waiters : Event_waiters.t;
  (* sessions whose tab crashed, until Chrome reports them reloaded or detached; None is a connection made straight to a page *)
  crashed_sessions : (string option, unit) Hashtbl.t;
  detached_sessions : detached_sessions;
  closed : unit Lwt.t;
  set_closed : unit Lwt.u;
  (* the program's on_dropped, or the default when it passed none, behind guard_hook *)
  report_dropped : dropped -> unit;
}

let session_to_string session = Option.map Cdp.Target.Session_id.to_string session
let session_of_string session = Option.map Cdp.Target.Session_id.of_string session

let fail_everything connection ~failure =
  let calls = Hashtbl.fold (fun _id pending_call accumulated -> pending_call :: accumulated) connection.pending [] in
  let waiters = Event_waiters.take_all connection.event_waiters in
  let { members; oldest_first } = connection.detached_sessions in
  Hashtbl.reset connection.pending;
  Hashtbl.reset members;
  Queue.clear oldest_first;
  List.iter (fun { session = _; deliver_outcome } -> deliver_outcome (Died failure)) calls;
  List.iter (fun waiter -> waiter.Event_waiters.abandon failure) waiters

let handle_response connection ~id ~outcome =
  match Hashtbl.find_opt connection.pending id with
  | None -> () (* nobody waits for this id anymore, e.g. after a timeout or a detach *)
  | Some { session = _; deliver_outcome } ->
    Hashtbl.remove connection.pending id;
    deliver_outcome outcome

(* next_event waits get the event before on_event handlers run, so a handler cannot cancel a wait the event reached *)
let handle_event connection ~name ~params ~session =
  let { Event_waiters.waits; handlers } =
    Event_waiters.take_delivered connection.event_waiters ~session ~event_name:name
  in
  let deliver_params waiter = waiter.Event_waiters.deliver ~event_session:session params in
  List.iter deliver_params waits;
  List.iter deliver_params handlers

(* fails the session's in-flight calls and removes its event waiters, e.g. every call waiting on "session-a" *)
let fail_session connection ~session ~failure =
  let session_call_ids =
    Hashtbl.fold
      (fun id { session = owner; deliver_outcome = _ } accumulated ->
        match Option.equal String.equal owner session with
        | false -> accumulated
        | true -> id :: accumulated)
      connection.pending []
  in
  List.iter (fun id -> handle_response connection ~id ~outcome:(Died failure)) session_call_ids;
  Event_waiters.take_session connection.event_waiters ~session
  |> List.iter (fun waiter -> waiter.Event_waiters.abandon failure)

(* adds [session] unless it is already there; past 4,096, drops the oldest, e.g. the first session that detached *)
let remember_detached_session connection ~session =
  let { members; oldest_first } = connection.detached_sessions in
  match Hashtbl.mem members session with
  | true -> ()
  | false ->
    Hashtbl.replace members session ();
    Queue.push session oldest_first;
    (match Queue.length oldest_first > max_detached_sessions with
    | false -> ()
    | true -> Queue.pop oldest_first |> Hashtbl.remove members)

(* remembers the session, then clears its crash mark, then fails its calls and waiters with Session_detached *)
let drop_session connection ~session =
  remember_detached_session connection ~session;
  Hashtbl.remove connection.crashed_sessions (Some session);
  fail_session connection ~session:(Some session) ~failure:(Session_detached (Cdp.Target.Session_id.of_string session))

(* a detached session never answers again: fail its in-flight calls and
   event waits now instead of letting them hang *)
let handle_detach connection ~params =
  match Yojson.Basic.Util.member "sessionId" params with
  | exception _params_not_an_object -> ()
  | `String detached -> drop_session connection ~session:detached
  | _no_session_field -> ()

(* the events that change a session's state, e.g. "Inspector.targetCrashed" is Target_crashed_event *)
type session_change =
  | Detached_from_target_event
  | Target_crashed_event
  | Target_reloaded_after_crash_event
  | Other_event

type session_change_by_name = {
  event_name : string;
  session_change : session_change;
}

let session_changes_by_name =
  [
    {
      event_name = Cdp.Target.Detached_from_target.name [@alert "-experimental"];
      session_change = Detached_from_target_event;
    };
    { event_name = Cdp.Inspector.Target_crashed.name [@alert "-experimental"]; session_change = Target_crashed_event };
    {
      event_name = Cdp.Inspector.Target_reloaded_after_crash.name [@alert "-experimental"];
      session_change = Target_reloaded_after_crash_event;
    };
  ]

let find_session_change name =
  match
    List.find_opt (fun { event_name; session_change = _ } -> String.equal event_name name) session_changes_by_name
  with
  | None -> Other_event
  | Some { event_name = _; session_change } -> session_change

let stop connection ~failure =
  fail_everything connection ~failure;
  Lwt.wakeup_later connection.set_closed ();
  Lwt.return_unit

let rec read_loop connection =
  match%lwt connection.transport.Transport.receive () with
  | exception transport_failure -> stop connection ~failure:transport_failure
  | None -> stop connection ~failure:Connection_closed
  | Some raw ->
    (try
       match Cdp.Envelope.parse_string raw with
       | Error reason -> connection.report_dropped (Message_not_read { reason; message = raw })
       | Ok (Response { id; outcome = Ok result_json; session = _ignored }) ->
         handle_response connection ~id ~outcome:(Result result_json)
       | Ok (Response { id; outcome = Error protocol_error; session = _ignored }) ->
         handle_response connection ~id ~outcome:(Protocol_failure protocol_error)
       | Ok (Malformed_response malformed) ->
         handle_response connection ~id:malformed.id ~outcome:(Malformed_failure malformed)
       | Ok (Event { name; params; session }) ->
         let session_change = find_session_change name in
         (* the session's state changes before subscribers hear the event, so a call they make sees the new state *)
         (match session_change with
         | Other_event -> ()
         | Detached_from_target_event -> handle_detach connection ~params
         | Target_crashed_event -> Hashtbl.replace connection.crashed_sessions session ()
         | Target_reloaded_after_crash_event -> Hashtbl.remove connection.crashed_sessions session);
         handle_event connection ~name ~params ~session;
         (* subscribers hear the crash, then the crashed session's waits fail *)
         (match session_change with
         | Detached_from_target_event | Target_reloaded_after_crash_event | Other_event -> ()
         | Target_crashed_event ->
           fail_session connection ~session ~failure:(Target_crashed (session_of_string session)))
     with handling_failure ->
       let backtrace = Printexc.get_raw_backtrace () in
       connection.report_dropped (Message_not_handled { exn = handling_failure; backtrace; message = raw }));
    read_loop connection

(* what the default printer remembers it printed on one connection; the session does not count *)
type printed_drop =
  | Printed_handler_raised of string (* the event name *)
  | Printed_event_not_parsed of string
  | Printed_message_not_read
  | Printed_message_not_handled

let find_printed_drop dropped =
  match dropped with
  | Handler_raised { event_name; session = _; exn = _; backtrace = _ } -> Printed_handler_raised event_name
  | Event_not_parsed { event_name; session = _; params = _; exn = _ } -> Printed_event_not_parsed event_name
  | Message_not_read { reason = _; message = _ } -> Printed_message_not_read
  | Message_not_handled { exn = _; backtrace = _; message = _ } -> Printed_message_not_handled

(* a new printer for one connection: the first drop of each printed_drop goes to stderr with
   "; later drops like this one on this connection are not printed", through prerr_endline, which writes and flushes
   at once; the catch around it ignores a Sys_error or a Sys_blocked_io from the write or the flush *)
let make_default_printer () =
  let printed_drops = Hashtbl.create 8 in
  fun dropped ->
    let printed_drop = find_printed_drop dropped in
    match Hashtbl.mem printed_drops printed_drop with
    | true -> ()
    | false ->
      Hashtbl.replace printed_drops printed_drop ();
      let printed_line = dropped_to_string dropped ^ "; later drops like this one on this connection are not printed" in
      (match prerr_endline printed_line with
      | () -> ()
      | exception (Sys_error _ | Sys_blocked_io) -> ())

(* calls on_dropped; an exception from it goes to !Lwt.async_exception_hook, whose default exits the program *)
let guard_hook on_dropped dropped =
  match on_dropped dropped with
  | () -> ()
  | exception hook_failure -> !Lwt.async_exception_hook hook_failure

let create ?on_dropped transport =
  let closed, set_closed = Lwt.wait () in
  let report_dropped =
    (match on_dropped with
      | None -> make_default_printer ()
      | Some program_on_dropped -> program_on_dropped)
    |> guard_hook
  in
  let connection =
    {
      transport;
      next_id = ref 0;
      pending = Hashtbl.create 32;
      event_waiters = Event_waiters.create ();
      crashed_sessions = Hashtbl.create 4;
      detached_sessions = { members = Hashtbl.create 16; oldest_first = Queue.create () };
      closed;
      set_closed;
      report_dropped;
    }
  in
  Lwt.async (fun () -> read_loop connection);
  connection

let closed connection = connection.closed

let close connection =
  (* the transport signals the read loop with a final None, which fails the
     in-flight calls and event waits and resolves [closed] *)
  connection.transport.Transport.close ()

let default_call_timeout = 180.

(* the timer starts before [start] runs, so time [start] spends before its first pause counts too *)
let with_timeout ~timeout ~command_name start =
  match Float.is_finite timeout with
  | false -> start () (* explicit opt-out: ~timeout:Float.infinity — no timer armed *)
  | true ->
    let expired =
      let%lwt () = Lwt_unix.sleep timeout in
      Lwt.fail (Call_timeout command_name)
    in
    let waiting = Lwt.apply start () in
    Lwt.pick [ waiting; expired ]

let is_closed connection =
  match Lwt.state connection.closed with
  | Lwt.Return () -> true
  | Lwt.Sleep -> false
  | Lwt.Fail _never_fails -> false

(* true when the session is gone, e.g. session "8E2C5D1A" once its tab closed; false for a live one *)
let is_detached_session connection session_id =
  session_id |> Cdp.Target.Session_id.to_string |> Hashtbl.mem connection.detached_sessions.members

(* why a new call or event wait on [session] must fail at once, e.g. its tab closed or crashed *)
let find_refusal connection ~session =
  match is_closed connection with
  | true -> Some Connection_closed
  | false ->
  match session with
  | Some session_id when is_detached_session connection session_id -> Some (Session_detached session_id)
  | _not_detached_session ->
  match Hashtbl.mem connection.crashed_sessions (session_to_string session) with
  | true -> Some (Target_crashed session)
  | false -> None

(* turns what happened to a sent command into the caller's typed result or error *)
let resolve_call (command : 'result Cdp.Command.t) ~session resolve_result outcome =
  match outcome with
  | Died failure -> Lwt.wakeup_later_exn resolve_result failure
  | Protocol_failure protocol_error ->
    Lwt.wakeup_later_exn resolve_result
      (Protocol_error { command_name = command.Cdp.Command.name; session; error = protocol_error })
  | Malformed_failure malformed -> Lwt.wakeup_later_exn resolve_result (Malformed_reply malformed)
  | Result result_json ->
  match command.Cdp.Command.parse result_json with
  | parsed -> Lwt.wakeup_later resolve_result parsed
  | exception parse_failure -> Lwt.wakeup_later_exn resolve_result parse_failure

let call connection ?session ?(timeout = default_call_timeout) (command : 'result Cdp.Command.t) : 'result Lwt.t =
  (* seconds above 0, or Float.infinity; NaN fails the comparison *)
  match timeout > 0. with
  | false ->
    let reason = Printf.sprintf "timeout must be seconds above 0 or Float.infinity, got %g" timeout in
    Lwt.fail (Invalid_argument (Printf.sprintf "Cdp_lwt.Connection.call %s: %s" command.Cdp.Command.name reason))
  | true ->
  match find_refusal connection ~session with
  | Some refusal -> Lwt.fail refusal
  | None ->
    let session_name = session_to_string session in
    incr connection.next_id;
    let id = !(connection.next_id) in
    let request = Cdp.Envelope.build_request ~id ?session:session_name command in
    (* a command holding infinity or NaN fails here, before it is registered or sent *)
    (match Yojson.Basic.to_string request with
    | exception Yojson.Json_error reason ->
      Lwt.fail (Invalid_argument (Printf.sprintf "Cdp_lwt.Connection.call %s: %s" command.Cdp.Command.name reason))
    | request_text ->
      (* Lwt.task, not Lwt.wait: callers may Lwt.cancel the returned promise *)
      let result_promise, resolve_result = Lwt.task () in
      Hashtbl.replace connection.pending id
        { session = session_name; deliver_outcome = resolve_call command ~session resolve_result };
      (* any failure, including a failed send, a timeout or a cancel, removes the pending entry *)
      (try%lwt
         with_timeout ~timeout ~command_name:command.Cdp.Command.name (fun () ->
           let sent_then_answered =
             match%lwt connection.transport.Transport.send request_text with
             | exception Transport.Closed -> Lwt.fail Connection_closed
             | () -> result_promise
           in
           (* a detach or a dead connection fails the call at once, even while its send still waits; choose, not pick,
              so a reply never cancels a send *)
           Lwt.choose [ sent_then_answered; result_promise ])
       with failure ->
         Hashtbl.remove connection.pending id;
         Lwt.fail failure))

let next_event connection ?session (event : 'params Cdp.Event.t) : 'params Lwt.t =
  match find_refusal connection ~session with
  | Some refusal -> Lwt.fail refusal
  | None ->
    let params_promise, resolve_params = Lwt.task () in
    let waiter =
      Event_waiters.add connection.event_waiters ~session:(session_to_string session) ~event_name:event.Cdp.Event.name
        ~kind:Event_waiters.One_shot
        ~deliver:(fun ~event_session:_ params ->
          match event.Cdp.Event.parse params with
          | parsed -> Lwt.wakeup_later resolve_params parsed
          | exception parse_failure -> Lwt.wakeup_later_exn resolve_params parse_failure)
        ~abandon:(fun failure -> Lwt.wakeup_later_exn resolve_params failure)
    in
    Lwt.on_cancel params_promise (fun () -> Event_waiters.remove connection.event_waiters waiter);
    params_promise

let on_event connection ?session (event : 'params Cdp.Event.t) (handler : 'params -> unit) : unit -> unit =
  match find_refusal connection ~session with
  | Some _refusal -> fun () -> ()
  | None ->
    let waiter =
      Event_waiters.add connection.event_waiters ~session:(session_to_string session) ~event_name:event.Cdp.Event.name
        ~kind:Event_waiters.Persistent
        ~deliver:(fun ~event_session params ->
          match event.Cdp.Event.parse params with
          | exception parse_failure ->
            connection.report_dropped
              (Event_not_parsed
                 {
                   event_name = event.Cdp.Event.name;
                   session = session_of_string event_session;
                   params;
                   exn = parse_failure;
                 })
          | parsed ->
          match handler parsed with
          | () -> ()
          | exception handler_failure ->
            let backtrace = Printexc.get_raw_backtrace () in
            connection.report_dropped
              (Handler_raised
                 {
                   event_name = event.Cdp.Event.name;
                   session = session_of_string event_session;
                   exn = handler_failure;
                   backtrace;
                 }))
        ~abandon:(fun _connection_closed -> ())
    in
    fun () -> Event_waiters.remove connection.event_waiters waiter

(* runs the cleanup inside an Lwt callback, so failed calls' and waits' handlers run after it, as on Chrome's detach *)
let forget_session connection session =
  let forget_started, start_forget = Lwt.wait () in
  Lwt.on_success forget_started (fun () ->
    match is_closed connection with
    | true -> ()
    | false -> drop_session connection ~session:(Cdp.Target.Session_id.to_string session));
  Lwt.wakeup start_forget ()

let with_connection ?on_dropped transport callback =
  let connection = create ?on_dropped transport in
  Lwt.finalize (fun () -> callback connection) (fun () -> close connection)

module For_testing = struct
  let count_pending_calls connection = Hashtbl.length connection.pending
  let count_event_waiters connection ~event_name = Event_waiters.count_waiters connection.event_waiters ~event_name

  let count_crashed_sessions connection = Hashtbl.length connection.crashed_sessions
  let count_detached_sessions connection = Hashtbl.length connection.detached_sessions.members
  let count_all_event_waiters connection = Event_waiters.count_all_waiters connection.event_waiters
  let count_sessions_with_waiters connection = Event_waiters.count_sessions_with_waiters connection.event_waiters
end
