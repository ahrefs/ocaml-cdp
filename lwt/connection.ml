exception Protocol_error of Cdp.Envelope.error

exception Malformed_reply of Cdp.Envelope.malformed_response

exception Connection_closed

exception Call_timeout of string

exception Session_detached of Cdp.Target.Session_id.t

exception Target_crashed of Cdp.Target.Session_id.t option

let () =
  Printexc.register_printer (function
    | Call_timeout command_name -> Some ("Cdp_lwt.Connection.Call_timeout: " ^ command_name)
    | Protocol_error { code; message; data = _extra } ->
      Some (Printf.sprintf "Cdp_lwt.Connection.Protocol_error: %d %s" code message)
    | Malformed_reply { id; session = _; reason; raw_error } ->
      Some (Printf.sprintf "Cdp_lwt.Connection.Malformed_reply: call %d: %s: %s" id reason (Cdp.Json.show raw_error))
    | Session_detached session ->
      Some ("Cdp_lwt.Connection.Session_detached: " ^ Cdp.Target.Session_id.to_string session)
    | Target_crashed (Some session) ->
      Some ("Cdp_lwt.Connection.Target_crashed: " ^ Cdp.Target.Session_id.to_string session)
    | Target_crashed None -> Some "Cdp_lwt.Connection.Target_crashed: the page this connection is attached to"
    | _other_exception -> None)

(* what can happen to a command that was sent *)
type outcome =
  | Result of Cdp_json.t
  | Protocol_failure of Cdp.Envelope.error
  | Malformed_failure of Cdp.Envelope.malformed_response
  | Died of exn

module Waiters_by_order = Map.Make (Int)

type event_waiter = {
  (* registration number: next_event waits run first, then on_event handlers, each from the lowest *)
  order : int;
  wanted_session : string option;
  deliver : Cdp_json.t -> unit;
  abandon : exn -> unit;
  (* persistent waiters (on_event) survive delivery; one-shot (next_event) do not *)
  persistent : bool;
}

(* event name -> the waiters of one session for that event *)
type session_waiters = (string, event_waiter Waiters_by_order.t) Hashtbl.t

(* a command waiting for its reply, already sent or still queued to send *)
type pending_call = {
  session : string option;
  deliver_outcome : outcome -> unit;
}

type t = {
  transport : Transport.t;
  next_id : int ref;
  (* id -> the call waiting for that reply *)
  pending : (int, pending_call) Hashtbl.t;
  (* session -> its waiters; None holds the waiters without ~session *)
  event_waiters : (string option, session_waiters) Hashtbl.t;
  next_waiter_order : int ref;
  (* sessions whose tab crashed, until Chrome reports them reloaded or detached; None is a connection made straight to a page *)
  crashed_sessions : (string option, unit) Hashtbl.t;
  closed : unit Lwt.t;
  set_closed : unit Lwt.u;
}

let session_to_string session = Option.map Cdp.Target.Session_id.to_string session
let session_of_string session = Option.map Cdp.Target.Session_id.of_string session

(* every waiter of one session, put in front of [accumulated] *)
let collect_session_waiters session_waiters accumulated =
  Hashtbl.fold
    (fun _name waiters_by_order accumulated ->
      Waiters_by_order.fold (fun _order waiter accumulated -> waiter :: accumulated) waiters_by_order accumulated)
    session_waiters accumulated

let list_all_waiters connection =
  Hashtbl.fold
    (fun _session session_waiters accumulated -> collect_session_waiters session_waiters accumulated)
    connection.event_waiters []

let fail_everything connection ~failure =
  let calls = Hashtbl.fold (fun _id pending_call accumulated -> pending_call :: accumulated) connection.pending [] in
  let waiters = list_all_waiters connection in
  Hashtbl.reset connection.pending;
  Hashtbl.reset connection.event_waiters;
  List.iter (fun { session = _; deliver_outcome } -> deliver_outcome (Died failure)) calls;
  List.iter (fun waiter -> waiter.abandon failure) waiters

let handle_response connection ~id ~outcome =
  match Hashtbl.find_opt connection.pending id with
  | None -> () (* nobody waits for this id anymore, e.g. after a timeout or a detach *)
  | Some { session = _; deliver_outcome } ->
    Hashtbl.remove connection.pending id;
    deliver_outcome outcome

(* the next registration number, e.g. 1 for the connection's first waiter *)
let take_next_waiter_order connection =
  incr connection.next_waiter_order;
  !(connection.next_waiter_order)

let find_waiters_for_event session_waiters ~name =
  Hashtbl.find_opt session_waiters name |> Option.value ~default:Waiters_by_order.empty

(* files the waiter under its session and the event name *)
let add_waiter connection ~name waiter =
  let session_waiters =
    match Hashtbl.find_opt connection.event_waiters waiter.wanted_session with
    | Some session_waiters -> session_waiters
    | None ->
      let session_waiters = Hashtbl.create 4 in
      Hashtbl.replace connection.event_waiters waiter.wanted_session session_waiters;
      session_waiters
  in
  let waiters_by_order = find_waiters_for_event session_waiters ~name in
  Hashtbl.replace session_waiters name (Waiters_by_order.add waiter.order waiter waiters_by_order)

(* removes one waiter; drops the name when it has no waiter left, and the session when it has no name left *)
let remove_waiter connection ~name waiter =
  match Hashtbl.find_opt connection.event_waiters waiter.wanted_session with
  | None -> ()
  | Some session_waiters ->
  match Hashtbl.find_opt session_waiters name with
  | None -> ()
  | Some waiters_by_order ->
    let remaining = Waiters_by_order.remove waiter.order waiters_by_order in
    (match Waiters_by_order.is_empty remaining with
    | false -> Hashtbl.replace session_waiters name remaining
    | true -> Hashtbl.remove session_waiters name);
    (match Hashtbl.length session_waiters with
    | 0 -> Hashtbl.remove connection.event_waiters waiter.wanted_session
    | _names_left -> ())

let find_waiters_by_order connection ~session ~name =
  match Hashtbl.find_opt connection.event_waiters session with
  | None -> Waiters_by_order.empty
  | Some session_waiters -> find_waiters_for_event session_waiters ~name

(* the waiters an event reaches, oldest first: the event's session and the waiters without a session, or only the
   waiters without a session when the event has none *)
let find_delivered_waiters connection ~session ~name =
  let waiters_without_session = find_waiters_by_order connection ~session:None ~name in
  let delivered_waiters =
    match session with
    | None -> waiters_without_session
    | Some _session_name ->
      Waiters_by_order.union
        (fun _order session_waiter _same_order_never_happens -> Some session_waiter)
        (find_waiters_by_order connection ~session ~name)
        waiters_without_session
  in
  Waiters_by_order.fold (fun _order waiter accumulated -> waiter :: accumulated) delivered_waiters [] |> List.rev

(* next_event waits get the event before on_event handlers run, so a handler cannot cancel a wait the event reached *)
let handle_event connection ~name ~params ~session =
  let persistent_waiters, one_shot_waiters =
    find_delivered_waiters connection ~session ~name |> List.partition (fun waiter -> waiter.persistent)
  in
  List.iter (remove_waiter connection ~name) one_shot_waiters;
  List.iter (fun waiter -> waiter.deliver params) one_shot_waiters;
  List.iter (fun waiter -> waiter.deliver params) persistent_waiters

(* removes the session's whole table and returns its waiters *)
let take_session_waiters connection ~session =
  match Hashtbl.find_opt connection.event_waiters session with
  | None -> []
  | Some session_waiters ->
    Hashtbl.remove connection.event_waiters session;
    collect_session_waiters session_waiters []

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
  take_session_waiters connection ~session |> List.iter (fun waiter -> waiter.abandon failure)

(* clears the session's crash mark and fails its calls and waiters, e.g. when Chrome reports "session-a" detached *)
let drop_session connection ~session =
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
       | Error _not_a_cdp_message -> () (* not JSON or an unknown shape: ignore, keep the connection alive *)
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
     with _one_bad_message -> ());
    read_loop connection

let create transport =
  let closed, set_closed = Lwt.wait () in
  let connection =
    {
      transport;
      next_id = ref 0;
      pending = Hashtbl.create 32;
      event_waiters = Hashtbl.create 16;
      next_waiter_order = ref 0;
      crashed_sessions = Hashtbl.create 4;
      closed;
      set_closed;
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

(* why a new call or event wait on [session] must fail at once, e.g. its tab crashed *)
let find_refusal connection ~session =
  match is_closed connection with
  | true -> Some Connection_closed
  | false ->
  match Hashtbl.mem connection.crashed_sessions (session_to_string session) with
  | true -> Some (Target_crashed session)
  | false -> None

(* turns what happened to a sent command into the caller's typed result or error *)
let resolve_call (command : 'result Cdp.Command.t) resolve_result outcome =
  match outcome with
  | Died failure -> Lwt.wakeup_later_exn resolve_result failure
  | Protocol_failure protocol_error -> Lwt.wakeup_later_exn resolve_result (Protocol_error protocol_error)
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
        { session = session_name; deliver_outcome = resolve_call command resolve_result };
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
      {
        order = take_next_waiter_order connection;
        wanted_session = session_to_string session;
        deliver =
          (fun params ->
            match event.Cdp.Event.parse params with
            | parsed -> Lwt.wakeup_later resolve_params parsed
            | exception parse_failure -> Lwt.wakeup_later_exn resolve_params parse_failure);
        abandon = (fun failure -> Lwt.wakeup_later_exn resolve_params failure);
        persistent = false;
      }
    in
    add_waiter connection ~name:event.Cdp.Event.name waiter;
    Lwt.on_cancel params_promise (fun () -> remove_waiter connection ~name:event.Cdp.Event.name waiter);
    params_promise

let on_event connection ?session (event : 'params Cdp.Event.t) (handler : 'params -> unit) : unit -> unit =
  match find_refusal connection ~session with
  | Some _refusal -> fun () -> ()
  | None ->
    let waiter =
      {
        order = take_next_waiter_order connection;
        wanted_session = session_to_string session;
        deliver =
          (fun params ->
            match event.Cdp.Event.parse params with
            | exception _unparseable_payload -> ()
            | parsed -> try handler parsed with _handler_failed -> ());
        abandon = (fun _connection_closed -> ());
        persistent = true;
      }
    in
    add_waiter connection ~name:event.Cdp.Event.name waiter;
    fun () -> remove_waiter connection ~name:event.Cdp.Event.name waiter

(* runs the cleanup inside an Lwt callback, so failed calls' and waits' handlers run after it, as on Chrome's detach *)
let forget_session connection session =
  let forget_started, start_forget = Lwt.wait () in
  Lwt.on_success forget_started (fun () -> drop_session connection ~session:(Cdp.Target.Session_id.to_string session));
  Lwt.wakeup start_forget ()

let with_connection transport callback =
  let connection = create transport in
  Lwt.finalize (fun () -> callback connection) (fun () -> close connection)

module For_testing = struct
  let count_pending_calls connection = Hashtbl.length connection.pending
  let count_event_waiters connection ~event_name =
    Hashtbl.fold
      (fun _session session_waiters count ->
        count + (find_waiters_for_event session_waiters ~name:event_name |> Waiters_by_order.cardinal))
      connection.event_waiters 0

  let count_crashed_sessions connection = Hashtbl.length connection.crashed_sessions
  let count_all_event_waiters connection = list_all_waiters connection |> List.length
  let count_sessions_with_waiters connection = Hashtbl.length connection.event_waiters
end
