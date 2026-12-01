(* The connection: owns a transport, numbers outgoing commands, remembers
   which parser belongs to which id, and routes incoming messages — answers
   to their waiting callers, events to their subscribers. *)

(** Chrome answered the command with an error. *)
exception Protocol_error of Cdp.Envelope.error

(** Chrome answered the command, but its error could not be read; carries the raw error. *)
exception Malformed_reply of Cdp.Envelope.malformed_response

(** The transport closed; in-flight calls and event waits fail with this. A transport that died with its own error (like
    [Curl_transport.Message_too_large]) delivers that error instead. *)
exception Connection_closed

(** [call ~timeout] gave up waiting; carries the command name. *)
exception Call_timeout of string

(** The session's target detached — its tab closed; carries the session. In-flight calls and event waits on that
    session fail with this instead of hanging. *)
exception Session_detached of Cdp.Target.Session_id.t

(** The session's tab crashed; carries the session, or [None] for a connection made straight to a page. In-flight
    calls and event waits on that session fail with this, and so does every later call on it, until Chrome reports the
    tab reloaded (e.g. from its window) or detached: open a new tab instead. That reload,
    [Cdp.Inspector.Target_reloaded_after_crash], reaches only an {!on_event} without [~session]. *)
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

type event_waiter = {
  wanted_session : string option;
  deliver : Cdp_json.t -> unit;
  abandon : exn -> unit;
  (* persistent waiters (on_event) survive delivery; one-shot (next_event) do not *)
  persistent : bool;
}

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
  (* event name -> everyone waiting for its next occurrence *)
  event_waiters : (string, event_waiter) Hashtbl.t;
  (* sessions whose tab crashed, until Chrome reports them reloaded or detached; None is a connection made straight to a page *)
  crashed_sessions : (string option, unit) Hashtbl.t;
  closed : unit Lwt.t;
  set_closed : unit Lwt.u;
}

let session_to_string session = Option.map Cdp.Target.Session_id.to_string session
let session_of_string session = Option.map Cdp.Target.Session_id.of_string session

let fail_everything connection ~failure =
  let calls = Hashtbl.fold (fun _id pending_call accumulated -> pending_call :: accumulated) connection.pending [] in
  let waiters = Hashtbl.fold (fun _name waiter accumulated -> waiter :: accumulated) connection.event_waiters [] in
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

let remove_waiter connection ~name waiter =
  let remaining =
    Hashtbl.find_all connection.event_waiters name |> List.filter (fun candidate -> not (candidate == waiter))
  in
  while Hashtbl.mem connection.event_waiters name do
    Hashtbl.remove connection.event_waiters name
  done;
  List.iter (fun kept -> Hashtbl.add connection.event_waiters name kept) (List.rev remaining)

let handle_event connection ~name ~params ~session =
  let matches waiter =
    match waiter.wanted_session with
    | None -> true
    | Some wanted -> Option.equal String.equal (Some wanted) session
  in
  let all_waiters = Hashtbl.find_all connection.event_waiters name in
  match List.exists matches all_waiters with
  | false -> ()
  | true ->
    (* deliver to every match; one-shot waiters are then removed, persistent
       ones stay. find_all returns newest first; re-adding the reverse
       preserves order. *)
    let delivered = List.filter matches all_waiters in
    let remaining = List.filter (fun waiter -> (not (matches waiter)) || waiter.persistent) all_waiters in
    while Hashtbl.mem connection.event_waiters name do
      Hashtbl.remove connection.event_waiters name
    done;
    List.iter (fun waiter -> Hashtbl.add connection.event_waiters name waiter) (List.rev remaining);
    List.iter (fun waiter -> waiter.deliver params) delivered

(* an event waiter together with the event name it is filed under *)
type named_waiter = {
  name : string;
  waiter : event_waiter;
}

(* fails the session's in-flight calls and removes its event waiters, e.g. every call waiting on "session-a" *)
let fail_session connection ~session ~failure =
  let is_failed_session owner = Option.equal String.equal owner session in
  let session_call_ids =
    Hashtbl.fold
      (fun id { session = owner; deliver_outcome = _ } accumulated ->
        match is_failed_session owner with
        | false -> accumulated
        | true -> id :: accumulated)
      connection.pending []
  in
  List.iter (fun id -> handle_response connection ~id ~outcome:(Died failure)) session_call_ids;
  let session_waiters =
    Hashtbl.fold
      (fun name waiter accumulated ->
        match is_failed_session waiter.wanted_session with
        | false -> accumulated
        | true -> { name; waiter } :: accumulated)
      connection.event_waiters []
  in
  List.iter
    (fun { name; waiter } ->
      remove_waiter connection ~name waiter;
      waiter.abandon failure)
    session_waiters

(* a detached session never answers again: fail its in-flight calls and
   event waits now instead of letting them hang *)
let handle_detach connection ~params =
  match Yojson.Basic.Util.member "sessionId" params with
  | exception _params_not_an_object -> ()
  | `String detached ->
    Hashtbl.remove connection.crashed_sessions (Some detached);
    fail_session connection ~session:(Some detached)
      ~failure:(Session_detached (Cdp.Target.Session_id.of_string detached))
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

(** [create transport] starts the read loop on [transport] and returns a connection ready for {!call}. *)
let create transport =
  let closed, set_closed = Lwt.wait () in
  let connection =
    {
      transport;
      next_id = ref 0;
      pending = Hashtbl.create 32;
      event_waiters = Hashtbl.create 16;
      crashed_sessions = Hashtbl.create 4;
      closed;
      set_closed;
    }
  in
  Lwt.async (fun () -> read_loop connection);
  connection

(** A promise that resolves once the connection is closed — by {!close}, by the peer, or by a transport failure. *)
let closed connection = connection.closed

(** Close the transport. Every in-flight call and event wait fails with {!Connection_closed}, and {!closed} resolves. *)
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

(** [call connection command] sends [command] and waits for its typed result.
    - [session]: target one attached session.
    - [timeout]: seconds above 0 to wait for the send and the reply together, 180 by default; [Float.infinity] waits
      forever. On expiry raises {!Call_timeout} and drops the late response; like a cancel, a command still waiting for
      its turn to send is dropped, one already being sent still reaches Chrome.

    Failures: {!Protocol_error} — Chrome answered with an error; {!Malformed_reply} — Chrome answered with an error that
    could not be read; [Invalid_argument] — [timeout] is not above 0, or the command holds a number JSON cannot write
    (infinity or NaN), and nothing was sent; {!Session_detached} — the call's session detached; {!Target_crashed} — the
    session's tab crashed, before or during the call; {!Connection_closed} —
    the connection closed cleanly; the transport's own error (like [Curl_transport.Transport_failure]) — it died of
    one. Cancelling the returned promise stops the wait: a command still waiting for its turn to send is dropped, one
    already being sent still reaches Chrome. *)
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

(** [next_event connection event] waits for one occurrence of [event] arriving {e after} this call — subscribe first,
    then trigger. [session] filters to one session. One-shot; for every occurrence use {!on_event}. Fails with
    {!Target_crashed} or {!Session_detached} when that session's tab crashes or closes first. *)
let next_event connection ?session (event : 'params Cdp.Event.t) : 'params Lwt.t =
  match find_refusal connection ~session with
  | Some refusal -> Lwt.fail refusal
  | None ->
    let params_promise, resolve_params = Lwt.task () in
    let waiter =
      {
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
    Hashtbl.add connection.event_waiters event.Cdp.Event.name waiter;
    Lwt.on_cancel params_promise (fun () -> remove_waiter connection ~name:event.Cdp.Event.name waiter);
    params_promise

(** A persistent subscription: [handler] runs on every matching event until the returned unsubscribe function is called,
    the connection closes, or [session]'s tab closes or crashes. Payloads that fail to parse are skipped. On a closed connection this is a no-op — the
    handler never runs and the returned unsubscribe does nothing (like event listeners in every CDP client; unlike
    {!next_event}, whose promise would hang and therefore raises). *)
let on_event connection ?session (event : 'params Cdp.Event.t) (handler : 'params -> unit) : unit -> unit =
  match find_refusal connection ~session with
  | Some _refusal -> fun () -> ()
  | None ->
    let waiter =
      {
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
    Hashtbl.add connection.event_waiters event.Cdp.Event.name waiter;
    fun () -> remove_waiter connection ~name:event.Cdp.Event.name waiter

(** [with_connection transport f] runs [f] with a fresh connection and always closes it — also when [f] raises. *)
let with_connection transport callback =
  let connection = create transport in
  Lwt.finalize (fun () -> callback connection) (fun () -> close connection)
