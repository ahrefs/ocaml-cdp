(** A CDP connection over a {!Transport.t}: numbers outgoing commands, hands each answer to its caller and each event to
    its subscribers. Make one with {!create} or {!with_connection}. *)

(** A command Chrome refused: its name (e.g. ["Page.navigate"]), the session it was sent on ([None] for the
    connection's own target), and Chrome's error. *)
type protocol_error = {
  command_name : string;
  session : Cdp.Target.Session_id.t option;
  error : Cdp.Envelope.error;
}

(** Chrome answered the command with an error. *)
exception Protocol_error of protocol_error

(** Chrome answered the command, but its error could not be read; carries the raw error. *)
exception Malformed_reply of Cdp.Envelope.malformed_response

(** The transport closed; in-flight calls and event waits fail with this. A transport that died with its own error (like
    [Curl_transport.Message_too_large]) delivers that error instead. *)
exception Connection_closed

(** [call ~timeout] gave up waiting; carries the command name. *)
exception Call_timeout of string

(** The session's target detached (its tab closed), or the program forgot the session with {!forget_session};
    carries the session. In-flight calls and event waits on that session fail with this, and so does every later call
    or wait on it. The connection remembers the last 4,096 such sessions. A call on an older one goes to Chrome, which
    fails it with {!Protocol_error}, and a wait on it is not refused. *)
exception Session_detached of Cdp.Target.Session_id.t

(** The session's tab crashed; carries the session, or [None] for a connection made straight to a page. In-flight
    calls and event waits on that session fail with this, and so does every later call on it, until Chrome reports the
    tab reloaded (e.g. from its window) or detached: open a new tab instead. That reload,
    [Cdp.Inspector.Target_reloaded_after_crash], reaches only an {!on_event} without [~session] on a browser
    connection; on a connection made straight to a page, the crash removes every subscription, so it is not heard. *)
exception Target_crashed of Cdp.Target.Session_id.t option

type t

(** Something the connection dropped instead of delivering. The read loop goes on after each. *)
type dropped =
  | Handler_raised of {
      event_name : string;
      session : Cdp.Target.Session_id.t option;
      exn : exn;
      backtrace : Printexc.raw_backtrace;
    }
    (** An {!on_event} handler raised. It stays subscribed, and the next handlers of the event still run. The
        backtrace is empty unless the program called [Printexc.record_backtrace true]. *)
  | Event_not_parsed of {
      event_name : string;
      session : Cdp.Target.Session_id.t option;
      params : Cdp.Json.t;
      exn : exn;
    }  (** The event's params did not parse for one {!on_event} handler, which did not run. One value per handler. *)
  | Message_not_read of {
      reason : string;
      message : string;
    }
    (** A message that is not JSON, is nested too deeply, or is neither a reply nor an event; [message] is all of it. *)
  | Message_not_handled of {
      exn : exn;
      backtrace : Printexc.raw_backtrace;
      message : string;
    }  (** Handling a readable message raised. Only a bug in cdp-lwt does this. *)

(** One line about [dropped], e.g.
    ["Cdp_lwt.Connection: an on_event handler of Page.loadEventFired on session 8E2C5D1A raised Not_found"]. The
    reason, the raw message and an exception's text are each cut to 200 bytes, and control characters are escaped,
    C1 ones in UTF-8 too. *)
val dropped_to_string : dropped -> string

(** [create transport] starts the read loop on [transport] and returns a connection ready for {!call}.
    [on_dropped] gets each {!dropped} value. Without it, the connection writes [dropped_to_string] of the first drop of
    each kind and event name to stderr, and says that later ones are not printed; a failed write is ignored. Pass
    [ignore] for silence. An exception from [on_dropped] goes to [Lwt.async_exception_hook]: Lwt's default hook prints
    it and exits the program, so the read loop goes on only when the program has set its own hook. *)
val create : ?on_dropped:(dropped -> unit) -> Transport.t -> t

(** [with_connection transport f] runs [f] with a fresh connection and always closes it, also when [f] raises.
    [on_dropped] is as in {!create}. *)
val with_connection : ?on_dropped:(dropped -> unit) -> Transport.t -> (t -> 'result Lwt.t) -> 'result Lwt.t

(** A promise that resolves once the connection is closed — by {!close}, by the peer, or by a transport failure. *)
val closed : t -> unit Lwt.t

(** [true] once the connection is closed, i.e. {!closed} has resolved. *)
val is_closed : t -> bool

(** Close the transport. Every in-flight call and event wait fails with {!Connection_closed}, and {!closed} resolves. *)
val close : t -> unit Lwt.t

(** Seconds {!call} waits when no [~timeout] is given: 180. *)
val default_call_timeout : float

(** [call connection command] sends [command] and waits for its typed result.
    - [session]: target one attached session.
    - [timeout]: seconds above 0 to wait for the send and the reply together, 180 by default; [Float.infinity] waits
      forever. On expiry raises {!Call_timeout} and drops the late response; like a cancel, a command still waiting for
      its turn to send is dropped, one already being sent still reaches Chrome.

    Failures: {!Protocol_error} — Chrome answered with an error; {!Malformed_reply} — Chrome answered with an error that
    could not be read; [Invalid_argument] — [timeout] is not above 0, or the command holds a number JSON cannot write
    (infinity or NaN), and nothing was sent; {!Session_detached} — the call's session detached or was forgotten, before
    or during the call; {!Target_crashed} — the session's tab crashed, before or during the call; {!Connection_closed} —
    the connection closed cleanly; the transport's own error (like [Curl_transport.Transport_failure]) — it died of one.
    Cancelling the returned promise stops the wait: a command still waiting for its turn to send is dropped, one already
    being sent still reaches Chrome. *)
val call : t -> ?session:Cdp.Target.Session_id.t -> ?timeout:float -> 'result Cdp.Command.t -> 'result Lwt.t

(** [next_event connection event] waits for one occurrence of [event] arriving {e after} this call — subscribe first,
    then trigger. [session] filters to one session. One-shot; for every occurrence use {!on_event}. Fails with
    {!Target_crashed} or {!Session_detached} when that session's tab crashes or closes first, and at once with
    {!Connection_closed}, {!Target_crashed} or {!Session_detached} when the connection is already closed, the tab
    already crashed, or the session already detached or was forgotten. An event that reaches this wait resolves it
    before any on_event handler runs, so a handler cancelling the wait on that event does not stop it. Code that hands
    the event off through its own [Lwt_stream], [Lwt_mvar] or [Lwt_mutex] before it waits again can miss the next event
    when both came in one read from the socket, so start the next wait first. *)
val next_event : t -> ?session:Cdp.Target.Session_id.t -> 'params Cdp.Event.t -> 'params Lwt.t

(** A persistent subscription: [handler] runs on every matching event until the returned unsubscribe function is called,
    the connection closes, or [session]'s tab closes or crashes (on a connection made straight to a page, a crash of
    that page ends subscriptions without [~session] too). Handlers of one event run in the order they subscribed, with
    or without [~session]. A payload that fails to parse, or a handler that raises, is reported to the connection's
    [on_dropped]; the handler stays subscribed. On a closed connection, an already crashed tab, or a session that
    already detached or was forgotten, this is a no-op: the handler never runs and the returned unsubscribe does
    nothing. *)
val on_event : t -> ?session:Cdp.Target.Session_id.t -> 'params Cdp.Event.t -> ('params -> unit) -> unit -> unit

(** [forget_session connection session] treats [session] as closed, as when Chrome reports it detached: its in-flight
    calls and {!next_event} waits fail with {!Session_detached}, its {!on_event} handlers stop, and a crash mark on it
    is cleared. From then on, a call or a wait on [session] fails at once with {!Session_detached}, and {!on_event} on
    it does nothing. It sends nothing to Chrome. To stop one handler and keep the session, call the unsubscribe
    function that {!on_event} returned. *)
val forget_session : t -> Cdp.Target.Session_id.t -> unit

(**/**)

(** Read-only counts for this library's own tests; not part of the stable API. *)
module For_testing : sig
  val count_pending_calls : t -> int
  val count_event_waiters : t -> event_name:string -> int
  val count_crashed_sessions : t -> int
  val count_detached_sessions : t -> int
  val count_all_event_waiters : t -> int
  val count_sessions_with_waiters : t -> int
end
