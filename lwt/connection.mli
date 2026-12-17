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

(** The session's target detached — its tab closed; carries the session. In-flight calls and event waits on that
    session fail with this instead of hanging. *)
exception Session_detached of Cdp.Target.Session_id.t

(** The session's tab crashed; carries the session, or [None] for a connection made straight to a page. In-flight
    calls and event waits on that session fail with this, and so does every later call on it, until Chrome reports the
    tab reloaded (e.g. from its window) or detached: open a new tab instead. That reload,
    [Cdp.Inspector.Target_reloaded_after_crash], reaches only an {!on_event} without [~session] on a browser
    connection; on a connection made straight to a page, the crash removes every subscription, so it is not heard. *)
exception Target_crashed of Cdp.Target.Session_id.t option

type t

(** [create transport] starts the read loop on [transport] and returns a connection ready for {!call}. *)
val create : Transport.t -> t

(** [with_connection transport f] runs [f] with a fresh connection and always closes it — also when [f] raises. *)
val with_connection : Transport.t -> (t -> 'result Lwt.t) -> 'result Lwt.t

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
    (infinity or NaN), and nothing was sent; {!Session_detached} — the call's session detached; {!Target_crashed} — the
    session's tab crashed, before or during the call; {!Connection_closed} — the connection closed cleanly; the
    transport's own error (like [Curl_transport.Transport_failure]) — it died of one. Cancelling the returned promise
    stops the wait: a command still waiting for its turn to send is dropped, one already being sent still reaches
    Chrome. *)
val call : t -> ?session:Cdp.Target.Session_id.t -> ?timeout:float -> 'result Cdp.Command.t -> 'result Lwt.t

(** [next_event connection event] waits for one occurrence of [event] arriving {e after} this call — subscribe first,
    then trigger. [session] filters to one session. One-shot; for every occurrence use {!on_event}. Fails with
    {!Target_crashed} or {!Session_detached} when that session's tab crashes or closes first, and at once with
    {!Connection_closed} or {!Target_crashed} when the connection is already closed or the tab already crashed. An event
    that reaches this wait resolves it before any on_event handler runs, so a handler cancelling the wait on that event
    does not stop it. Code that hands the event off through its own [Lwt_stream], [Lwt_mvar] or [Lwt_mutex] before it
    waits again can miss the next event when both came in one read from the socket, so start the next wait first. *)
val next_event : t -> ?session:Cdp.Target.Session_id.t -> 'params Cdp.Event.t -> 'params Lwt.t

(** A persistent subscription: [handler] runs on every matching event until the returned unsubscribe function is called,
    the connection closes, or [session]'s tab closes or crashes (on a connection made straight to a page, a crash of
    that page ends subscriptions without [~session] too). Handlers of one event run in the order they subscribed, with
    or without [~session]. Payloads that fail to parse are skipped. On a closed connection or an already crashed tab
    this is a no-op: the handler never runs and the returned unsubscribe does nothing. *)
val on_event : t -> ?session:Cdp.Target.Session_id.t -> 'params Cdp.Event.t -> ('params -> unit) -> unit -> unit

(** [forget_session connection session] drops what the connection holds for [session], as when Chrome reports it
    detached: its in-flight calls and {!next_event} waits fail with {!Session_detached}, its {!on_event} handlers stop,
    and a crash mark on it is cleared. It sends nothing to Chrome. A later call or wait on [session] is not refused. *)
val forget_session : t -> Cdp.Target.Session_id.t -> unit

(**/**)

(** Read-only counts for this library's own tests; not part of the stable API. *)
module For_testing : sig
  val count_pending_calls : t -> int
  val count_event_waiters : t -> event_name:string -> int
  val count_crashed_sessions : t -> int
  val count_all_event_waiters : t -> int
  val count_sessions_with_waiters : t -> int
end
