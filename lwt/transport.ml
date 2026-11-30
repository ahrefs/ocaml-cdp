(** [send] on a transport that already closed. A transport that died with its own error fails [send] with that error
    instead. *)
exception Closed

(** A transport is anything that moves whole text messages in both directions. The connection logic is written against
    this record, so tests drive it with an in-memory fake and production uses the libcurl WebSocket. *)
type t = {
  send : string -> unit Lwt.t;
    (** sends the message whole or not at all, even when the returned promise is cancelled. Each call returns its own
        promise: a call's timeout cancels it, so cancelling one must not affect another call's send. *)
  receive : unit -> string option Lwt.t;
    (** next complete incoming message; [None] means the transport closed cleanly. *)
  close : unit -> unit Lwt.t;
}
