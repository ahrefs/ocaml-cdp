(** [send] on a transport that already closed. A transport that died with its own error fails [send] with that error
    instead. *)
exception Closed

(** One incoming message passed the transport's cap; carries the cap in bytes. In-flight calls fail with this and the
    connection ends, but Chrome runs on. [Curl_transport.Message_too_large] is this same exception. *)
exception Message_too_large of int

let () =
  Printexc.register_printer (function
    | Message_too_large cap -> Some (Printf.sprintf "Cdp_lwt.Transport.Message_too_large: cap %d bytes" cap)
    | _other_exception -> None)

(** A transport is anything that moves whole text messages in both directions. The connection logic is written against
    this record. [Chrome.launch] gives a pipe transport, [Curl_transport.connect] a WebSocket one, and tests use an
    in-memory fake. *)
type t = {
  send : string -> unit Lwt.t;
    (** sends the message whole or not at all, even when the returned promise is cancelled. Each call returns its own
        promise: a call's timeout cancels it, so cancelling one must not affect another call's send. *)
  receive : unit -> string option Lwt.t;
    (** next complete incoming message; [None] means the transport closed cleanly. *)
  close : unit -> unit Lwt.t;
}
