(** The production transport: a libcurl WebSocket driven through Curl_lwt. *)

(** One incoming message passed [max_message_size]; carries the cap in bytes. In-flight calls fail with this and the
    connection closes. *)
exception Message_too_large of int

(** WebSocket transfer failed: unreachable server, refused upgrade, or a mid-session network error. [connect] fails with
    this when the handshake cannot complete; in-flight calls fail with it when an established connection dies. *)
exception
  Transport_failure of {
    code : Curl.curlCode;
    message : string;
  }

(** Default cap for one incoming message: 256 MB. *)
val default_max_message_size : int

(** Default reassembly memory kept between messages: 50 MB. *)
val default_max_retained_buffer : int

(** [connect ~url ()] opens a WebSocket, waits for the server to accept the upgrade, and returns the transport for
    {!Connection.create}. Fails with {!Transport_failure} when the server cannot be reached or refuses the upgrade.

    - [url]: a [ws://] DevTools address, e.g. {!Chrome.launch}'s [ws_url].
    - [connect_timeout]: seconds to wait for the server to accept the upgrade (default 30) — a server that opens the
      socket but never answers must not hang the connect forever.
    - [max_message_size]: cap for one incoming message.
    - [max_retained_buffer]: reassembly memory kept between messages (default 50 MB); after delivering a message larger
      than this, the buffer is released instead of holding peak capacity for the connection's life. *)
val connect :
  url:string -> ?connect_timeout:float -> ?max_message_size:int -> ?max_retained_buffer:int -> unit -> Transport.t Lwt.t

(**/**)

(** The send loop and the frame reassembly, for this library's own tests; not part of the stable API. *)
module For_testing : sig
  val send_all :
    ?stall_budget:int ->
    alive:bool ref ->
    death_error:(unit -> exn) ->
    abort:(exn -> unit) ->
    ws_send:(string -> int) ->
    string ->
    unit Lwt.t

  val send_whole_frame : send_lock:Lwt_mutex.t -> (unit -> 'result Lwt.t) -> 'result Lwt.t

  type accumulation =
    | Ignored
    | Accumulating
    | Complete of string

  val accumulate :
    max_retained:int -> message_buffer:Buffer.t -> chunk:string -> is_payload:bool -> is_final:bool -> accumulation
end
