(** The WebSocket transport, for a Chrome the program attaches to or one that {!Chrome.launch_with_port} started: a
    libcurl WebSocket driven through Curl_lwt.

    The program gets each message, the end of the stream and the outcome of {!connect} outside libcurl's callbacks. So
    code that runs on any of them can start another {!connect} or a Curl_lwt request: for example, an
    {!Connection.on_event} handler can start a Curl_lwt GET. One exception: the transport's [receive], which
    {!Connection} calls to read each message, moves out of libcurl's callbacks only the messages it had to wait for, and
    the ones queued behind them. So if code calls [receive] while it is itself inside a libcurl callback of another
    transfer, for example the write callback of a Curl_lwt request, a message that was already queued can be handed over
    there. So can the end of the stream, or the error the transport died of, when the transport had already ended or
    been closed.

    When [receive] had to wait, it returns on Lwt's next tick after the next message or the end of the stream arrives,
    as with [Lwt.pause ()], and the other messages that arrived with it follow on that same tick. Code that a message
    itself wakes, such as the continuation of the call it answers or of a {!Connection.next_event} wait, runs before
    [receive] hands over the next message. Code that this code wakes, for example through an [Lwt_mutex] or the
    program's own [Lwt_stream] or [Lwt_mvar], can run after the next message is handed over, so a wait it starts can
    miss the next event. {!Connection.next_event} says to start the next wait first. {!connect} returns, or fails, on
    the next tick after the handshake ends or [connect_timeout] runs out, or at once when it is
    cancelled or {!check_loaded_libcurl} raises. After the transport's [close], [receive] returns the end of the stream,
    or the error the transport already died of, and drops what is still queued. *)

(** One incoming message passed [max_message_size], or the first chunk of a frame said the frame would; carries the
    cap in bytes. In-flight calls fail with this and the connection closes. The same exception as
    [Transport.Message_too_large]. *)
exception Message_too_large of int

(** WebSocket transfer failed: unreachable server, refused upgrade, or a mid-session network error. [connect] fails with
    this when the handshake cannot complete; in-flight calls fail with it when an established connection dies. *)
exception
  Transport_failure of {
    code : Curl.curlCode;
    message : string;
  }

(** The libcurl the program loaded is older than 8.13.0, or was built without WebSockets.
    [version] is libcurl's own version text, e.g. ["7.88.1"]. *)
exception
  Unsupported_libcurl of {
    version : string;
    has_websockets : bool;
  }

(** Raises {!Unsupported_libcurl} when the libcurl the program loaded is older than 8.13.0 or has no WebSockets.
    {!connect} calls it first. Call it at boot to fail before the program connects. *)
val check_loaded_libcurl : unit -> unit

(** Default cap for one incoming message: 256 MiB, the same as [Transport.default_max_message_size]. *)
val default_max_message_size : int

(** [connect ~url ()] opens a WebSocket, waits for the server to accept the upgrade, and returns the transport for
    {!Connection.create}. Fails with {!Transport_failure} when the server cannot be reached or refuses the upgrade.
    Fails with {!Unsupported_libcurl} before it opens anything when {!check_loaded_libcurl} raises. Cancelling it closes
    the connection and fails it with [Lwt.Canceled] at once, where you cancel. The transport keeps no buffer between
    two messages.

    - [url]: a [ws://] DevTools address, e.g. {!Chrome.launch_with_port}'s [ws_url].
    - [connect_timeout]: seconds to wait for the server to accept the upgrade (default 30) — a server that opens the
      socket but never answers must not hang the connect forever.
    - [max_message_size]: cap for one incoming message, in bytes (default 256 MiB). A frame that says at its first chunk
      that it is larger fails with {!Message_too_large} there, before its bytes arrive. *)
val connect : url:string -> ?connect_timeout:float -> ?max_message_size:int -> unit -> Transport.t Lwt.t

(**/**)

(** The send loop, the frame reassembly and the libcurl check, for this library's own tests; not part of the stable
    API. *)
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

  (** What the transport holds between two chunks of libcurl's write callback. *)
  type reassembly

  type accumulation =
    | Ignored (* not a payload chunk, e.g. a ping *)
    | Accumulating
    | Complete of string
    | Over_cap (* the frame, or the frames of the message so far, pass max_message_size *)

  val create_reassembly : unit -> reassembly

  val add_chunk :
    reassembly ->
    max_message_size:int ->
    text:string ->
    is_payload:bool ->
    is_final_frame:bool ->
    offset:int ->
    bytes_left:int ->
    accumulation

  (** Bytes the reassembly holds now: 0 between two messages. *)
  val count_held_bytes : reassembly -> int

  val check_libcurl : Curl.version_info -> unit

  val connect_after_check :
    check:(unit -> unit) -> url:string -> ?connect_timeout:float -> ?max_message_size:int -> unit -> Transport.t Lwt.t
end
