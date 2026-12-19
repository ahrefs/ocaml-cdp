(* frames arrive in the write callback and are reassembled; Curl.ws_send sends *)

let default_max_message_size = 256 * 1024 * 1024

exception Message_too_large of int

exception
  Transport_failure of {
    code : Curl.curlCode;
    message : string;
  }

exception
  Unsupported_libcurl of {
    version : string;
    has_websockets : bool;
  }

let minimum_libcurl = 8, 13, 0

let format_libcurl_number (major, minor, patch) = Printf.sprintf "%d.%d.%d" major minor patch

let () =
  Printexc.register_printer (function
    | Message_too_large cap -> Some (Printf.sprintf "Cdp_lwt.Curl_transport.Message_too_large: cap %d bytes" cap)
    | Transport_failure { code = _; message } -> Some ("Cdp_lwt.Curl_transport.Transport_failure: " ^ message)
    | Unsupported_libcurl { version; has_websockets } ->
      let websockets_word =
        match has_websockets with
        | false -> "without"
        | true -> "with"
      in
      Some
        (Printf.sprintf
           "Cdp_lwt.Curl_transport.Unsupported_libcurl: cdp-lwt needs libcurl %s or newer, built with WebSockets. The \
            loaded libcurl is %s, %s WebSockets."
           (format_libcurl_number minimum_libcurl) version websockets_word)
    | _other_exception -> None)

let configure ~url =
  let handle = Curl.init () in
  Curl.set_url handle url;
  Curl.set_connecttimeout handle 30;
  (* a CDP connection is long-lived: no overall transfer timeout *)
  Curl.set_timeout handle 0;
  handle

(* 50 x 0.1s: how long one send may sit with no byte accepted before giving
   up — covers both the pre-handshake window and a full socket buffer *)
let default_stall_budget = 50

(* libcurl may accept only PART of a large frame per ws_send call ("short
   send"); the remainder must be re-offered from the returned offset or the
   frame is silently truncated on the wire.

   stalls (pre-handshake, full socket) are retried briefly;
   the budget resets whenever bytes are accepted.
   [alive] is re-checked on every attempt — the transfer can end
   during a sleep, and touching the handle after Curl.cleanup segfaults.

   a send that gives up leaves its frame half-started inside libcurl, even
   with 0 bytes reported, so it kills the whole transport via [abort].
   [ws_send] is injected so tests can drive short sends and stalls deterministically. *)
let send_all ?(stall_budget = default_stall_budget) ~alive ~death_error ~abort ~ws_send payload =
  let total = String.length payload in
  (* unsent is the rest of the payload, made again only after bytes went out *)
  let rec send_from_offset ~offset ~unsent ~stalls_left =
    match !alive with
    | false -> Lwt.fail (death_error ())
    | true ->
    match ws_send unsent with
    | sent when offset + sent >= total -> Lwt.return_unit
    | sent when sent > 0 ->
      let offset = offset + sent in
      send_from_offset ~offset ~unsent:(String.sub payload offset (total - offset)) ~stalls_left:stall_budget
    | _no_progress ->
      retry_after_stall ~offset ~unsent ~stalls_left (Failure "cdp-lwt: websocket send made no progress")
    | exception failure -> retry_after_stall ~offset ~unsent ~stalls_left failure
  and retry_after_stall ~offset ~unsent ~stalls_left failure =
    match stalls_left with
    | 0 ->
      abort failure;
      Lwt.fail failure
    | _tries_remaining ->
      let%lwt () = Lwt_unix.sleep 0.1 in
      send_from_offset ~offset ~unsent ~stalls_left:(stalls_left - 1)
  in
  send_from_offset ~offset:0 ~unsent:payload ~stalls_left:stall_budget

(* one frame at a time, even when the caller cancels mid-frame *)
let send_whole_frame ~send_lock send =
  let%lwt () = Lwt_mutex.lock send_lock in
  Lwt.protected
    (Lwt.finalize send (fun () ->
       Lwt_mutex.unlock send_lock;
       Lwt.return_unit))

type accumulation =
  | Ignored (* not a payload chunk, e.g. a ping *)
  | Accumulating
  | Complete of string
  | Over_cap (* the frame, or the frames of the message so far, pass max_message_size *)

type reassembly_state =
  | Between_messages
  | Filling_frame of {
      frame : Bytes.t; (* the whole frame, allocated from its first chunk's length plus bytesleft *)
      mutable filled : int;
    }
  | Growing_message of Buffer.t (* a message split over several frames *)

type reassembly = { mutable state : reassembly_state }

let create_reassembly () = { state = Between_messages }

let count_held_bytes reassembly =
  match reassembly.state with
  | Between_messages -> 0
  | Filling_frame { frame; filled = _ } -> Bytes.length frame
  | Growing_message parts -> Buffer.length parts

(* adds a chunk to a message split over several frames; it is whole at the last chunk of its final frame *)
let add_to_growing_message reassembly parts ~text ~is_final_frame ~bytes_left =
  Buffer.add_string parts text;
  match bytes_left = 0 && is_final_frame with
  | false -> Accumulating
  | true ->
    reassembly.state <- Between_messages;
    Complete (Buffer.contents parts)

(* a negative bytes_left is a frame of 2^62 bytes or more, which ocurl's int wraps *)
let is_message_over_cap ~max_message_size ~held ~text ~bytes_left =
  bytes_left < 0 || bytes_left > max_message_size - held - String.length text

(* takes one chunk of libcurl's write callback; the state decides which message it belongs to *)
let add_chunk reassembly ~max_message_size ~text ~is_payload ~is_final_frame ~offset ~bytes_left =
  let rest_of_frame = String.length text + bytes_left in
  match is_payload, reassembly.state with
  | false, _any_state -> Ignored
  | true, Between_messages ->
    (match is_message_over_cap ~max_message_size ~held:0 ~text ~bytes_left, offset, is_final_frame, bytes_left with
    | true, _, _, _ -> Over_cap
    | false, 0, true, 0 -> Complete text
    | false, 0, true, _more_chunks ->
      let frame = Bytes.create rest_of_frame in
      Bytes.blit_string text 0 frame 0 (String.length text);
      reassembly.state <- Filling_frame { frame; filled = String.length text };
      Accumulating
    | false, _, _, _ ->
      let parts = Buffer.create rest_of_frame in
      reassembly.state <- Growing_message parts;
      add_to_growing_message reassembly parts ~text ~is_final_frame ~bytes_left)
  | true, Filling_frame filling ->
    Bytes.blit_string text 0 filling.frame filling.filled (String.length text);
    filling.filled <- filling.filled + String.length text;
    (match bytes_left with
    | 0 ->
      reassembly.state <- Between_messages;
      (* nothing else can reach the frame, so the string never changes *)
      Complete (Bytes.unsafe_to_string filling.frame)
    | _more_chunks -> Accumulating)
  | true, Growing_message parts ->
  match is_message_over_cap ~max_message_size ~held:(Buffer.length parts) ~text ~bytes_left with
  | false -> add_to_growing_message reassembly parts ~text ~is_final_frame ~bytes_left
  | true ->
    reassembly.state <- Between_messages;
    Over_cap

let open_connection ~url ?(connect_timeout = 30.) ?(max_message_size = default_max_message_size) () : Transport.t Lwt.t
    =
  let handle = configure ~url in
  let incoming, push_incoming = Lwt_stream.create () in
  let reassembly = create_reassembly () in
  let closing = ref false in
  (* after close, receive drops what is queued and returns the end of the stream *)
  let is_close_called = ref false in
  let alive = ref true in
  let transport_failure = ref None in
  let death_error () =
    match !transport_failure with
    | Some died -> died
    | None -> Transport.Closed
  in
  let abort failure =
    transport_failure := Some failure;
    closing := true
  in
  (* resolved once, by whichever comes first: the accepted upgrade (Ok) or
     the transfer's death (Error) *)
  let connect_outcome, set_connect_outcome = Lwt.wait () in
  let resolve_connect outcome =
    match Lwt.state connect_outcome with
    | Lwt.Sleep -> Lwt.wakeup_later set_connect_outcome outcome
    | _already_resolved -> ()
  in
  Curl.set_writefunction handle (fun chunk ->
    match !closing with
    | true -> 0 (* wrong length aborts the transfer, ending Curl_lwt.perform *)
    | false ->
    match Curl.ws_meta handle with
    | None -> String.length chunk (* not a websocket frame; nothing we can use *)
    | Some frame ->
      let is_payload =
        List.mem Curl.CURLWS_TEXT frame.Curl.flags
        || List.mem Curl.CURLWS_BINARY frame.Curl.flags
        || List.mem Curl.CURLWS_CONT frame.Curl.flags
      in
      let is_final_frame = not (List.mem Curl.CURLWS_CONT frame.Curl.flags) in
      (match
         add_chunk reassembly ~max_message_size ~text:chunk ~is_payload ~is_final_frame ~offset:frame.Curl.offset
           ~bytes_left:frame.Curl.bytesleft
       with
      | Ignored | Accumulating -> String.length chunk
      | Complete message ->
        push_incoming (Some message);
        String.length chunk
      | Over_cap ->
        (* the message passed the cap: abort the transfer, the stream ends *)
        transport_failure := Some (Message_too_large max_message_size);
        closing := true;
        0));
  (* the background transfer; whenever it ends, the stream ends with None.
     The promise is kept: with an idle peer only a cancel can end it. *)
  let transfer = Curl_lwt.perform handle in
  (* libcurl forbids removing a transfer from inside its own callbacks, where
     abort can run — defer the cancel by one loop tick *)
  let cancel_transfer () =
    Lwt.async (fun () ->
      let%lwt () = Lwt.pause () in
      Lwt.cancel transfer;
      Lwt.return_unit)
  in
  (* the upgrade response arrives through the header callback: a status line,
     then fields, then an empty line ending the block — only a 101 block
     means the websocket is established *)
  let upgrade_accepted = ref false in
  Curl.set_headerfunction handle (fun header ->
    (match String.trim header with
    | "" ->
      (match !upgrade_accepted with
      | true -> resolve_connect (Ok ())
      | false ->
        abort
          (Transport_failure
             (* CURLE_HTTP_NOT_FOUND is ocurl's name for CURLE_HTTP_RETURNED_ERROR *)
             { code = Curl.CURLE_HTTP_NOT_FOUND; message = "server did not accept the websocket upgrade" });
        cancel_transfer ())
    | line when String.starts_with ~prefix:"HTTP/" line ->
      (match String.split_on_char ' ' line with
      | _http_version :: "101" :: _reason -> upgrade_accepted := true
      | _not_an_upgrade -> ())
    | _header_field -> ());
    String.length header);
  Lwt.async (fun () ->
    let%lwt (finished : Curl.curlCode) =
      try%lwt transfer with
      | Curl.CurlException (code, _errno, _message) -> Lwt.return code
      | _cancelled_or_unexpected -> Lwt.return Curl.CURLE_RECV_ERROR
    in
    (* a transfer that died uninvited carries its reason to receive/send *)
    (match !closing, !transport_failure, finished with
    | true, _, _ | _, Some _, _ | _, _, Curl.CURLE_OK -> ()
    | false, None, failed_code ->
      transport_failure := Some (Transport_failure { code = failed_code; message = Curl.strerror failed_code }));
    (* dead before cleanup: send/close must never touch a freed handle *)
    alive := false;
    push_incoming None;
    Curl.cleanup handle;
    resolve_connect (Error (death_error ()));
    Lwt.return_unit);
  let send_lock = Lwt_mutex.create () in
  let transport =
    {
      Transport.send =
        (fun payload ->
          send_whole_frame ~send_lock (fun () ->
            match !closing with
            | true ->
              (* fail fast on send-after-close instead of racing the teardown *)
              Lwt.fail (death_error ())
            | false ->
              send_all ~alive ~death_error
                ~abort:(fun failure ->
                  abort failure;
                  cancel_transfer ())
                ~ws_send:(fun piece ->
                  try Curl.ws_send handle piece [ Curl.CURLWS_TEXT ]
                  with Curl.CurlException (code, _errno, message) -> raise (Transport_failure { code; message }))
                payload));
      receive =
        (fun () ->
          (* None, or the error the transport died of *)
          let return_end_of_stream () =
            match !transport_failure with
            | Some died -> Lwt.fail died
            | None -> Lwt.return_none
          in
          let take_next_item () =
            match !is_close_called with
            | true -> return_end_of_stream ()
            | false ->
            match%lwt Lwt_stream.get incoming with
            | Some _ as message -> Lwt.return message
            | None -> return_end_of_stream ()
          in
          match !is_close_called with
          | true -> return_end_of_stream ()
          | false ->
            let next_item = Lwt_stream.peek incoming in
            (match Lwt.state next_item with
            | Lwt.Sleep | Lwt.Fail _ ->
              let%lwt (_arrived_item : string option) = next_item in
              (* run the caller one loop turn later, outside libcurl's callbacks *)
              let%lwt () = Lwt.pause () in
              take_next_item ()
            | Lwt.Return _queued_item ->
              (* after the callbacks this turn already queued, e.g. the caller woken by the previous reply *)
              let taken, resolve_taken = Lwt.task () in
              let turn, resume = Lwt.wait () in
              Lwt.on_success turn (fun () ->
                match Lwt.is_sleeping taken with
                | false -> () (* cancelled: the item stays queued *)
                | true -> Lwt.on_any (take_next_item ()) (Lwt.wakeup resolve_taken) (Lwt.wakeup_exn resolve_taken));
              Lwt.wakeup_later resume ();
              taken));
      close =
        (fun () ->
          match !is_close_called with
          | true -> Lwt.return_unit
          | false ->
            is_close_called := true;
            closing := true;
            Lwt_stream.junk_available incoming;
            (match !alive with
            | false -> () (* the transfer is over and the handle is freed; nothing left to tell the server *)
            | true ->
              (* tell the server we are leaving (best effort — pre-handshake
                 this fails, and a send mid-frame must not be interleaved),
                 then end the transfer ourselves: an idle peer would never
                 send the frame that lets it end on its own *)
              (match Lwt_mutex.is_locked send_lock with
              | true -> () (* a frame is in flight; the cancel below ends the transfer anyway *)
              | false -> try ignore (Curl.ws_send handle "" [ Curl.CURLWS_CLOSE ] : int) with _already_dead -> ());
              cancel_transfer ());
            Lwt.return_unit);
    }
  in
  let handshake_deadline =
    let%lwt () = Lwt_unix.sleep connect_timeout in
    Lwt.return
      (Error
         (Transport_failure
            {
              code = Curl.CURLE_OPERATION_TIMEOUTED;
              message = Printf.sprintf "no websocket handshake within %gs" connect_timeout;
            }))
  in
  let handshake =
    let%lwt outcome = Lwt.pick [ connect_outcome; handshake_deadline ] in
    (match outcome with
    | Ok () -> ()
    | Error failure ->
      (* the transfer may still be running against a silent server: record the
         reason and end it, or the handle would linger forever *)
      abort failure;
      cancel_transfer ());
    (* run the caller one loop turn later, outside libcurl's callbacks *)
    let%lwt () = Lwt.pause () in
    match outcome with
    | Ok () -> Lwt.return transport
    | Error failure -> Lwt.fail failure
  in
  (* a cancel during the handshake or the pause ends the transfer, as the timeout does *)
  Lwt.on_cancel handshake (fun () ->
    abort Lwt.Canceled;
    cancel_transfer ());
  handshake

let check_libcurl (libcurl : Curl.version_info) =
  let has_websockets = List.mem "ws" libcurl.protocols in
  match compare libcurl.number minimum_libcurl >= 0 && has_websockets with
  | true -> ()
  | false -> raise (Unsupported_libcurl { version = libcurl.version; has_websockets })

let check_loaded_libcurl () = Curl.version_info () |> check_libcurl

let connect_after_check ~check ~url ?connect_timeout ?max_message_size () =
  match check () with
  | exception failure -> Lwt.fail failure
  | () -> open_connection ~url ?connect_timeout ?max_message_size ()

let connect ~url ?connect_timeout ?max_message_size () =
  connect_after_check ~check:check_loaded_libcurl ~url ?connect_timeout ?max_message_size ()

module For_testing = struct
  let send_all = send_all
  let send_whole_frame = send_whole_frame

  type nonrec reassembly = reassembly

  type nonrec accumulation = accumulation =
    | Ignored
    | Accumulating
    | Complete of string
    | Over_cap

  let create_reassembly = create_reassembly
  let add_chunk = add_chunk
  let count_held_bytes = count_held_bytes
  let check_libcurl = check_libcurl
  let connect_after_check = connect_after_check
end
