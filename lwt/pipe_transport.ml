(* Chrome's --remote-debugging-pipe: each message is a JSON text followed by a NUL byte *)

(* the bytes read from Chrome that no message took yet *)
type reading = {
  buffer : Bytes.t; (* 65,536 bytes, reused for every read: Lwt_unix.read reads at most that much at once *)
  mutable unread_from : int; (* unread bytes are buffer.[unread_from .. unread_until - 1] *)
  mutable unread_until : int;
  mutable pieces : string list; (* earlier bytes of the current message, newest first *)
  mutable pieces_length : int;
}

type state =
  | Open
  | Sends_refused (* a send failed while the pipe was open; receive still reads what is left *)
  | Failed of exn (* e.g. Transport.Message_too_large: receive and send fail with it *)
  | Closed_by_us

type pipe = {
  max_message_size : int;
  read_fd : Lwt_unix.file_descr;
  write_fd : Lwt_unix.file_descr;
  reading : reading;
  send_lock : Lwt_mutex.t;
  mutable state : state;
  (* true after a read that found bytes at once, e.g. while Chrome keeps the pipe full: the next read pauses first *)
  mutable is_pause_due_before_next_read : bool;
  closed : unit Lwt.t; (* resolved by close, so a waiting read or write ends at once, as None or Closed *)
  resolve_closed : unit Lwt.u;
  failed : unit Lwt.t; (* resolved when the state becomes Failed, so a send waiting on a full pipe fails at once *)
  resolve_failed : unit Lwt.u;
}

let reading_buffer_size = 65_536

(* the error a send gets once the pipe is no longer open *)
let find_send_refusal state =
  match state with
  | Open -> None
  | Failed failure -> Some failure
  | Sends_refused | Closed_by_us -> Some Transport.Closed

(* runs [action], and once more when it raises; then the first exception goes on and a later one is dropped *)
let run_with_one_retry action =
  match action () with
  | () -> ()
  | exception first_failure ->
    let backtrace = Printexc.get_raw_backtrace () in
    (match action () with
    | () -> ()
    | exception _later_failure -> ());
    Printexc.raise_with_backtrace first_failure backtrace

let is_sigpipe_pending () = List.mem Sys.sigpipe (Unix.sigpending ())

let take_pending_sigpipe () =
  match is_sigpipe_pending () with
  | false -> () (* an ignored SIGPIPE may be dropped, and the wait would then block forever *)
  | true ->
    let (_taken_signal : int) = Thread.wait_signal [ Sys.sigpipe ] in
    ()

(* a SIGPIPE this write causes is taken before the unblock, unless the program blocks SIGPIPE and had one pending *)
let write_once_with_sigpipe_blocked fd text ~offset ~length =
  let previous_mask = Thread.sigmask Unix.SIG_BLOCK [] in
  let was_sigpipe_pending_before_write =
    match List.mem Sys.sigpipe previous_mask with
    | false -> false
    | true -> is_sigpipe_pending ()
  in
  let restore_mask () =
    run_with_one_retry (fun () ->
      let (_mask_during_write : int list) = Thread.sigmask Unix.SIG_SETMASK previous_mask in
      ())
  in
  let block_sigpipe_and_write () =
    let (_mask_before_blocking : int list) = Thread.sigmask Unix.SIG_BLOCK [ Sys.sigpipe ] in
    match Unix.single_write_substring fd text offset length with
    | written -> written
    | exception (Unix.Unix_error (Unix.EPIPE, _call, _argument) as broken_pipe) ->
      (match was_sigpipe_pending_before_write with
      | true -> () (* the program had a SIGPIPE pending and ours cannot be told from it, so none is taken *)
      | false -> run_with_one_retry take_pending_sigpipe);
      raise broken_pipe
  in
  (* an exception from the restore goes on as it is; after a failed write it replaces the write's *)
  match block_sigpipe_and_write () with
  | written ->
    restore_mask ();
    written
  | exception write_failure ->
    let backtrace = Printexc.get_raw_backtrace () in
    restore_mask ();
    Printexc.raise_with_backtrace write_failure backtrace

let rec write_whole pipe text ~offset =
  match find_send_refusal pipe.state, String.length text - offset with
  | Some refusal, _length -> Lwt.fail refusal
  | None, 0 -> Lwt.return_unit
  | None, length ->
  match write_once_with_sigpipe_blocked (Lwt_unix.unix_file_descr pipe.write_fd) text ~offset ~length with
  | written -> write_whole pipe text ~offset:(offset + written)
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _call, _argument) ->
    (match%lwt Lwt.pick [ Lwt_unix.wait_write pipe.write_fd; Lwt.protected pipe.closed; Lwt.protected pipe.failed ] with
    | () -> write_whole pipe text ~offset
    | exception wait_failure ->
    (* Lwt_unix.close ends a waiting write with EBADF *)
    match find_send_refusal pipe.state with
    | None -> Lwt.fail wait_failure
    | Some refusal -> Lwt.fail refusal)
  | exception Unix.Unix_error (Unix.EINTR, _call, _argument) -> write_whole pipe text ~offset
  | exception Unix.Unix_error ((Unix.EPIPE | Unix.EBADF), _call, _argument) -> Lwt.fail Transport.Closed

(* one message at a time; a message whose turn came goes out whole even when its caller cancels *)
let send pipe message =
  match find_send_refusal pipe.state with
  | Some refusal -> Lwt.fail refusal
  | None ->
    let%lwt () = Lwt_mutex.lock pipe.send_lock in
    Lwt.protected
      (Lwt.finalize
         (fun () ->
           try%lwt
             let%lwt () = write_whole pipe message ~offset:0 in
             write_whole pipe "\000" ~offset:0
           with send_failure ->
             (* part of the message may be out, so the next one would be glued onto it *)
             (match pipe.state with
             | Sends_refused | Failed _ | Closed_by_us -> ()
             | Open -> pipe.state <- Sends_refused);
             Lwt.fail send_failure)
         (fun () ->
           Lwt_mutex.unlock pipe.send_lock;
           Lwt.return_unit))

(* the index of the first NUL in buffer.[from .. until - 1] *)
let rec find_nul buffer ~from ~until =
  match from < until with
  | false -> None
  | true ->
  match Bytes.get buffer from with
  | '\000' -> Some from
  | _other_byte -> find_nul buffer ~from:(from + 1) ~until

let drop_pieces reading =
  reading.pieces <- [];
  reading.pieces_length <- 0

let fail_message_too_large pipe =
  let failure = Transport.Message_too_large pipe.max_message_size in
  pipe.state <- Failed failure;
  drop_pieces pipe.reading;
  Lwt.wakeup_later pipe.resolve_failed ();
  Lwt.fail failure

(* the pieces, oldest first, then buffer.[unread_from .. nul_at - 1], copied once into a string of exactly that length *)
let join_message reading ~nul_at ~message_length =
  let tail_length = nul_at - reading.unread_from in
  match reading.pieces with
  | [] -> Bytes.sub_string reading.buffer reading.unread_from tail_length
  | _newest_piece :: _older_pieces ->
    let message = Bytes.create message_length in
    let tail_start = message_length - tail_length in
    Bytes.blit reading.buffer reading.unread_from message tail_start tail_length;
    let (_first_piece_start : int) =
      List.fold_left
        (fun piece_end piece ->
          let piece_start = piece_end - String.length piece in
          Bytes.blit_string piece 0 message piece_start (String.length piece);
          piece_start)
        tail_start reading.pieces
    in
    Bytes.unsafe_to_string message

let take_message pipe ~nul_at =
  let reading = pipe.reading in
  let message_length = reading.pieces_length + nul_at - reading.unread_from in
  match message_length > pipe.max_message_size with
  | true -> fail_message_too_large pipe
  | false ->
    let message = join_message reading ~nul_at ~message_length in
    drop_pieces reading;
    reading.unread_from <- nul_at + 1;
    Lwt.return_some message

(* moves the unread bytes into pieces, so the next read fills the buffer from 0 *)
let keep_unread_bytes reading ~unread_length =
  (match unread_length with
  | 0 -> ()
  | _unread_length ->
    reading.pieces <- Bytes.sub_string reading.buffer reading.unread_from unread_length :: reading.pieces;
    reading.pieces_length <- reading.pieces_length + unread_length);
  reading.unread_from <- 0;
  reading.unread_until <- 0

type read_outcome =
  | Bytes_read of int
  | Close_called

let read_unless_closed pipe =
  Lwt.pick
    [
      Lwt.map (fun count -> Bytes_read count) (Lwt_unix.read pipe.read_fd pipe.reading.buffer 0 reading_buffer_size);
      Lwt.map (fun () -> Close_called) (Lwt.protected pipe.closed);
    ]

(* the next message, or None at the end of the stream, which drops a message that has no NUL yet *)
let rec read_message pipe ~has_receive_waited =
  match pipe.state with
  | Closed_by_us -> Lwt.return_none
  | Failed failure -> Lwt.fail failure
  | Open | Sends_refused ->
    let reading = pipe.reading in
    (match find_nul reading.buffer ~from:reading.unread_from ~until:reading.unread_until with
    | Some nul_at ->
      (match has_receive_waited with
      | true -> take_message pipe ~nul_at
      | false -> read_message_on_next_turn pipe)
    | None ->
      let unread_length = reading.unread_until - reading.unread_from in
      (match reading.pieces_length + unread_length > pipe.max_message_size with
      | true -> fail_message_too_large pipe
      | false ->
        keep_unread_bytes reading ~unread_length;
        (match pipe.is_pause_due_before_next_read with
        | true ->
          pipe.is_pause_due_before_next_read <- false;
          let%lwt () = Lwt.pause () in
          read_message pipe ~has_receive_waited
        | false ->
          let reading_bytes = read_unless_closed pipe in
          let is_read_waiting = Lwt.is_sleeping reading_bytes in
          pipe.is_pause_due_before_next_read <- not is_read_waiting;
          let has_receive_waited = has_receive_waited || is_read_waiting in
          (match%lwt reading_bytes with
          | Close_called -> read_message pipe ~has_receive_waited
          | Bytes_read 0 ->
            drop_pieces reading;
            Lwt.return_none
          | Bytes_read count ->
            reading.unread_until <- count;
            read_message pipe ~has_receive_waited
          | exception read_failure ->
          (* Lwt_unix.close ends a waiting read with EBADF *)
          match pipe.state with
          | Open | Sends_refused -> Lwt.fail read_failure
          | Closed_by_us | Failed _ -> read_message pipe ~has_receive_waited))))

(* a message found before the receive slept on a read: one wakeup_later turn later, after what the last one woke *)
and read_message_on_next_turn pipe =
  let taken, resolve_taken = Lwt.task () in
  let turn, resume = Lwt.wait () in
  Lwt.on_success turn (fun () ->
    match Lwt.is_sleeping taken with
    | false -> () (* cancelled: the message stays in the buffer *)
    | true ->
      (* a raise, e.g. from Bytes.create on 32-bit, fails the receive instead of reaching Lwt.async_exception_hook *)
      Lwt.on_any
        (Lwt.apply (fun () -> read_message pipe ~has_receive_waited:true) ())
        (Lwt.wakeup resolve_taken) (Lwt.wakeup_exn resolve_taken));
  Lwt.wakeup_later resume ();
  taken

let receive pipe = read_message pipe ~has_receive_waited:false

(* the first call runs [action]; a later call, even from a callback that the first run woke, waits for that run *)
let make_run_once action =
  let first_run = ref None in
  fun () ->
    match !first_run with
    | Some running -> Lwt.protected running
    | None ->
      let running, resolve_running = Lwt.wait () in
      first_run := Some running;
      Lwt.on_any (Lwt.apply action ()) (Lwt.wakeup resolve_running) (Lwt.wakeup_exn resolve_running);
      Lwt.protected running

let close pipe =
  (match pipe.state with
  | Failed _failure -> ()
  | Open | Sends_refused | Closed_by_us -> pipe.state <- Closed_by_us);
  drop_pieces pipe.reading;
  Lwt.wakeup_later pipe.resolve_closed ();
  Lwt.finalize (fun () -> Lwt_unix.close pipe.write_fd) (fun () -> Lwt_unix.close pipe.read_fd)

let create ~max_message_size ~read_from ~write_to =
  (* of_unix_file_descr ~blocking:false sets O_NONBLOCK only once an Lwt_unix call uses the fd *)
  Unix.set_nonblock read_from;
  Unix.set_nonblock write_to;
  let closed, resolve_closed = Lwt.wait () in
  let failed, resolve_failed = Lwt.wait () in
  let pipe =
    {
      max_message_size;
      read_fd = Lwt_unix.of_unix_file_descr ~blocking:false ~set_flags:false read_from;
      write_fd = Lwt_unix.of_unix_file_descr ~blocking:false ~set_flags:false write_to;
      reading =
        { buffer = Bytes.create reading_buffer_size; unread_from = 0; unread_until = 0; pieces = []; pieces_length = 0 };
      send_lock = Lwt_mutex.create ();
      state = Open;
      is_pause_due_before_next_read = false;
      closed;
      resolve_closed;
      failed;
      resolve_failed;
    }
  in
  { Transport.send = send pipe; receive = (fun () -> receive pipe); close = make_run_once (fun () -> close pipe) }
