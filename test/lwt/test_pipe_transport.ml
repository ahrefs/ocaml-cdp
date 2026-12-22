(* The pipe transport over two plain pipes: messages, cancels, a full pipe, the cap, close and SIGPIPE. *)

let one_mib = 1024 * 1024

(* the transport, with the two ends a Chrome would hold as its fds 3 and 4 *)
type pipes = {
  transport : Cdp_lwt.Transport.t;
  command_reader : Lwt_unix.file_descr; (* reads what the transport sends *)
  reply_writer : Lwt_unix.file_descr; (* writes what the transport receives *)
}

let close_if_open fd =
  match Lwt_unix.state fd with
  | Lwt_unix.Closed | Lwt_unix.Aborted _ -> Lwt.return_unit
  | Lwt_unix.Opened -> Lwt_unix.close fd

let wrap_nonblocking_fd fd =
  Unix.set_nonblock fd;
  Lwt_unix.of_unix_file_descr ~blocking:false ~set_flags:false fd

let with_pipes ~max_message_size scenario =
  let command_reader, command_writer = Unix.pipe ~cloexec:true () in
  let reply_reader, reply_writer = Unix.pipe ~cloexec:true () in
  let transport =
    Cdp_lwt.Chrome.For_testing.create_pipe_transport ~max_message_size ~read_from:reply_reader ~write_to:command_writer
  in
  let pipes =
    { transport; command_reader = wrap_nonblocking_fd command_reader; reply_writer = wrap_nonblocking_fd reply_writer }
  in
  Lwt.finalize
    (fun () -> scenario pipes)
    (fun () ->
      let%lwt () = transport.close () in
      let%lwt () = close_if_open pipes.reply_writer in
      close_if_open pipes.command_reader)

let expect_closed sending =
  try%lwt
    let%lwt () = sending in
    Alcotest.fail "the send succeeded"
  with Cdp_lwt.Transport.Closed -> Lwt.return_unit

(* reads from the command pipe until [length] bytes came *)
let read_exactly fd ~length =
  let received = Bytes.create length in
  let rec read_from ~offset =
    match length - offset with
    | 0 -> Lwt.return (Bytes.to_string received)
    | missing ->
      let%lwt count = Lwt_unix.read fd received offset missing in
      (match count with
      | 0 -> Alcotest.fail "the pipe ended early"
      | _count -> read_from ~offset:(offset + count))
  in
  read_from ~offset:0

let assert_nothing_more_to_read fd =
  match Unix.read (Lwt_unix.unix_file_descr fd) (Bytes.create 1) 0 1 with
  | (_read_count : int) -> Alcotest.fail "the pipe holds more bytes"
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _call, _argument) -> ()

let send_tests =
  [
    Lwt_test_helpers.define_test "a send cancelled while it writes still goes out whole" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let message = String.make one_mib 'a' in
        let sending = pipes.transport.send message in
        Lwt.cancel sending;
        assert (Lwt.state sending = Lwt.Fail Lwt.Canceled);
        let next_sending = pipes.transport.send "next" in
        let%lwt received = read_exactly pipes.command_reader ~length:(one_mib + String.length "\000next\000") in
        let%lwt () = next_sending in
        assert (String.equal received (message ^ "\000next\000"));
        Lwt.return_unit));
    Lwt_test_helpers.define_test "a send cancelled while it waits for its turn is dropped" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let first = String.make one_mib 'a' in
        let first_sending = pipes.transport.send first in
        let dropped_sending = pipes.transport.send "dropped" in
        Lwt.cancel dropped_sending;
        assert (Lwt.state dropped_sending = Lwt.Fail Lwt.Canceled);
        let last_sending = pipes.transport.send "last" in
        let%lwt received = read_exactly pipes.command_reader ~length:(one_mib + String.length "\000last\000") in
        let%lwt () = first_sending in
        let%lwt () = last_sending in
        assert (String.equal received (first ^ "\000last\000"));
        assert_nothing_more_to_read pipes.command_reader;
        Lwt.return_unit));
    Lwt_test_helpers.define_test "two concurrent 1 MiB sends arrive whole and apart" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let first = String.make one_mib 'a' in
        let second = String.make one_mib 'b' in
        let first_sending = pipes.transport.send first in
        let second_sending = pipes.transport.send second in
        let%lwt received = read_exactly pipes.command_reader ~length:((2 * one_mib) + 2) in
        let%lwt () = first_sending in
        let%lwt () = second_sending in
        assert (String.equal received (first ^ "\000" ^ second ^ "\000"));
        Lwt.return_unit));
    Lwt_test_helpers.define_test "a send to a full pipe lets timers run" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let sending = pipes.transport.send (String.make one_mib 'a') in
        let%lwt () = Lwt_unix.sleep 0.05 in
        assert (Lwt.is_sleeping sending);
        let%lwt (_received : string) = read_exactly pipes.command_reader ~length:(one_mib + 1) in
        let%lwt () = sending in
        Lwt.return_unit));
    Lwt_test_helpers.define_test "a send after the reader closed fails with Closed" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let%lwt () = Lwt_unix.close pipes.command_reader in
        let%lwt () = expect_closed (pipes.transport.send "{}") in
        assert (Lwt.state (pipes.transport.send "{}") = Lwt.Fail Cdp_lwt.Transport.Closed);
        Lwt.return_unit));
    Lwt_test_helpers.define_test "a send that fails on an open pipe refuses later sends, and receive still reads"
      (fun () ->
      (* a write to an unconnected datagram socket fails with an error the transport does not expect, e.g. ENOTCONN *)
      let unconnected_socket = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
      let reply_reader, reply_writer = Unix.pipe ~cloexec:true () in
      let transport =
        Cdp_lwt.Chrome.For_testing.create_pipe_transport ~max_message_size:one_mib ~read_from:reply_reader
          ~write_to:unconnected_socket
      in
      Lwt.finalize
        (fun () ->
          let%lwt () =
            try%lwt
              let%lwt () = transport.send "{}" in
              Alcotest.fail "the send succeeded"
            with Unix.Unix_error (_error, _call, _argument) -> Lwt.return_unit
          in
          assert (Lwt.state (transport.send "{}") = Lwt.Fail Cdp_lwt.Transport.Closed);
          let (_written : int) = Unix.write_substring reply_writer "r\000" 0 2 in
          let%lwt received = transport.receive () in
          Alcotest.(check (option string)) "message" (Some "r") received;
          Lwt.return_unit)
        (fun () ->
          let%lwt () = transport.close () in
          Unix.close reply_writer;
          Lwt.return_unit));
  ]

(* writes bytes.[offset .. offset + length - 1] to the transport's reply pipe *)
let rec write_whole fd bytes ~offset ~length =
  match length with
  | 0 -> Lwt.return_unit
  | _length ->
    let%lwt written = Lwt_unix.write fd bytes offset length in
    write_whole fd bytes ~offset:(offset + written) ~length:(length - written)

let write_text fd text = write_whole fd (Bytes.of_string text) ~offset:0 ~length:(String.length text)

let expect_message_too_large ~cap promise =
  try%lwt
    let%lwt _outcome = promise in
    Alcotest.fail "no Message_too_large"
  with Cdp_lwt.Transport.Message_too_large failed_cap ->
    Alcotest.(check int) "cap" cap failed_cap;
    Lwt.return_unit

let piece_size = 64 * 1024

(* bytes allocated straight in the major heap so far, e.g. a 64 KiB piece, but not small blocks promoted later *)
let count_major_heap_bytes () =
  let (_minor_words : float), promoted_words, major_words = Gc.counters () in
  (major_words -. promoted_words) *. float_of_int (Sys.word_size / 8)

(* the bytes of live data in the major heap, after a full collection *)
let count_live_bytes () =
  Gc.full_major ();
  (Gc.stat ()).live_words * (Sys.word_size / 8)

let receive_tests =
  [
    Lwt_test_helpers.define_test "messages split and joined at NUL bytes" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let%lwt () = write_text pipes.reply_writer "a\000b\000" in
        let%lwt first = pipes.transport.receive () in
        let%lwt second = pipes.transport.receive () in
        let receiving = pipes.transport.receive () in
        let%lwt () = write_text pipes.reply_writer "c" in
        (* the receive reads c alone, before d and its NUL come *)
        let%lwt () = Lwt_unix.sleep 0.01 in
        assert (Lwt.is_sleeping receiving);
        let%lwt () = write_text pipes.reply_writer "d\000" in
        let%lwt third = receiving in
        let%lwt () = write_text pipes.reply_writer "e" in
        let%lwt () = Lwt_unix.close pipes.reply_writer in
        let%lwt last = pipes.transport.receive () in
        Alcotest.(check (list (option string)))
          "messages" [ Some "a"; Some "b"; Some "cd"; None ] [ first; second; third; last ];
        Lwt.return_unit));
    Lwt_test_helpers.define_test "bytes past the cap without a NUL fail with Message_too_large" (fun () ->
      with_pipes ~max_message_size:64 (fun pipes ->
        let%lwt () = write_text pipes.reply_writer (String.make 65 'x') in
        let%lwt () = expect_message_too_large ~cap:64 (pipes.transport.receive ()) in
        let%lwt () = expect_message_too_large ~cap:64 (pipes.transport.receive ()) in
        expect_message_too_large ~cap:64 (pipes.transport.send "{}")));
    Lwt_test_helpers.define_test "a whole message over the cap in one read fails the same" (fun () ->
      with_pipes ~max_message_size:64 (fun pipes ->
        let%lwt () = write_text pipes.reply_writer (String.make 65 'x' ^ "\000") in
        let%lwt () = expect_message_too_large ~cap:64 (pipes.transport.receive ()) in
        let%lwt () = expect_message_too_large ~cap:64 (pipes.transport.receive ()) in
        expect_message_too_large ~cap:64 (pipes.transport.send "{}")));
    Lwt_test_helpers.define_test "a message at the cap arrives" (fun () ->
      with_pipes ~max_message_size:64 (fun pipes ->
        let message = String.make 64 'x' in
        let%lwt () = write_text pipes.reply_writer (message ^ "\000") in
        let%lwt whole = pipes.transport.receive () in
        let receiving = pipes.transport.receive () in
        let%lwt () = write_text pipes.reply_writer message in
        (* the receive reads the 64 bytes alone, before their NUL comes *)
        let%lwt () = Lwt_unix.sleep 0.01 in
        assert (Lwt.is_sleeping receiving);
        let%lwt () = write_text pipes.reply_writer "\000" in
        let%lwt joined = receiving in
        Alcotest.(check (list (option string))) "messages" [ Some message; Some message ] [ whole; joined ];
        Lwt.return_unit));
    Lwt_test_helpers.define_test
      "a send waiting on a full pipe, and one queued behind it, fail at once when a reply goes over the cap" (fun () ->
      with_pipes ~max_message_size:64 (fun pipes ->
        (* nobody reads the commands, so the first send fills the pipe and waits *)
        let waiting_send = pipes.transport.send (String.make one_mib 'a') in
        let queued_send = pipes.transport.send "queued" in
        let%lwt () = Lwt_unix.sleep 0.01 in
        Alcotest.(check bool) "the first send waits" true (Lwt.is_sleeping waiting_send);
        let%lwt () = write_text pipes.reply_writer (String.make 65 'x') in
        let%lwt () = expect_message_too_large ~cap:64 (pipes.transport.receive ()) in
        let expect_failure_within_a_second ~send_name sending =
          Lwt.pick
            [
              expect_message_too_large ~cap:64 sending;
              (let%lwt () = Lwt_unix.sleep 1.0 in
               Alcotest.failf "%s still waits 1 s after the pipe failed" send_name);
            ]
        in
        let%lwt () = expect_failure_within_a_second ~send_name:"the waiting send" waiting_send in
        expect_failure_within_a_second ~send_name:"the queued send" queued_send));
    Lwt_test_helpers.define_test "an 8 MiB message read in 64 KiB pieces is copied at most twice" (fun () ->
      let message_size = 8 * one_mib in
      let message_and_nul = Bytes.make (message_size + 1) 'x' in
      Bytes.set message_and_nul 0 'a';
      Bytes.set message_and_nul (message_size - 1) 'z';
      Bytes.set message_and_nul message_size '\000';
      with_pipes ~max_message_size:(2 * message_size) (fun pipes ->
        let rec write_pieces ~offset =
          match message_size - offset with
          | 0 -> write_whole pipes.reply_writer message_and_nul ~offset ~length:1
          | _left ->
            let%lwt () = write_whole pipes.reply_writer message_and_nul ~offset ~length:piece_size in
            write_pieces ~offset:(offset + piece_size)
        in
        let writing = write_pieces ~offset:0 in
        let major_bytes_before = count_major_heap_bytes () in
        let%lwt received = pipes.transport.receive () in
        let allocated = count_major_heap_bytes () -. major_bytes_before in
        let%lwt () = writing in
        let allocation_limit = (2 * message_size) + piece_size in
        Printf.printf "the receive allocated %.0f bytes straight in the major heap, limit %d\n" allocated
          allocation_limit;
        assert (allocated <= float_of_int allocation_limit);
        match received with
        | None -> Alcotest.fail "the pipe ended"
        | Some message ->
          assert (String.length message = message_size);
          assert (message.[0] = 'a');
          assert (message.[message_size - 1] = 'z');
          Lwt.return_unit));
  ]

let close_tests =
  [
    Lwt_test_helpers.define_test "close wakes a waiting receive, and a second close does nothing" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let receiving = pipes.transport.receive () in
        (* close then runs inside a callback, as a program's close usually does *)
        let%lwt () = Lwt_unix.sleep 0.01 in
        assert (Lwt.is_sleeping receiving);
        let%lwt () = pipes.transport.close () in
        let%lwt received = receiving in
        assert (Option.is_none received);
        let%lwt () = expect_closed (pipes.transport.send "{}") in
        pipes.transport.close ()));
    Lwt_test_helpers.define_test "close wakes a send waiting on a full pipe" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let sending = pipes.transport.send (String.make one_mib 'a') in
        let%lwt () = Lwt_unix.sleep 0.01 in
        assert (Lwt.is_sleeping sending);
        let%lwt () = pipes.transport.close () in
        expect_closed sending));
    Lwt_test_helpers.define_test "close drops the bytes of a message that has no NUL yet" (fun () ->
      with_pipes ~max_message_size:(4 * one_mib) (fun pipes ->
        let receiving = pipes.transport.receive () in
        let%lwt () = write_text pipes.reply_writer (String.make one_mib 'x') in
        (* the receive reads the last bytes, which have no NUL either *)
        let%lwt () = Lwt_unix.sleep 0.01 in
        assert (Lwt.is_sleeping receiving);
        let live_bytes_before_close = count_live_bytes () in
        let%lwt () = pipes.transport.close () in
        let%lwt received = receiving in
        let freed_bytes = live_bytes_before_close - count_live_bytes () in
        Alcotest.(check (option string)) "message" None received;
        Alcotest.(check bool)
          (Printf.sprintf "freed %d bytes, at least half a MiB" freed_bytes)
          true
          (freed_bytes >= one_mib / 2);
        Lwt.return_unit));
    Lwt_test_helpers.define_test "a close from a callback that the first close woke waits for that close" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let receiving = pipes.transport.receive () in
        let second_closing = ref None in
        Lwt.on_success receiving (fun (_received : string option) ->
          second_closing := Some (Lwt.apply pipes.transport.close ()));
        let first_closing, resolve_first_closing = Lwt.wait () in
        (* a timer callback runs outside any Lwt callback, so the first close wakes the receive at once *)
        let (_timer : Lwt_engine.event) =
          Lwt_engine.on_timer 0.0 false (fun timer ->
            Lwt_engine.stop_event timer;
            Lwt.on_any (pipes.transport.close ()) (Lwt.wakeup resolve_first_closing)
              (Lwt.wakeup_exn resolve_first_closing))
        in
        let%lwt () = first_closing in
        match !second_closing with
        | None -> Alcotest.fail "the first close did not end the receive"
        | Some closing -> closing));
  ]

let list_blocked_signals () = Thread.sigmask Unix.SIG_BLOCK [] |> List.sort Int.compare

(* a send to a pipe whose reader closed fails with Closed, and leaves the thread's signal mask as it was *)
let send_to_closed_pipe () =
  with_pipes ~max_message_size:one_mib (fun pipes ->
    let%lwt () = Lwt_unix.close pipes.command_reader in
    let blocked_before = list_blocked_signals () in
    let%lwt () = expect_closed (pipes.transport.send "{}") in
    assert (list_blocked_signals () = blocked_before);
    Lwt.return_unit)

(* a case under a 5 s alarm, so a wait for a SIGPIPE that never comes ends the test with SIGALRM instead of hanging *)
let define_sigpipe_test name scenario =
  Lwt_test_helpers.define_test name (fun () ->
    let (_previous_mask : int list) = Thread.sigmask Unix.SIG_UNBLOCK [ Sys.sigpipe ] in
    let (_seconds_left : int) = Unix.alarm 5 in
    Lwt.finalize scenario (fun () ->
      let (_seconds_left : int) = Unix.alarm 0 in
      Lwt.return_unit))

(* SIGPIPE set to [behavior] for [scenario], and set back to what it was after *)
let with_sigpipe_behavior behavior scenario =
  let previous_behavior = Sys.signal Sys.sigpipe behavior in
  Lwt.finalize scenario (fun () ->
    Sys.set_signal Sys.sigpipe previous_behavior;
    Lwt.return_unit)

let is_sigpipe_pending () = List.mem Sys.sigpipe (Unix.sigpending ())

(* SIGPIPE blocked by the program for [scenario]; one left pending is taken before the unblock, so a failure shows *)
let with_sigpipe_blocked_by_program scenario =
  let (_previous_mask : int list) = Thread.sigmask Unix.SIG_BLOCK [ Sys.sigpipe ] in
  Lwt.finalize scenario (fun () ->
    (match is_sigpipe_pending () with
    | false -> ()
    | true ->
      let (_taken_signal : int) = Thread.wait_signal [ Sys.sigpipe ] in
      ());
    let (_blocked_mask : int list) = Thread.sigmask Unix.SIG_UNBLOCK [ Sys.sigpipe ] in
    Lwt.return_unit)

(* the program's own write to a pipe whose reader it closed; with SIGPIPE blocked, its SIGPIPE stays pending *)
let write_to_pipe_without_reader () =
  let own_reader, own_writer = Unix.pipe ~cloexec:true () in
  Unix.close own_reader;
  let got_broken_pipe =
    match Unix.single_write_substring own_writer "x" 0 1 with
    | (_written : int) -> false
    | exception Unix.Unix_error (Unix.EPIPE, _call, _argument) -> true
  in
  Unix.close own_writer;
  assert got_broken_pipe

(* checks [condition] every 10 ms *)
let rec wait_until condition ~tries_left =
  match condition (), tries_left with
  | true, _tries_left -> Lwt.return_unit
  | false, 0 -> Lwt.return_unit
  | false, _tries_left ->
    let%lwt () = Lwt_unix.sleep 0.01 in
    wait_until condition ~tries_left:(tries_left - 1)

let sigpipe_setting_name = "a send to a closed pipe keeps the program's SIGPIPE setting"

let sigpipe_tests =
  [
    define_sigpipe_test (sigpipe_setting_name ^ ": default") (fun () ->
      with_sigpipe_behavior Sys.Signal_default (fun () ->
        let%lwt () = send_to_closed_pipe () in
        (match Sys.signal Sys.sigpipe Sys.Signal_default with
        | Sys.Signal_default -> ()
        | Sys.Signal_ignore | Sys.Signal_handle _ -> Alcotest.fail "SIGPIPE is no longer the default");
        Lwt.return_unit));
    define_sigpipe_test (sigpipe_setting_name ^ ": an OCaml handler") (fun () ->
      let handler_runs = ref 0 in
      let handler (_signal : int) = incr handler_runs in
      with_sigpipe_behavior (Sys.Signal_handle handler) (fun () ->
        let%lwt () = send_to_closed_pipe () in
        (* OCaml runs the handler of a caught signal later, at a poll point *)
        let%lwt () = Lwt.pause () in
        assert (!handler_runs = 0);
        (match Sys.signal Sys.sigpipe (Sys.Signal_handle handler) with
        | Sys.Signal_handle installed -> assert (installed == handler)
        | Sys.Signal_default | Sys.Signal_ignore -> Alcotest.fail "the OCaml handler is gone");
        Lwt.return_unit));
    define_sigpipe_test (sigpipe_setting_name ^ ": a C handler from Lwt_unix.on_signal") (fun () ->
      let handler_runs = ref 0 in
      let handler_id = Lwt_unix.on_signal Sys.sigpipe (fun (_signal : int) -> incr handler_runs) in
      Lwt.finalize
        (fun () ->
          let%lwt () = send_to_closed_pipe () in
          (* Lwt runs this handler once its loop reads the signal's notification *)
          let%lwt () = Lwt_unix.sleep 0.05 in
          assert (!handler_runs = 0);
          Unix.kill (Unix.getpid ()) Sys.sigpipe;
          let%lwt () = wait_until (fun () -> !handler_runs > 0) ~tries_left:100 in
          let%lwt () = Lwt_unix.sleep 0.05 in
          assert (!handler_runs = 1);
          Lwt.return_unit)
        (fun () ->
          Lwt_unix.disable_signal_handler handler_id;
          Lwt.return_unit));
    define_sigpipe_test (sigpipe_setting_name ^ ": ignored") (fun () ->
      with_sigpipe_behavior Sys.Signal_ignore (fun () ->
        let%lwt () = send_to_closed_pipe () in
        assert (not (is_sigpipe_pending ()));
        (match Sys.signal Sys.sigpipe Sys.Signal_ignore with
        | Sys.Signal_ignore -> ()
        | Sys.Signal_default | Sys.Signal_handle _ -> Alcotest.fail "SIGPIPE is no longer ignored");
        Lwt.return_unit));
    define_sigpipe_test (sigpipe_setting_name ^ ": blocked by the program") (fun () ->
      with_sigpipe_behavior Sys.Signal_default (fun () ->
        with_sigpipe_blocked_by_program (fun () ->
          let%lwt () = send_to_closed_pipe () in
          assert (not (is_sigpipe_pending ()));
          Lwt.return_unit)));
    define_sigpipe_test (sigpipe_setting_name ^ ": blocked by the program, with one already pending, which stays")
      (fun () ->
      with_sigpipe_behavior Sys.Signal_default (fun () ->
        with_sigpipe_blocked_by_program (fun () ->
          write_to_pipe_without_reader ();
          assert (is_sigpipe_pending ());
          let%lwt () = send_to_closed_pipe () in
          (* the transport cannot tell its SIGPIPE from the program's, so it takes none *)
          assert (is_sigpipe_pending ());
          let (_taken_signal : int) = Thread.wait_signal [ Sys.sigpipe ] in
          assert (not (is_sigpipe_pending ()));
          Lwt.return_unit)));
  ]

let first_load_event = {|{"method":"Page.loadEventFired","params":{"timestamp":1}}|} ^ "\000"
let second_load_event = {|{"method":"Page.loadEventFired","params":{"timestamp":2}}|} ^ "\000"

(* writes [text] to the reply pipe at once, with no Lwt wait before or after *)
let write_at_once fd text =
  let written = Unix.write_substring (Lwt_unix.unix_file_descr fd) text 0 (String.length text) in
  Alcotest.(check int) "bytes written at once" (String.length text) written

(* fails unless a next_event wait started in the first one's continuation gets its event within 1 s *)
let wait_for_two_load_events connection =
  let both_events =
    let%lwt (_first : Cdp.Page.Load_event_fired.params) =
      Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event
    in
    let%lwt (_second : Cdp.Page.Load_event_fired.params) =
      Cdp_lwt.Connection.next_event connection Cdp.Page.Load_event_fired.event
    in
    Lwt.return_unit
  in
  Lwt.pick
    [
      both_events;
      (let%lwt () = Lwt_unix.sleep 1.0 in
       Alcotest.fail "the two next_event waits did not both get their event within 1 s");
    ]

(* the Lwt.pause calls made while [run] runs; Lwt_unix makes one after each read that had to wait *)
let count_pauses run =
  let pause_count = ref 0 in
  Lwt.register_pause_notifier (fun (_paused_count : int) -> incr pause_count);
  Lwt.finalize
    (fun () ->
      let%lwt () = run () in
      Lwt.return !pause_count)
    (fun () ->
      Lwt.register_pause_notifier ignore;
      Lwt.return_unit)

(* starts a receive, checks that it waits on the read, then writes "m\000" and expects Some "m", [remaining] times *)
let rec receive_each_after_its_write ~reply_writer ~receive ~remaining =
  match remaining with
  | 0 -> Lwt.return_unit
  | _remaining ->
    let receiving = receive () in
    Alcotest.(check bool) "the receive waits on the read" true (Lwt.is_sleeping receiving);
    write_at_once reply_writer "m\000";
    let%lwt received = receiving in
    Alcotest.(check (option string)) "message" (Some "m") received;
    receive_each_after_its_write ~reply_writer ~receive ~remaining:(remaining - 1)

let with_plain_pipe scenario =
  let reader, writer = Unix.pipe ~cloexec:true () in
  let reader = wrap_nonblocking_fd reader in
  let writer = wrap_nonblocking_fd writer in
  Lwt.finalize
    (fun () -> scenario ~reader ~writer)
    (fun () ->
      let%lwt () = Lwt_unix.close reader in
      Lwt_unix.close writer)

(* one Lwt_unix.read of "m\000", e.g. Some "m" *)
let read_plain_message reader () =
  let buffer = Bytes.create 2 in
  let%lwt count = Lwt_unix.read reader buffer 0 2 in
  Lwt.return (Some (Bytes.sub_string buffer 0 (count - 1)))

let message_turn_tests =
  [
    Lwt_test_helpers.define_test
      "two events in one write: a next_event wait started when the first arrives gets the second" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        (* the connection's first receive now waits on the read *)
        let connection = Cdp_lwt.Connection.create pipes.transport in
        let waiting = wait_for_two_load_events connection in
        write_at_once pipes.reply_writer (first_load_event ^ second_load_event);
        waiting));
    Lwt_test_helpers.define_test
      "a read that ends at the first event's NUL: the second event, written before the next receive, reaches a wait \
       started when the first arrives" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        let is_second_event_written = ref false in
        (* writes the second event once the first is read, before the connection asks for the next message *)
        let receive () =
          let%lwt message = pipes.transport.receive () in
          (match !is_second_event_written with
          | true -> ()
          | false ->
            is_second_event_written := true;
            write_at_once pipes.reply_writer second_load_event);
          Lwt.return message
        in
        let connection = Cdp_lwt.Connection.create { pipes.transport with receive } in
        let waiting = wait_for_two_load_events connection in
        write_at_once pipes.reply_writer first_load_event;
        waiting));
    Lwt_test_helpers.define_test "a close during the deferred turn gives None" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        write_at_once pipes.reply_writer "a\000";
        (* from here on the code runs inside a callback, so the receive's turn comes after it returns to Lwt *)
        let%lwt () = Lwt.pause () in
        let receiving = pipes.transport.receive () in
        Alcotest.(check bool) "the receive waits for its turn" true (Lwt.is_sleeping receiving);
        let closing = pipes.transport.close () in
        let%lwt received = receiving in
        let%lwt () = closing in
        Alcotest.(check (option string)) "message" None received;
        Lwt.return_unit));
    Lwt_test_helpers.define_test "the next receive gets the message a cancelled receive did not take, once" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        write_at_once pipes.reply_writer "a\000b\000c\000";
        (* from here on the code runs inside a callback, so the receive's turn comes after it returns to Lwt *)
        let%lwt () = Lwt.pause () in
        let cancelled = pipes.transport.receive () in
        Alcotest.(check bool) "the receive waits for its turn" true (Lwt.is_sleeping cancelled);
        Lwt.cancel cancelled;
        let%lwt first = pipes.transport.receive () in
        let%lwt second = pipes.transport.receive () in
        Alcotest.(check (list (option string))) "messages" [ Some "a"; Some "b" ] [ first; second ];
        Alcotest.(check bool)
          "the cancelled receive failed with Canceled" true
          (Lwt.state cancelled = Lwt.Fail Lwt.Canceled);
        Lwt.return_unit));
    Lwt_test_helpers.define_test
      "a message the receive had to wait for takes no more Lwt.pause calls than a plain Lwt_unix.read, 100 times"
      (fun () ->
      let%lwt plain_read_pauses =
        with_plain_pipe (fun ~reader ~writer ->
          count_pauses (fun () ->
            receive_each_after_its_write ~reply_writer:writer ~receive:(read_plain_message reader) ~remaining:100))
      in
      let%lwt transport_pauses =
        with_pipes ~max_message_size:one_mib (fun pipes ->
          count_pauses (fun () ->
            receive_each_after_its_write ~reply_writer:pipes.reply_writer ~receive:pipes.transport.receive
              ~remaining:100))
      in
      Alcotest.(check int) "pauses, the plain read's count first" plain_read_pauses transport_pauses;
      Lwt.return_unit);
  ]

let one_connection_tests =
  [
    Lwt_test_helpers.define_test
      "a second connection on the transport closes at once, its receive fails with Invalid_argument, and the first \
       still gets the event" (fun () ->
      with_pipes ~max_message_size:one_mib (fun pipes ->
        (* the first connection's receive now waits on the read *)
        let first_connection = Cdp_lwt.Connection.create pipes.transport in
        let second_receive_failures = ref [] in
        let receive () =
          try%lwt pipes.transport.receive ()
          with failure ->
            second_receive_failures := failure :: !second_receive_failures;
            Lwt.fail failure
        in
        let second_connection = Cdp_lwt.Connection.create { pipes.transport with receive } in
        (match !second_receive_failures with
        | [ Invalid_argument _text ] -> ()
        | failures ->
          Alcotest.failf "the second connection's receive failed with [%s], not with one Invalid_argument"
            (failures |> List.map Printexc.to_string |> String.concat "; "));
        (match Lwt.state (Cdp_lwt.Connection.closed second_connection) with
        | Lwt.Return () -> ()
        | Lwt.Sleep | Lwt.Fail _ -> Alcotest.fail "the second connection is still open");
        (match Lwt.state (Cdp_lwt.Connection.call second_connection Cdp.Browser.Get_version.command) with
        | Lwt.Fail Cdp_lwt.Connection.Connection_closed -> ()
        | Lwt.Return _ | Lwt.Sleep | Lwt.Fail _ ->
          Alcotest.fail "a call on the second connection did not fail at once with Connection_closed");
        let waiting = Cdp_lwt.Connection.next_event first_connection Cdp.Page.Load_event_fired.event in
        write_at_once pipes.reply_writer first_load_event;
        let%lwt (_params : Cdp.Page.Load_event_fired.params) = waiting in
        Lwt.return_unit));
  ]

(* the reply to the connection's first call, whose id is 1 *)
let get_version_reply =
  {|{"id":1,"result":{"protocolVersion":"1.3","product":"HeadlessChrome","revision":"r","userAgent":"u","jsVersion":"j"}}|}
  ^ "\000"

(* a file in the temp dir holding [text]; removed after [scenario] *)
let with_temp_file text scenario =
  let path = Filename.temp_file "cdp-full-pipe-" ".bin" in
  Out_channel.with_open_bin path (fun channel -> output_string channel text);
  Lwt.finalize
    (fun () -> scenario path)
    (fun () ->
      Sys.remove path;
      Lwt.return_unit)

let describe_call_outcome calling =
  match%lwt calling with
  | (_version : Cdp.Browser.Get_version.result) -> Lwt.return "the reply"
  | exception Cdp_lwt.Connection.Call_timeout _command_name -> Lwt.return "Call_timeout"
  | exception failure -> Lwt.return (Printexc.to_string failure)

let full_pipe_tests =
  [
    Lwt_test_helpers.define_test
      "250,000 events, then the reply, all readable at once: a call with a 40 ms timeout gets Call_timeout, and a 40 \
       ms timer fires near its time" (fun () ->
      let events = List.init 250_000 (fun (_index : int) -> first_load_event) |> String.concat "" in
      with_temp_file (events ^ get_version_reply) (fun path ->
        (* a read from a file never waits, as a read from a pipe that Chrome keeps full *)
        let reply_file = Unix.openfile path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
        let command_reader, command_writer = Unix.pipe ~cloexec:true () in
        let transport =
          Cdp_lwt.Chrome.For_testing.create_pipe_transport ~max_message_size:one_mib ~read_from:reply_file
            ~write_to:command_writer
        in
        (* the connection reads once the call is registered, so the reply finds the call *)
        let call_registered, resolve_call_registered = Lwt.wait () in
        let receive () =
          let%lwt () = call_registered in
          transport.receive ()
        in
        let connection = Cdp_lwt.Connection.create { transport with receive } in
        let started_at = Unix.gettimeofday () in
        let calling = Cdp_lwt.Connection.call connection ~timeout:0.04 Cdp.Browser.Get_version.command in
        let timer =
          let%lwt () = Lwt_unix.sleep 0.04 in
          Lwt.return (Unix.gettimeofday () -. started_at)
        in
        Lwt.wakeup_later resolve_call_registered ();
        let%lwt call_outcome = describe_call_outcome calling in
        let call_ended_after = Unix.gettimeofday () -. started_at in
        let%lwt timer_fired_after = timer in
        let%lwt () = Cdp_lwt.Connection.close connection in
        Unix.close command_reader;
        Printf.printf "the call ended after %.0f ms with %s; the 40 ms timer fired after %.0f ms\n"
          (call_ended_after *. 1000.) call_outcome (timer_fired_after *. 1000.);
        Alcotest.(check string) "the call's outcome" "Call_timeout" call_outcome;
        Alcotest.(check bool)
          (Printf.sprintf "the timer fired after %.0f ms, under 250 ms" (timer_fired_after *. 1000.))
          true (timer_fired_after < 0.25);
        Lwt.return_unit));
  ]

let () =
  Lwt_main.run
    (Alcotest_lwt.run "cdp-lwt pipe transport"
       [
         "send", send_tests;
         "receive", receive_tests;
         "close", close_tests;
         "SIGPIPE", sigpipe_tests;
         "a message already read", message_turn_tests;
         "a pipe that stays full", full_pipe_tests;
         "one connection", one_connection_tests;
       ])
