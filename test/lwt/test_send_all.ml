(* Send-loop tests with an injected ws_send: short sends, stalls, mid-frame failure, and transport death. *)

exception Socket_full

let always_alive = ref true
let no_death () = assert false
let no_abort (_failure : exn) = assert false

let send_frame ~send_lock ~ws_send payload =
  Cdp_lwt.Curl_transport.send_whole_frame ~send_lock (fun () ->
    Cdp_lwt.Curl_transport.send_all ~alive:always_alive ~death_error:no_death ~abort:no_abort ~ws_send payload)

let tests =
  [
    Lwt_test_helpers.define_test "short sends deliver every byte exactly once, in order" (fun () ->
      (* short sends: at most 7 bytes accepted per call — every byte must
         arrive exactly once, in order *)
      let accepted = Buffer.create 64 in
      let short_sender piece =
        let taken = min 7 (String.length piece) in
        Buffer.add_string accepted (String.sub piece 0 taken);
        taken
      in
      let payload = "the quick brown fox jumps over the lazy dog" in
      let%lwt () =
        Cdp_lwt.Curl_transport.send_all ~alive:always_alive ~death_error:no_death ~abort:no_abort ~ws_send:short_sender
          payload
      in
      assert (Buffer.contents accepted = payload);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "stalls are retried and the budget resets on progress" (fun () ->
      (* a stall mid-payload, then progress: budget must reset and the
         payload must still arrive complete *)
      let accepted = Buffer.create 64 in
      let stalls = ref 3 in
      let stalling_sender piece =
        match !stalls with
        | 0 ->
          let taken = min 5 (String.length piece) in
          Buffer.add_string accepted (String.sub piece 0 taken);
          stalls := 3;
          taken
        | _still_stalling ->
          decr stalls;
          raise Socket_full
      in
      let%lwt () =
        Cdp_lwt.Curl_transport.send_all ~stall_budget:4 ~alive:always_alive ~death_error:no_death ~abort:no_abort
          ~ws_send:stalling_sender "twelve bytes"
      in
      assert (Buffer.contents accepted = "twelve bytes");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "exhaustion before the first byte still aborts the transport" (fun () ->
      (* nothing ever accepted: fails after the budget and aborts, since libcurl already holds the frame's start *)
      let aborted = ref false in
      let%lwt () =
        try%lwt
          let%lwt () =
            Cdp_lwt.Curl_transport.send_all ~stall_budget:2 ~alive:always_alive ~death_error:no_death
              ~abort:(fun _failure -> aborted := true)
              ~ws_send:(fun _piece -> raise Socket_full)
              "never sent"
          in
          assert false
        with Socket_full -> Lwt.return_unit
      in
      assert !aborted;
      Lwt.return_unit);
    Lwt_test_helpers.define_test "exhaustion mid-frame aborts the transport with the failure" (fun () ->
      (* failure after partial progress: the frame is half on the wire, so
         the whole transport must be aborted with that failure *)
      let aborted_with = ref None in
      let first_call = ref true in
      let%lwt () =
        try%lwt
          let%lwt () =
            Cdp_lwt.Curl_transport.send_all ~stall_budget:2 ~alive:always_alive ~death_error:no_death
              ~abort:(fun failure -> aborted_with := Some failure)
              ~ws_send:(fun piece ->
                match !first_call with
                | true ->
                  first_call := false;
                  min 4 (String.length piece)
                | false -> raise Socket_full)
              "half sent frame"
          in
          assert false
        with Socket_full -> Lwt.return_unit
      in
      (match !aborted_with with
      | Some Socket_full -> ()
      | _no_abort_or_wrong_failure -> assert false);
      Lwt.return_unit);
    Lwt_test_helpers.define_test "transport death during a stall fails the send typed" (fun () ->
      (* the transport dies during a stall: the send must fail with the
         transport's death error, not keep retrying *)
      let alive = ref true in
      let%lwt () =
        try%lwt
          let%lwt () =
            Cdp_lwt.Curl_transport.send_all ~stall_budget:10 ~alive
              ~death_error:(fun () -> Cdp_lwt.Transport.Closed)
              ~abort:no_abort
              ~ws_send:(fun _piece ->
                alive := false;
                raise Socket_full)
              "dies mid-send"
          in
          assert false
        with Cdp_lwt.Transport.Closed -> Lwt.return_unit
      in
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a cancel mid-frame returns at once, and the frame finishes before the next one starts"
      (fun () ->
      (* cancel mid-frame: Canceled at once, the frame finishes, then the next one *)
      let send_lock = Lwt_mutex.create () in
      let wire = Buffer.create 64 in
      let socket_full = ref true in
      let accept piece taken =
        Buffer.add_string wire (String.sub piece 0 taken);
        taken
      in
      let send_four_then_stall piece =
        match !socket_full, Buffer.length wire with
        | false, _any_length -> accept piece (String.length piece)
        | true, 0 -> accept piece (min 4 (String.length piece))
        | true, _already_started -> raise Socket_full
      in
      let first = send_frame ~send_lock ~ws_send:send_four_then_stall "AAAAAAAAAA" in
      assert (Buffer.contents wire = "AAAA");
      Lwt.cancel first;
      assert (Lwt.state first = Lwt.Fail Lwt.Canceled);
      let second = send_frame ~send_lock ~ws_send:send_four_then_stall "BBBB" in
      socket_full := false;
      let%lwt () = second in
      assert (Buffer.contents wire = "AAAAAAAAAABBBB");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a cancel while queued for the lock sends nothing" (fun () ->
      (* cancel while queued for the lock: that frame is never sent *)
      let send_lock = Lwt_mutex.create () in
      let wire = Buffer.create 64 in
      let socket_full = ref true in
      let send_when_drained piece =
        match !socket_full with
        | true -> raise Socket_full
        | false ->
          Buffer.add_string wire piece;
          String.length piece
      in
      let first = send_frame ~send_lock ~ws_send:send_when_drained "AAAA" in
      let queued = send_frame ~send_lock ~ws_send:send_when_drained "BBBB" in
      Lwt.cancel queued;
      assert (Lwt.state queued = Lwt.Fail Lwt.Canceled);
      socket_full := false;
      let%lwt () = first in
      let%lwt () = send_frame ~send_lock ~ws_send:send_when_drained "CCCC" in
      assert (Buffer.contents wire = "AAAACCCC");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "a cancel after the first try finishes the frame, even with 0 bytes reported"
      (fun () ->
      (* cancel after the first try but before the first byte: the frame still finishes, then the next one *)
      let send_lock = Lwt_mutex.create () in
      let wire = Buffer.create 64 in
      let socket_full = ref true in
      let send_when_drained piece =
        match !socket_full with
        | true -> raise Socket_full
        | false ->
          Buffer.add_string wire piece;
          String.length piece
      in
      let stalled = send_frame ~send_lock ~ws_send:send_when_drained "AAAA" in
      Lwt.cancel stalled;
      assert (Lwt.state stalled = Lwt.Fail Lwt.Canceled);
      socket_full := false;
      let%lwt () = send_frame ~send_lock ~ws_send:send_when_drained "CCCC" in
      assert (Buffer.contents wire = "AAAACCCC");
      Lwt.return_unit);
    Lwt_test_helpers.define_test "the payload is copied only after bytes went out, never on a retry" (fun () ->
      (* the first try gets the payload itself, and a retry after a stall or a 0-byte send reuses the piece *)
      let payload = "twelve bytes" in
      let offered = ref [] in
      let accept_five_then_stall_then_nothing piece =
        offered := piece :: !offered;
        match List.length !offered with
        | 1 -> 5
        | 2 -> raise Socket_full
        | 3 -> 0
        | _final_try -> String.length piece
      in
      let%lwt () =
        Cdp_lwt.Curl_transport.send_all ~alive:always_alive ~death_error:no_death ~abort:no_abort
          ~ws_send:accept_five_then_stall_then_nothing payload
      in
      let tries = !offered |> List.rev |> Array.of_list in
      assert (Array.length tries = 4);
      assert (tries.(0) == payload);
      assert (String.equal tries.(1) "e bytes");
      assert (tries.(2) == tries.(1));
      assert (tries.(3) == tries.(1));
      Lwt.return_unit);
  ]

let () = Lwt_main.run (Alcotest_lwt.run "cdp-lwt send_all" [ "send_all", tests ])
