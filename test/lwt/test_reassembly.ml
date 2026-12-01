(* Frame-reassembly tests: chunked frames, fragmented messages, interleaved
   control frames — sequences a fast localhost Chrome never produces. *)

open Cdp_lwt.Curl_transport.For_testing

let create_feed ~max_retained = accumulate ~max_retained ~message_buffer:(Buffer.create 64)

let test_single_chunk () =
  let feed = create_feed ~max_retained:max_int in
  assert (feed ~chunk:"hello" ~is_payload:true ~is_final:true = Complete "hello")

(* one large frame arriving in several chunks (bytesleft > 0 until the last) *)
let test_frame_in_chunks () =
  let feed = create_feed ~max_retained:max_int in
  assert (feed ~chunk:"one " ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"large " ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"frame" ~is_payload:true ~is_final:true = Complete "one large frame")

(* continuation frames with a control frame's chunk in the middle: control payloads must not leak in *)
let test_fragments_around_control_frame () =
  let feed = create_feed ~max_retained:max_int in
  assert (feed ~chunk:"first|" ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"PING" ~is_payload:false ~is_final:false = Ignored);
  assert (feed ~chunk:"second|" ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"third" ~is_payload:true ~is_final:true = Complete "first|second|third")

let test_buffer_starts_clean () =
  let feed = create_feed ~max_retained:max_int in
  assert (feed ~chunk:"first|" ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"PING" ~is_payload:false ~is_final:false = Ignored);
  assert (feed ~chunk:"second" ~is_payload:true ~is_final:true = Complete "first|second");
  assert (feed ~chunk:"fresh" ~is_payload:true ~is_final:true = Complete "fresh")

let test_empty_final_chunk () =
  let feed = create_feed ~max_retained:max_int in
  assert (feed ~chunk:"tail" ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"" ~is_payload:true ~is_final:true = Complete "tail")

(* a message past max_retained resets the buffer instead of clearing it; assembly keeps working afterwards *)
let test_oversized_message () =
  let feed = create_feed ~max_retained:8 in
  assert (feed ~chunk:"0123456789" ~is_payload:true ~is_final:true = Complete "0123456789");
  assert (feed ~chunk:"next " ~is_payload:true ~is_final:false = Accumulating);
  assert (feed ~chunk:"message" ~is_payload:true ~is_final:true = Complete "next message")

let () =
  Alcotest.run "cdp-lwt reassembly"
    [
      ( "reassembly",
        [
          Alcotest.test_case "an unfragmented single-chunk message completes at once" `Quick test_single_chunk;
          Alcotest.test_case "a frame split into chunks reassembles in order" `Quick test_frame_in_chunks;
          Alcotest.test_case "fragments reassemble across an interleaved control frame" `Quick
            test_fragments_around_control_frame;
          Alcotest.test_case "the buffer starts clean after each completed message" `Quick test_buffer_starts_clean;
          Alcotest.test_case "an empty final chunk completes the pending message" `Quick test_empty_final_chunk;
          Alcotest.test_case "an oversized message releases the buffer and assembly continues" `Quick
            test_oversized_message;
        ] );
    ]
