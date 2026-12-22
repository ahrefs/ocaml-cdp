(* Frame-reassembly tests: chunked frames, fragmented messages, interleaved
   control frames — sequences a fast localhost Chrome never produces. *)

open Cdp_lwt.Curl_transport.For_testing

let max_message_size = Cdp_lwt.Curl_transport.default_max_message_size

(* feeds one payload frame chunk by chunk, with the offset and bytes left libcurl gives each; the outcome of each chunk *)
let add_frame reassembly ~max_message_size ~is_final_frame chunks =
  let frame_size = chunks |> List.map String.length |> List.fold_left ( + ) 0 in
  let rec add_from ~offset chunks =
    match chunks with
    | [] -> []
    | text :: later_chunks ->
      let bytes_left = frame_size - offset - String.length text in
      let outcome = add_chunk reassembly ~max_message_size ~text ~is_payload:true ~is_final_frame ~offset ~bytes_left in
      outcome :: add_from ~offset:(offset + String.length text) later_chunks
  in
  add_from ~offset:0 chunks

let add_ping reassembly =
  add_chunk reassembly ~max_message_size ~text:"PING" ~is_payload:false ~is_final_frame:true ~offset:0 ~bytes_left:0

let add_first_chunk reassembly ~max_message_size ~is_final_frame ~text ~bytes_left =
  add_chunk reassembly ~max_message_size ~text ~is_payload:true ~is_final_frame ~offset:0 ~bytes_left

let chunk_size = 4096
let big_frame_size = 8 * 1024 * 1024

(* the big frame's first byte is 'a' and its last 'z' *)
let big_frame_chunk = "a" ^ String.make (chunk_size - 2) 'x' ^ "z"

(* feeds the 8 MiB frame from [offset] to its end, 4 KiB at a time; the outcome of its last chunk *)
let rec add_big_frame_from reassembly ~offset =
  let bytes_left = big_frame_size - offset - chunk_size in
  match
    add_chunk reassembly ~max_message_size ~text:big_frame_chunk ~is_payload:true ~is_final_frame:true ~offset
      ~bytes_left
  with
  | (Ignored | Complete _ | Over_cap) as outcome -> outcome
  | Accumulating -> add_big_frame_from reassembly ~offset:(offset + chunk_size)

let is_big_frame_complete outcome =
  match outcome with
  | Ignored | Accumulating | Over_cap -> false
  | Complete message ->
    String.length message = big_frame_size && message.[0] = 'a' && message.[big_frame_size - 1] = 'z'

let test_single_chunk () =
  let reassembly = create_reassembly () in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "hello" ] = [ Complete "hello" ])

(* one large frame arriving in several chunks (bytesleft > 0 until the last) *)
let test_frame_in_chunks () =
  let reassembly = create_reassembly () in
  assert (
    add_frame reassembly ~max_message_size ~is_final_frame:true [ "one "; "large "; "frame" ]
    = [ Accumulating; Accumulating; Complete "one large frame" ])

let test_buffer_starts_clean () =
  let reassembly = create_reassembly () in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "first|" ] = [ Accumulating ]);
  assert (add_ping reassembly = Ignored);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "second" ] = [ Complete "first|second" ]);
  assert (
    add_frame reassembly ~max_message_size ~is_final_frame:true [ "fre"; "sh" ] = [ Accumulating; Complete "fresh" ]);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "again" ] = [ Complete "again" ])

(* the last frame of a split message is empty *)
let test_empty_final_chunk () =
  let reassembly = create_reassembly () in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "tail" ] = [ Accumulating ]);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "" ] = [ Complete "tail" ])

let test_big_frame_allocated_once () =
  let reassembly = create_reassembly () in
  let allocated_before = Gc.allocated_bytes () in
  let outcome = add_big_frame_from reassembly ~offset:0 in
  let allocated = Gc.allocated_bytes () -. allocated_before in
  assert (allocated <= float_of_int (big_frame_size + (64 * 1024)));
  assert (is_big_frame_complete outcome)

(* by its flags the last frame looks like a new message: final, at offset 0 *)
let test_message_over_three_frames () =
  let reassembly = create_reassembly () in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "fir"; "st|" ] = [ Accumulating; Accumulating ]);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "second|" ] = [ Accumulating ]);
  assert (add_ping reassembly = Ignored);
  assert (
    add_frame reassembly ~max_message_size ~is_final_frame:true [ "thi"; "rd" ]
    = [ Accumulating; Complete "first|second|third" ]);
  assert (count_held_bytes reassembly = 0)

let test_frame_over_cap () =
  let reassembly = create_reassembly () in
  let max_message_size = big_frame_size in
  let allocated_before = Gc.allocated_bytes () in
  let outcome =
    add_first_chunk reassembly ~max_message_size ~is_final_frame:true ~text:big_frame_chunk
      ~bytes_left:(max_message_size + 1 - chunk_size)
  in
  let allocated = Gc.allocated_bytes () -. allocated_before in
  assert (outcome = Over_cap);
  assert (allocated < float_of_int (64 * 1024));
  assert (count_held_bytes reassembly = 0)

(* 9 bytes arrived, under the cap of 10, but the third frame says it takes the message to 11 *)
let test_frames_over_cap_together () =
  let reassembly = create_reassembly () in
  let max_message_size = 10 in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "0123" ] = [ Accumulating ]);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "4567" ] = [ Accumulating ]);
  assert (add_first_chunk reassembly ~max_message_size ~is_final_frame:true ~text:"8" ~bytes_left:2 = Over_cap);
  assert (count_held_bytes reassembly = 0)

(* ocurl wraps a frame length of 2^62 bytes or more to a negative bytes_left, and max_int must not wrap the frame's size *)
let test_frame_length_past_int () =
  let reassembly = create_reassembly () in
  let max_message_size = 10 in
  List.iter
    (fun bytes_left ->
      assert (add_first_chunk reassembly ~max_message_size ~is_final_frame:true ~text:"8" ~bytes_left = Over_cap);
      assert (add_first_chunk reassembly ~max_message_size ~is_final_frame:false ~text:"8" ~bytes_left = Over_cap);
      assert (count_held_bytes reassembly = 0);
      assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "0123" ] = [ Accumulating ]);
      assert (add_first_chunk reassembly ~max_message_size ~is_final_frame:true ~text:"8" ~bytes_left = Over_cap);
      assert (count_held_bytes reassembly = 0))
    [ max_int; max_int - 1; -1; min_int ];
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "small" ] = [ Complete "small" ])

let test_message_at_cap () =
  let reassembly = create_reassembly () in
  let max_message_size = 10 in
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "0123456789" ] = [ Complete "0123456789" ]);
  assert (
    add_frame reassembly ~max_message_size ~is_final_frame:true [ "01234"; "56789" ]
    = [ Accumulating; Complete "0123456789" ]);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "01234" ] = [ Accumulating ]);
  assert (
    add_frame reassembly ~max_message_size ~is_final_frame:true [ "567"; "89" ]
    = [ Accumulating; Complete "0123456789" ])

let test_nothing_held_between_messages () =
  let reassembly = create_reassembly () in
  assert (
    add_first_chunk reassembly ~max_message_size ~is_final_frame:true ~text:big_frame_chunk
      ~bytes_left:(big_frame_size - chunk_size)
    = Accumulating);
  assert (count_held_bytes reassembly = big_frame_size);
  assert (add_big_frame_from reassembly ~offset:chunk_size |> is_big_frame_complete);
  assert (count_held_bytes reassembly = 0);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "small" ] = [ Complete "small" ]);
  assert (count_held_bytes reassembly = 0);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:false [ "split|" ] = [ Accumulating ]);
  assert (count_held_bytes reassembly > 0);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "message" ] = [ Complete "split|message" ]);
  assert (count_held_bytes reassembly = 0);
  assert (add_frame reassembly ~max_message_size:8 ~is_final_frame:false [ "abcde" ] = [ Accumulating ]);
  assert (add_frame reassembly ~max_message_size:8 ~is_final_frame:true [ "fghi" ] = [ Over_cap ]);
  assert (count_held_bytes reassembly = 0);
  assert (add_frame reassembly ~max_message_size ~is_final_frame:true [ "small" ] = [ Complete "small" ])

let test_one_message_too_large_exception () =
  try raise (Cdp_lwt.Transport.Message_too_large 64)
  with Cdp_lwt.Curl_transport.Message_too_large 64 as caught_exception ->
    assert (Printexc.to_string caught_exception = "Cdp_lwt.Transport.Message_too_large: cap 64 bytes")

let () =
  Alcotest.run "cdp-lwt reassembly"
    [
      ( "reassembly",
        [
          Alcotest.test_case "an unfragmented single-chunk message completes at once" `Quick test_single_chunk;
          Alcotest.test_case "a frame split into chunks reassembles in order" `Quick test_frame_in_chunks;
          Alcotest.test_case "the buffer starts clean after each completed message" `Quick test_buffer_starts_clean;
          Alcotest.test_case "an empty final chunk completes the pending message" `Quick test_empty_final_chunk;
          Alcotest.test_case "an 8 MiB frame in 4 KiB chunks is allocated once" `Quick test_big_frame_allocated_once;
          Alcotest.test_case "a message over three frames with a ping between two of them comes out whole" `Quick
            test_message_over_three_frames;
          Alcotest.test_case "a frame larger than the cap fails at its first chunk" `Quick test_frame_over_cap;
          Alcotest.test_case "frames that pass the cap together fail at the frame that passes it" `Quick
            test_frames_over_cap_together;
          Alcotest.test_case "a frame of 2^62 bytes or more fails at its first chunk" `Quick test_frame_length_past_int;
          Alcotest.test_case "a message exactly at the cap completes" `Quick test_message_at_cap;
          Alcotest.test_case "nothing is held between two messages" `Quick test_nothing_held_between_messages;
          Alcotest.test_case "Curl_transport.Message_too_large catches Transport.Message_too_large" `Quick
            test_one_message_too_large_exception;
        ] );
    ]
