(* the transport of a Chrome started with --remote-debugging-pipe, over our ends of its fd 4 ([read_from]) and fd 3
   ([write_to]); both must be close-on-exec, and [create] makes them non-blocking *)
val create : max_message_size:int -> read_from:Unix.file_descr -> write_to:Unix.file_descr -> Transport.t
