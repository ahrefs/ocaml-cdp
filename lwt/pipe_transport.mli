(** The transport of a Chrome started with [--remote-debugging-pipe]. Chrome reads commands on its fd 3 and writes
    replies and events on its fd 4; each message is a JSON text followed by a NUL byte. [read_from] is our end of
    Chrome's fd 4, [write_to] our end of its fd 3. Both must be close-on-exec; [create] makes them non-blocking.
    A write runs on the calling thread with SIGPIPE blocked for that thread, and a SIGPIPE it caused is taken before the
    unblock, so a write after Chrome died fails with [Transport.Closed] instead of killing the program, and the
    program's SIGPIPE setting is never changed. When the program blocks SIGPIPE itself, a write takes the SIGPIPE it
    caused only when none was pending before it.

    [receive] hands over a message it had to wait for as soon as its read ends: the pipe adds no pause to it. A message
    that Chrome had already sent, which an earlier read holds or the kernel still has, comes one [Lwt.wakeup_later]
    turn later: after the code that the previous message itself woke, such as the continuation of the call it answered
    or of a [Connection.next_event] wait. Code that this code wakes in turn, for example through an [Lwt_mutex], can run
    after the next message. A [receive] cancelled before its turn leaves the message for the next [receive], and a
    [close] before its turn makes it return [None]. When Chrome keeps the pipe full, so that each read finds bytes at
    once, the pipe pauses once per read, with [Lwt.pause] before the next read, so timers such as a call's timeout can
    run. *)
val create : max_message_size:int -> read_from:Unix.file_descr -> write_to:Unix.file_descr -> Transport.t

(** [make_run_once action] runs [action] at its first call. A later call, even one from a callback that the first run
    woke, waits for that run. *)
val make_run_once : (unit -> unit Lwt.t) -> unit -> unit Lwt.t
