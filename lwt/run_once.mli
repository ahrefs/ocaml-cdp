(* [make action] gives a function whose first call runs [action]; a later call, even from a callback that the first
   run woke, waits for that run *)
val make : (unit -> unit Lwt.t) -> unit -> unit Lwt.t
