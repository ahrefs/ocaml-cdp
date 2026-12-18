(* the event waiters of one connection, filed by session, then event name, then registration number *)

type t

type kind =
  | One_shot
  | Persistent

type waiter = private {
  order : int;
  wanted_session : string option;
  event_name : string;
  kind : kind;
  deliver : event_session:string option -> Cdp_json.t -> unit;
  abandon : exn -> unit;
}

type delivered = {
  waits : waiter list;
  handlers : waiter list;
}

val create : unit -> t

(* files a new waiter under the next registration number, e.g. 1 for the first waiter of [t] *)
val add :
  t ->
  session:string option ->
  event_name:string ->
  kind:kind ->
  deliver:(event_session:string option -> Cdp_json.t -> unit) ->
  abandon:(exn -> unit) ->
  waiter

(* removes the waiter; a waiter already removed or taken changes nothing *)
val remove : t -> waiter -> unit

(* the waiters an event reaches, oldest first: the event's session and the waiters without a session, or only the
   waiters without a session when the event has none; the waits are removed *)
val take_delivered : t -> session:string option -> event_name:string -> delivered

(* removes the session's waiters and returns them, in no set order *)
val take_session : t -> session:string option -> waiter list

(* removes every waiter and returns them, in no set order; registration numbers keep going up *)
val take_all : t -> waiter list

val count_waiters : t -> event_name:string -> int
val count_all_waiters : t -> int
val count_sessions_with_waiters : t -> int
