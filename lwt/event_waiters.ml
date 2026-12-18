type kind =
  | One_shot
  | Persistent

type waiter = {
  (* registration number: next_event waits run first, then on_event handlers, each from the lowest *)
  order : int;
  wanted_session : string option;
  event_name : string;
  (* Persistent waiters (on_event) survive delivery; One_shot (next_event) do not *)
  kind : kind;
  deliver : event_session:string option -> Cdp_json.t -> unit;
  abandon : exn -> unit;
}

type delivered = {
  waits : waiter list;
  handlers : waiter list;
}

module Waiters_by_order = Map.Make (Int)

type t = {
  (* session -> event name -> its waiters by registration number; None holds the waiters without a session *)
  sessions : (string option, (string, waiter Waiters_by_order.t) Hashtbl.t) Hashtbl.t;
  next_order : int ref;
}

let create () = { sessions = Hashtbl.create 16; next_order = ref 0 }

(* every waiter of one session, put in front of [accumulated] *)
let collect_session_waiters session_waiters accumulated =
  Hashtbl.fold
    (fun _name waiters_by_order accumulated ->
      Waiters_by_order.fold (fun _order waiter accumulated -> waiter :: accumulated) waiters_by_order accumulated)
    session_waiters accumulated

let list_all_waiters t =
  Hashtbl.fold
    (fun _session session_waiters accumulated -> collect_session_waiters session_waiters accumulated)
    t.sessions []

(* the next registration number, e.g. 1 for the first waiter of [t] *)
let take_next_order t =
  incr t.next_order;
  !(t.next_order)

let find_waiters_for_event session_waiters ~name =
  Hashtbl.find_opt session_waiters name |> Option.value ~default:Waiters_by_order.empty

(* files the waiter under its session and the event name *)
let add_waiter t waiter =
  let session_waiters =
    match Hashtbl.find_opt t.sessions waiter.wanted_session with
    | Some session_waiters -> session_waiters
    | None ->
      let session_waiters = Hashtbl.create 4 in
      Hashtbl.replace t.sessions waiter.wanted_session session_waiters;
      session_waiters
  in
  let waiters_by_order = find_waiters_for_event session_waiters ~name:waiter.event_name in
  Hashtbl.replace session_waiters waiter.event_name (Waiters_by_order.add waiter.order waiter waiters_by_order)

let add t ~session ~event_name ~kind ~deliver ~abandon =
  let waiter = { order = take_next_order t; wanted_session = session; event_name; kind; deliver; abandon } in
  add_waiter t waiter;
  waiter

(* removes one waiter; drops the name when it has no waiter left, and the session when it has no name left *)
let remove t waiter =
  match Hashtbl.find_opt t.sessions waiter.wanted_session with
  | None -> ()
  | Some session_waiters ->
  match Hashtbl.find_opt session_waiters waiter.event_name with
  | None -> ()
  | Some waiters_by_order ->
    let remaining = Waiters_by_order.remove waiter.order waiters_by_order in
    (match Waiters_by_order.is_empty remaining with
    | false -> Hashtbl.replace session_waiters waiter.event_name remaining
    | true -> Hashtbl.remove session_waiters waiter.event_name);
    (match Hashtbl.length session_waiters with
    | 0 -> Hashtbl.remove t.sessions waiter.wanted_session
    | _names_left -> ())

let find_waiters_by_order t ~session ~name =
  match Hashtbl.find_opt t.sessions session with
  | None -> Waiters_by_order.empty
  | Some session_waiters -> find_waiters_for_event session_waiters ~name

(* the waiters an event reaches, oldest first: the event's session and the waiters without a session, or only the
   waiters without a session when the event has none *)
let find_delivered_waiters t ~session ~name =
  let waiters_without_session = find_waiters_by_order t ~session:None ~name in
  let delivered_waiters =
    match session with
    | None -> waiters_without_session
    | Some _session_name ->
      Waiters_by_order.union
        (fun _order session_waiter _same_order_never_happens -> Some session_waiter)
        (find_waiters_by_order t ~session ~name)
        waiters_without_session
  in
  Waiters_by_order.fold (fun _order waiter accumulated -> waiter :: accumulated) delivered_waiters [] |> List.rev

let take_delivered t ~session ~event_name =
  let waits, handlers =
    find_delivered_waiters t ~session ~name:event_name
    |> List.partition (fun waiter ->
      match waiter.kind with
      | One_shot -> true
      | Persistent -> false)
  in
  List.iter (remove t) waits;
  { waits; handlers }

(* removes the session's whole table and returns its waiters *)
let take_session t ~session =
  match Hashtbl.find_opt t.sessions session with
  | None -> []
  | Some session_waiters ->
    Hashtbl.remove t.sessions session;
    collect_session_waiters session_waiters []

let take_all t =
  let waiters = list_all_waiters t in
  Hashtbl.reset t.sessions;
  waiters

let count_waiters t ~event_name =
  Hashtbl.fold
    (fun _session session_waiters count ->
      count + (find_waiters_for_event session_waiters ~name:event_name |> Waiters_by_order.cardinal))
    t.sessions 0

let count_all_waiters t = list_all_waiters t |> List.length
let count_sessions_with_waiters t = Hashtbl.length t.sessions
