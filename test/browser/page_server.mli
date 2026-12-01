(** A local HTTP server for pages that navigate themselves, which a [data:] page can't. *)

(** What the server does for a path: answer with HTML, or accept the request, call [on_request], and never answer,
    like a host that stalls. *)
type response =
  | Html of string
  | Never_answer of { on_request : unit -> unit }

(** One page the server answers, e.g. [{ path = "/first"; response = Html "<title>first</title>" }]. *)
type page = {
  path : string;
  response : response;
}

(** [with_server ~pages scenario] serves [pages] on a free local port, runs [scenario] with the base URL
    (["http://127.0.0.1:<port>"]), then stops the server and closes every client connection. Any other path gets a 404.
    *)
val with_server : pages:page list -> (string -> 'result Lwt.t) -> 'result Lwt.t
