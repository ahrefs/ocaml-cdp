(** A local HTTP server for pages that navigate themselves, which a [data:] page can't. *)

(** One page the server answers, e.g. [{ path = "/first"; html = "<title>first</title>" }]. *)
type page = {
  path : string;
  html : string;
}

(** [with_server ~pages scenario] serves [pages] on a free local port, runs [scenario] with the base URL
    (["http://127.0.0.1:<port>"]), and always stops the server. Any other path gets a 404. *)
val with_server : pages:page list -> (string -> 'result Lwt.t) -> 'result Lwt.t
