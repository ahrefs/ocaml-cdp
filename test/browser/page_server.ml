(* A local HTTP server for the browser tests: it answers a fixed list of paths with HTML and 404 for anything else. *)

type response =
  | Html of string
  | Never_answer of { on_request : unit -> unit }

type page = {
  path : string;
  response : response;
}

let respond output ~status ~body =
  let%lwt () =
    Lwt_io.write output
      (Printf.sprintf "HTTP/1.1 %s\r\nContent-Type: text/html\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
         status (String.length body) body)
  in
  Lwt_io.flush output

let rec skip_request_headers input =
  match%lwt Lwt_io.read_line input with
  | "" | "\r" -> Lwt.return_unit
  | _header -> skip_request_headers input

(* reads until the client hangs up, e.g. Chrome closing the tab of a request that never got its answer *)
let rec wait_for_hang_up input =
  match%lwt Lwt_io.read ~count:4096 input with
  | "" -> Lwt.return_unit
  | _more_bytes -> wait_for_hang_up input

let serve_client ~pages client =
  let input = Lwt_io.of_fd ~mode:Lwt_io.input client in
  let output = Lwt_io.of_fd ~mode:Lwt_io.output client in
  let answer () =
    let%lwt request_line = Lwt_io.read_line input in
    let%lwt () = skip_request_headers input in
    let requested_path =
      match String.split_on_char ' ' request_line with
      | _method :: path :: _version -> path
      | _malformed -> ""
    in
    match List.find_opt (fun { path; response = _ } -> String.equal path requested_path) pages with
    | None -> respond output ~status:"404 Not Found" ~body:"not found"
    | Some { path = _; response = Html html } -> respond output ~status:"200 OK" ~body:html
    | Some { path = _; response = Never_answer { on_request } } ->
      on_request ();
      wait_for_hang_up input
  in
  Lwt.finalize
    (fun () ->
      try%lwt answer ()
      with End_of_file | Unix.Unix_error ((Unix.ECONNRESET | Unix.EPIPE), _, _) | Lwt.Canceled -> Lwt.return_unit)
    (fun () -> Lwt_unix.close client)

let with_server ~pages scenario =
  (* a write to a socket Chrome already reset fails with EPIPE instead of killing the test *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let socket = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  let accepting = ref Lwt.return_unit in
  (* client id -> its handler, while it runs *)
  let serving_clients = Hashtbl.create 16 in
  let next_client_id = ref 0 in
  let rec accept_clients () =
    match%lwt Lwt_unix.accept ~cloexec:true socket with
    | exception Unix.Unix_error ((Unix.ECONNABORTED | Unix.EINTR), _, _) -> accept_clients ()
    | client, _address ->
      incr next_client_id;
      let client_id = !next_client_id in
      let serving_client = serve_client ~pages client in
      Hashtbl.replace serving_clients client_id serving_client;
      Lwt.async (fun () ->
        Lwt.finalize
          (fun () -> serving_client)
          (fun () ->
            Hashtbl.remove serving_clients client_id;
            Lwt.return_unit));
      accept_clients ()
  in
  Lwt.finalize
    (fun () ->
      let%lwt () = Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
      Lwt_unix.listen socket 16;
      let port =
        match Lwt_unix.getsockname socket with
        | Unix.ADDR_INET (_loopback, port) -> port
        | Unix.ADDR_UNIX _impossible -> assert false
      in
      accepting := accept_clients ();
      scenario (Printf.sprintf "http://127.0.0.1:%d" port))
    (fun () ->
      Lwt.cancel !accepting;
      Hashtbl.fold (fun _client_id serving_client running -> serving_client :: running) serving_clients []
      |> List.iter Lwt.cancel;
      Lwt_unix.close socket)
