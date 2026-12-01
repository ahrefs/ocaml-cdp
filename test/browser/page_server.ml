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
      (* held until the server stops and cancels it *)
      fst (Lwt.task ())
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
  let serving_clients = ref [] in
  let rec accept_clients () =
    match%lwt Lwt_unix.accept ~cloexec:true socket with
    | exception Unix.Unix_error ((Unix.ECONNABORTED | Unix.EINTR), _, _) -> accept_clients ()
    | client, _address ->
      let serving_client = serve_client ~pages client in
      serving_clients := serving_client :: !serving_clients;
      Lwt.async (fun () -> serving_client);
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
      List.iter Lwt.cancel !serving_clients;
      Lwt_unix.close socket)
