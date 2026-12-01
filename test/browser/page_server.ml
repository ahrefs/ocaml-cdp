(* A local HTTP server for the browser tests: it answers a fixed list of paths with HTML and 404 for anything else. *)

type response =
  | Html of string
  | Never_answer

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

let serve_client ~pages ~stopped client =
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
    | Some { path = _; response = Never_answer } -> stopped
    | Some { path = _; response = Html html } -> respond output ~status:"200 OK" ~body:html
  in
  Lwt.finalize
    (fun () -> try%lwt answer () with _client_gone -> Lwt.return_unit)
    (fun () -> try%lwt Lwt_unix.close client with _already_closed -> Lwt.return_unit)

let with_server ~pages scenario =
  (* a Never_answer request waits for this, so the server's end releases it *)
  let stopped, stop = Lwt.wait () in
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let%lwt () = Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen socket 16;
  let port =
    match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_loopback, port) -> port
    | Unix.ADDR_UNIX _impossible -> assert false
  in
  let rec accept_clients () =
    let%lwt client, _address = Lwt_unix.accept socket in
    Lwt.async (fun () -> serve_client ~pages ~stopped client);
    accept_clients ()
  in
  let accepting = accept_clients () in
  Lwt.finalize
    (fun () -> scenario (Printf.sprintf "http://127.0.0.1:%d" port))
    (fun () ->
      Lwt.wakeup_later stop ();
      Lwt.cancel accepting;
      Lwt_unix.close socket)
