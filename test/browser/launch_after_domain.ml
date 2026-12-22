(* OCaml 5 only: after Domain.spawn, launch and launch_with_port both answer and leave no profile; exits 1 if not *)

let call_timeout = 20.0

type products = {
  pipe_product : string;
  port_product : string;
}

let fail_check message =
  prerr_endline ("launch_after_domain: " ^ message);
  exit 1

(* e.g. "HeadlessChrome/148.0.7778.96" *)
let get_product connection =
  let%lwt version = Cdp_lwt.Connection.call connection ~timeout:call_timeout Cdp.Browser.Get_version.command in
  Lwt.return version.product

let launch_both () =
  let%lwt pipe_product =
    Cdp_lwt.Chrome.with_launch (fun chrome -> Cdp_lwt.Connection.with_connection chrome.transport get_product)
  in
  let%lwt port_product =
    Cdp_lwt.Chrome.with_launch_with_port (fun chrome ->
      let%lwt transport = Cdp_lwt.Curl_transport.connect ~url:chrome.ws_url () in
      Cdp_lwt.Connection.with_connection transport get_product)
  in
  Lwt.return { pipe_product; port_product }

let check_product ~launch_name product =
  match String.length product with
  | 0 -> fail_check (launch_name ^ ": Browser.getVersion gave an empty product")
  | _length -> ()

let count_profile_dirs temp_dir =
  Sys.readdir temp_dir |> Array.to_list |> List.filter (String.starts_with ~prefix:"cdp-chrome-") |> List.length

let () =
  let temp_dir =
    Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "cdp-test-domain-%d" (Unix.getpid ()))
  in
  Unix.mkdir temp_dir 0o700;
  Filename.set_temp_dir_name temp_dir;
  Domain.spawn ignore |> Domain.join;
  match Lwt_main.run (launch_both ()) with
  | exception failure -> fail_check ("a launch failed: " ^ Printexc.to_string failure)
  | { pipe_product; port_product } ->
    check_product ~launch_name:"launch" pipe_product;
    check_product ~launch_name:"launch_with_port" port_product;
    (match count_profile_dirs temp_dir with
    | 0 -> ()
    | profile_dirs_left -> fail_check (Printf.sprintf "%d cdp-chrome-* dirs left in %s" profile_dirs_left temp_dir));
    (match Sys.rmdir temp_dir with
    | () -> ()
    | exception Sys_error _not_empty -> ());
    Printf.printf
      "launch_after_domain: after Domain.spawn, launch (%s) and launch_with_port (%s) answered, and no profile is left\n"
      pipe_product port_product
