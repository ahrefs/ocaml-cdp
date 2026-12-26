(* a job of its own that launches a Chrome, says "ready", then waits for test_launch's signal, or with
   --exit-without-kill returns at once without kill; --port launches with a port, --user-data-dir DIR on DIR *)

type mode = {
  is_port_launch : bool;
  is_exiting_without_kill : bool;
  user_data_dir : string option;
}

let rec read_mode mode arguments =
  match arguments with
  | [] -> mode
  | "--port" :: rest -> read_mode { mode with is_port_launch = true } rest
  | "--exit-without-kill" :: rest -> read_mode { mode with is_exiting_without_kill = true } rest
  | "--user-data-dir" :: folder :: rest -> read_mode { mode with user_data_dir = Some folder } rest
  | unknown :: _rest -> failwith ("launch_and_wait.exe: unknown argument " ^ unknown)

(* returns the kill of the launched Chrome *)
let launch_chrome { is_port_launch; is_exiting_without_kill = _; user_data_dir } =
  match is_port_launch with
  | false ->
    let%lwt chrome = Cdp_lwt.Chrome.launch ?user_data_dir () in
    Lwt.return chrome.kill
  | true ->
    let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ?user_data_dir () in
    Lwt.return chrome.kill

let () =
  let mode =
    Sys.argv
    |> Array.to_list
    |> List.tl
    |> read_mode { is_port_launch = false; is_exiting_without_kill = false; user_data_dir = None }
  in
  let (_session : int) = Unix.setsid () in
  Lwt_main.run
    (let%lwt kill = launch_chrome mode in
     print_endline "ready";
     match mode.is_exiting_without_kill with
     | true -> Lwt.return_unit
     | false ->
       let%lwt () = Lwt_unix.sleep 60.0 in
       kill ())
