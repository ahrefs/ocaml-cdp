(* a job of its own that launches a Chrome, says "ready", then waits for test_launch's signal, or with
   --exit-without-kill returns at once without kill; --port launches with a port, --user-data-dir DIR on DIR *)

module Mode = struct
  type launch =
    | Pipe
    | Port

  type ending =
    | Wait_for_signal
    | Exit_without_kill

  type t = {
    launch : launch;
    ending : ending;
    user_data_dir : string option;
  }

  let rec read mode arguments =
    match arguments with
    | [] -> mode
    | "--port" :: rest -> read { mode with launch = Port } rest
    | "--exit-without-kill" :: rest -> read { mode with ending = Exit_without_kill } rest
    | "--user-data-dir" :: folder :: rest -> read { mode with user_data_dir = Some folder } rest
    | unknown :: _rest -> failwith ("launch_and_wait.exe: unknown argument " ^ unknown)
end

(* returns the kill of the launched Chrome *)
let launch_chrome { Mode.launch; ending = _; user_data_dir } =
  match launch with
  | Mode.Pipe ->
    let%lwt chrome = Cdp_lwt.Chrome.launch ?user_data_dir () in
    Lwt.return chrome.kill
  | Mode.Port ->
    let%lwt chrome = Cdp_lwt.Chrome.launch_with_port ?user_data_dir () in
    Lwt.return chrome.kill

let () =
  let mode =
    Sys.argv
    |> Array.to_list
    |> List.tl
    |> Mode.read { Mode.launch = Mode.Pipe; ending = Mode.Wait_for_signal; user_data_dir = None }
  in
  let (_session : int) = Unix.setsid () in
  Lwt_main.run
    (let%lwt kill = launch_chrome mode in
     print_endline "ready";
     match mode.Mode.ending with
     | Mode.Exit_without_kill -> Lwt.return_unit
     | Mode.Wait_for_signal ->
       let%lwt () = Lwt_unix.sleep 60.0 in
       kill ())
