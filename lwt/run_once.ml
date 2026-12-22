let make action =
  let first_run = ref None in
  fun () ->
    match !first_run with
    | Some running -> Lwt.protected running
    | None ->
      let running, resolve_running = Lwt.wait () in
      first_run := Some running;
      Lwt.on_any (Lwt.apply action ()) (Lwt.wakeup resolve_running) (Lwt.wakeup_exn resolve_running);
      Lwt.protected running
