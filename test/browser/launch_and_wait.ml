(* a job of its own, like a terminal starts one: launches a Chrome, says "ready" and waits, with no signal handling;
   test_launch signals the whole job, as Ctrl-C does, and checks its Chrome is gone *)

let () =
  let (_session : int) = Unix.setsid () in
  Lwt_main.run
    (let%lwt chrome = Cdp_lwt.Chrome.launch () in
     print_endline "ready";
     let%lwt () = Lwt_unix.sleep 60.0 in
     chrome.kill ())
