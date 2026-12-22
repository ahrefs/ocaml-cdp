(* a job of its own that launches a Chrome over the pipe, says "ready" and waits for test_launch's signal *)

let () =
  let (_session : int) = Unix.setsid () in
  Lwt_main.run
    (let%lwt chrome = Cdp_lwt.Chrome.launch () in
     print_endline "ready";
     let%lwt () = Lwt_unix.sleep 60.0 in
     chrome.kill ())
