(* an Alcotest case that fails instead of hanging when the scenario runs past test_time_limit *)

let test_time_limit = 10.0

let define_test name scenario =
  Alcotest_lwt.test_case name `Quick (fun _switch () ->
    Lwt.pick
      [
        scenario ();
        (let%lwt () = Lwt_unix.sleep test_time_limit in
         Lwt.fail (Failure (Printf.sprintf "still running after %.0fs" test_time_limit)));
      ])
