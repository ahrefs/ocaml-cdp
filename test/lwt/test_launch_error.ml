(* The printed text of a launch error, with no Chrome started. *)

let describe_exited_early ~exit_status =
  Cdp_lwt.Chrome.Launch_failed (Cdp_lwt.Chrome.Exited_early { stderr = [ "boom" ]; exit_status }) |> Printexc.to_string

let test_exit_code_printed () =
  Alcotest.(check string)
    "WEXITED 1" "Cdp_lwt.Chrome.Launch_failed: Chrome exited with code 1 before it was ready; stderr: boom"
    (describe_exited_early ~exit_status:(Some (Unix.WEXITED 1)));
  Alcotest.(check string)
    "WSIGNALED sigkill" "Cdp_lwt.Chrome.Launch_failed: Chrome exited before it was ready; stderr: boom"
    (describe_exited_early ~exit_status:(Some (Unix.WSIGNALED Sys.sigkill)));
  Alcotest.(check string)
    "None" "Cdp_lwt.Chrome.Launch_failed: Chrome exited before it was ready; stderr: boom"
    (describe_exited_early ~exit_status:None)

let () =
  Alcotest.run "cdp-lwt launch error"
    [
      ( "launch error",
        [
          Alcotest.test_case "Exited_early prints its exit code when Chrome exited with one" `Quick
            test_exit_code_printed;
        ] );
    ]
