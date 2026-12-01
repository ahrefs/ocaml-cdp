(* Downloads the current stable chrome-headless-shell from Chrome for Testing, once per version, and prints the binary's
   absolute path for CDP_CHROME. Usage: fetch_headless_shell.exe [directory], default _build/headless-shell *)

let versions_url = "https://googlechromelabs.github.io/chrome-for-testing/last-known-good-versions-with-downloads.json"

(* the command's own output goes to stderr: stdout carries only the final path *)
let run_command command =
  match command ^ " >&2" |> Sys.command with
  | 0 -> ()
  | exit_code -> Printf.sprintf "fetch_headless_shell: exit %d: %s" exit_code command |> failwith

(* curl without the self-built libcurl CI puts on LD_LIBRARY_PATH, which breaks /usr/bin/curl *)
let download_file ~url ~destination =
  Printf.sprintf
    "env -u LD_LIBRARY_PATH curl -fsSL --retry 3 --retry-all-errors --connect-timeout 15 --max-time 600 %s -o %s"
    (Filename.quote url) (Filename.quote destination)
  |> run_command

let read_command_output command =
  let output = Unix.open_process_in command in
  let first_line =
    match input_line output with
    | line -> Some (String.trim line)
    | exception End_of_file -> None
  in
  let fail_without_output () = "fetch_headless_shell: no output from " ^ command |> failwith in
  match Unix.close_process_in output with
  | Unix.WEXITED 0 ->
    (match first_line with
    | None -> fail_without_output ()
    | Some line -> line)
  | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> fail_without_output ()

(* Chrome for Testing's platform name, e.g. "linux64" *)
let detect_platform () =
  match read_command_output "uname -s" ^ "-" ^ read_command_output "uname -m" with
  | "Linux-x86_64" -> "linux64"
  | "Linux-aarch64" -> "linux-arm64"
  | "Darwin-arm64" -> "mac-arm64"
  | "Darwin-x86_64" -> "mac-x64"
  | unsupported -> "fetch_headless_shell: no chrome-headless-shell build for " ^ unsupported |> failwith

type stable_download = {
  version : string;
  url : string;
}

let find_stable_download ~platform versions =
  Yojson.Safe.Util.(
    let stable = versions |> member "channels" |> member "Stable" in
    let version = stable |> member "version" |> to_string in
    stable
    |> member "downloads"
    |> member "chrome-headless-shell"
    |> to_list
    |> List.find_map (fun download ->
      match download |> member "platform" |> to_string |> String.equal platform with
      | false -> None
      | true -> Some { version; url = download |> member "url" |> to_string }))

(* unpacks into a temporary folder first, so an interrupted run never leaves a half-unpacked browser in place *)
let install ~url ~version_directory ~unpacked_name =
  let unpacking = Printf.sprintf "%s.unpacking-%d" version_directory (Unix.getpid ()) in
  let archive = unpacking ^ ".zip" in
  let remove_temporaries () =
    Printf.sprintf "rm -rf %s %s" (Filename.quote unpacking) (Filename.quote archive) |> Sys.command |> ignore
  in
  Fun.protect ~finally:remove_temporaries (fun () ->
    Printf.sprintf "rm -rf %s && mkdir -p %s" (Filename.quote unpacking) (Filename.quote unpacking) |> run_command;
    download_file ~url ~destination:archive;
    Printf.sprintf "unzip -q -o %s -d %s" (Filename.quote archive) (Filename.quote unpacking) |> run_command;
    Printf.sprintf "mkdir -p %s" (Filename.quote version_directory) |> run_command;
    Sys.rename (Filename.concat unpacking unpacked_name) (Filename.concat version_directory unpacked_name))

let () =
  let requested_directory =
    match Sys.argv with
    | [| _program |] -> "_build/headless-shell"
    | [| _program; directory |] -> directory
    | _extra_arguments -> failwith "usage: fetch_headless_shell.exe [directory]"
  in
  let directory =
    match Filename.is_relative requested_directory with
    | false -> requested_directory
    | true -> Filename.concat (Sys.getcwd ()) requested_directory
  in
  let platform = detect_platform () in
  Printf.sprintf "mkdir -p %s" (Filename.quote directory) |> run_command;
  let versions_file = Filename.temp_file "chrome-for-testing-versions" ".json" in
  let versions =
    Fun.protect
      ~finally:(fun () -> Sys.remove versions_file)
      (fun () ->
        download_file ~url:versions_url ~destination:versions_file;
        Yojson.Safe.from_file versions_file)
  in
  match find_stable_download ~platform versions with
  | None -> "fetch_headless_shell: no stable chrome-headless-shell listed for " ^ platform |> failwith
  | Some { version; url } ->
    let version_directory = Filename.concat directory version in
    let unpacked_name = "chrome-headless-shell-" ^ platform in
    let binary = Filename.concat (Filename.concat version_directory unpacked_name) "chrome-headless-shell" in
    (match Sys.file_exists binary with
    | true -> ()
    | false -> install ~url ~version_directory ~unpacked_name);
    print_endline binary
