(** Launching a local Chrome and finding its DevTools WebSocket address. *)

(** A launched Chrome: [ws_url] is the DevTools WebSocket address to connect a transport to; [kill] stops Chrome (SIGTERM,
    SIGKILL after 2s), then kills any helper process still using its profile, then removes the temporary profile
    directory, retried briefly. Calling [kill] again waits for the first call instead of stopping twice, and a child
    the program forks never stops its parent's Chrome. Chrome stays in the program's process group, so Ctrl-C reaches
    it as usual; a Chrome still running when the program exits normally is killed then. Crash dumps go into the
    profile, unless the program set [BREAKPAD_DUMP_LOCATION]. Only {!launch} and {!with_launch} make one. *)
type t = private {
  ws_url : string;
  kill : unit -> unit Lwt.t;
}

(** Why {!launch} failed. [stderr] is the tail of what Chrome wrote before dying *)
type launch_error =
  | Executable_not_found of string
  | Announce_timeout of {
      timeout : float;
      stderr : string list;
    }
  | Exited_early of { stderr : string list }

exception Launch_failed of launch_error

(** The binary {!launch} runs by default: [$CDP_CHROME], or ["google-chrome"]. *)
val default_executable : string

(** [launch ()] starts a Chrome (headless unless [~headless:false]) with a fresh private profile and returns its DevTools WebSocket address.

    - [executable]: the Chrome binary; defaults to [$CDP_CHROME] or ["google-chrome"].
    - [timeout]: seconds to wait for the DevTools address.
    - [no_sandbox]: turn off Chrome's sandbox.
    - [headless]: [true] (the default) runs without a window; [false] opens a visible browser.
    - [port]: DevTools port; [0] (the default) picks any free port.
    - [extra_args]: appended to the Chrome command line.

    Fails with {!Launch_failed}, whose {!launch_error} says why: the executable is missing, the announcement timed out,
    or Chrome exited early *)
val launch :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?port:int ->
  ?extra_args:string list ->
  unit ->
  t Lwt.t

(** [with_launch f] launches like {!launch}, runs [f], and always kills the Chrome — the process is reaped and its
    profile removed also when [f] raises. *)
val with_launch :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?port:int ->
  ?extra_args:string list ->
  (t -> 'result Lwt.t) ->
  'result Lwt.t
