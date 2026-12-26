(** Launching a local Chrome: {!launch} talks to it over a pipe, {!launch_with_port} opens a DevTools port. *)

module Port_launch : sig
  (** A Chrome that {!launch_with_port} started, with a DevTools port. [ws_url] is the DevTools WebSocket address to
      connect a transport to; [kill] stops Chrome (SIGTERM, SIGKILL after 2s), then kills any helper process still
      using a temporary profile, then waits up to 1 s for the end of Chrome's stderr after Chrome exited, then removes
      the profile directory, retried briefly, only when the launch made it as a temporary profile, without
      [user_data_dir]. [kill] never removes a given [user_data_dir], also not one the launch made. Calling [kill] again
      waits for the first call instead of stopping twice, and a child the program forks never stops its parent's
      Chrome. Chrome stays in the program's process group, so Ctrl-C reaches it as usual; a Chrome still running when
      the program exits normally is killed then. Crash dumps go into the profile, unless the program set its own
      location, with [BREAKPAD_DUMP_LOCATION] in its environment or an [extra_args] entry that starts with
      [--breakpad-dump-location]. *)
  type t = private {
    ws_url : string;
    kill : unit -> unit Lwt.t;
  }
end

(** A Chrome that {!launch} started, talking over a pipe. [transport] carries one connection: pass it to
    [Connection.create] or [Connection.with_connection] once. Closing that connection ends Chrome, unless a child that
    the program forked after the launch still holds the pipe; [kill] still removes a temporary profile. [kill] closes
    the pipe, then stops Chrome as {!Port_launch.t}'s [kill] does: it waits up to 1 s for the end of Chrome's stderr
    after Chrome exited, and removes the profile only when the launch made it as a temporary profile, without
    [user_data_dir]; it never removes a given [user_data_dir], also not one the launch made. After the connection ends,
    for example when Chrome exited and [Connection.closed] resolved, still call [kill], which closes the pipe's fds and
    removes a temporary profile; [Connection.close] closes the fds only.

    Chrome also ends when the program dies, even from [kill -9], because the pipe closes, but its profile folder can
    stay. A child that the program forked after the launch holds the pipe too, so Chrome then lives until that child
    exits. A write to Chrome runs with SIGPIPE blocked on the calling thread, so a write after Chrome died fails the
    call with [Connection.Connection_closed] and never kills the program. On macOS that SIGPIPE goes to the whole
    process, where any thread that does not block it can take it. Lwt_unix's worker threads block every signal, so a
    plain Lwt program is fine on macOS; a program that starts its own threads or domains, or uses Lwt_preemptive,
    should ignore SIGPIPE. The program's SIGPIPE setting is never changed. When the program blocks SIGPIPE itself and
    already has one pending, that one stays pending. With the [google-chrome] wrapper script, the end of the stream
    comes only once every Chrome helper is gone, and a write right after Chrome died is lost instead of failing. *)
type t = private {
  transport : Transport.t;
  kill : unit -> unit Lwt.t;
}

(** Why {!launch} or {!launch_with_port} failed. [stderr] is the tail of what Chrome wrote before dying. After the
    launch stopped Chrome, it waits up to 1 s more for the end of Chrome's stderr before it takes the tail, so a slow
    [on_stderr_line] does not cut it short. [exit_status] is how Chrome ended, when it exited by itself within 1 s of
    the end of its pipe or its stderr; [None] when it was still running then, so the launch stopped it, or when the
    program reaped it itself. *)
type launch_error =
  | Executable_not_found of string
  | Start_timeout of {
      timeout : float;
      stderr : string list;
    }
  | Exited_early of {
      stderr : string list;
      exit_status : Unix.process_status option;
    }

exception Launch_failed of launch_error

(** The binary {!launch} and {!launch_with_port} run by default: [$CDP_CHROME], or ["google-chrome"]. *)
val default_executable : string

(** [launch ()] starts a Chrome (headless unless [~headless:false]) with a fresh private profile, talking over a pipe.
    It returns once Chrome answered one [Browser.getVersion] that [launch] sent itself; that answer never reaches the
    program.

    - [timeout]: seconds for the start and that answer, 15 by default.
    - [max_message_size]: the cap on one message from Chrome, in bytes, 256 MiB by default. A message over it fails the
      waiting calls with [Transport.Message_too_large], and the connection ends. Chrome runs on until [kill] or
      [Connection.close]. A cap below Chrome's first answer fails [launch] with it, after Chrome stopped and a temporary
      profile is removed.
    - [executable], [no_sandbox], [headless], [user_data_dir], [on_stderr_line], [extra_args]: as in
      {!launch_with_port}. An [extra_args] argument that starts with [--remote-debugging-] or [-remote-debugging-],
      also after whitespace, which Chrome drops, fails with [Invalid_argument] before anything starts.

    Fails with {!Launch_failed}, or with the [Unix.Unix_error] of a spawn that failed or of making or checking the
    [user_data_dir]. A temporary profile is removed first; a given folder stays. *)
val launch :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?max_message_size:int ->
  ?user_data_dir:string ->
  ?on_stderr_line:(string -> unit) ->
  ?extra_args:string list ->
  unit ->
  t Lwt.t

(** [with_launch f] launches like {!launch}, runs [f], and always kills the Chrome, also when [f] raises. *)
val with_launch :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?max_message_size:int ->
  ?user_data_dir:string ->
  ?on_stderr_line:(string -> unit) ->
  ?extra_args:string list ->
  (t -> 'result Lwt.t) ->
  'result Lwt.t

(** [launch_with_port ()] starts a Chrome (headless unless [~headless:false]) with a fresh private profile and returns
    its DevTools WebSocket address.

    - [executable]: the Chrome binary; defaults to [$CDP_CHROME] or ["google-chrome"]. It must be Chrome or a wrapper
      that [exec]s it, as [google-chrome] does, since a wrapper that exits early is taken for a dead Chrome.
    - [timeout]: seconds to wait for the DevTools address.
    - [no_sandbox]: turn off Chrome's sandbox.
    - [headless]: [true] (the default) runs without a window; [false] opens a visible browser.
    - [port]: DevTools port; [0] (the default) picks any free port.
    - [user_data_dir]: the profile folder, instead of a fresh private one. A relative path is taken from the program's
      working folder at launch. An empty string fails with [Invalid_argument] before anything starts, and so does a
      folder whose absolute, normalized path ends in a space, tab, line feed, vertical tab, form feed or carriage
      return, which Chrome drops. After its other checks and before Chrome starts, the launch makes the folder when it
      is missing, with each missing parent, all with mode 0o700. A path that is there and is not a folder, such as a
      file or a link that does not lead to a folder, fails with [Invalid_argument]. Any other failure to make the folder
      or to check what is there fails with that [Unix.Unix_error], such as a parent that is a file, or a link into a
      folder the program may not enter. The launch never removes the folder, not even one it made, also not when its
      spawn fails. [kill] and the exit hook stop Chrome and leave the folder, and they stop only the launched Chrome,
      never another process that uses the folder. Crash dumps go into its [Crash Reports], unless the program set its
      own location, with [BREAKPAD_DUMP_LOCATION] in its environment or an [extra_args] entry that starts with
      [--breakpad-dump-location]. A launch fails with [Invalid_argument] when its folder is, or is inside, the
      [user_data_dir] of a Chrome this program launched that still runs, or the temporary profile of a launch whose
      [kill] has not returned, since [kill] removes that profile with what is in it; folders compare as absolute,
      normalized paths. Use one folder per running Chrome: the launch cannot see other programs, the chrome binary exits
      when another Chrome uses the folder, so the launch fails with [Exited_early], and chrome-headless-shell has no
      such lock and starts.
    - [on_stderr_line]: called with each line Chrome writes to stderr, empty ones too, from the first, until its stderr
      ends, without the line end and cut at 4,096 bytes. [kill] waits up to 1 s for the end of Chrome's stderr, and
      once [kill] returned or a call of it was cancelled, the callback is not called again and is let go; later lines
      are read and dropped. A slow callback slows the reading. The reader lets other Lwt work run once per read of up
      to 4,096 bytes, so that work can wait for the calls of the callback on the lines of two reads, up to 8,192 bytes.
      It runs inside the reader of Chrome's stderr, so a callback that blocks stops the reading, and a Chrome whose
      stderr pipe is full then waits. An exception from it goes to [Lwt.async_exception_hook]: Lwt's default hook prints
      it and exits the program, so the reading goes on only when the program set its own hook. An exception from the
      program's hook is dropped, and the reading goes on.
    - [extra_args]: appended to the Chrome command line. An argument whose switch is [user-data-dir], with two dashes
      or one, also with whitespace before or after it, fails with [Invalid_argument] before anything starts; pass the
      folder as [user_data_dir].

    Fails with {!Launch_failed}, whose {!launch_error} says why: the executable is missing, the announcement timed out,
    or Chrome exited early. Fails with the [Unix.Unix_error] of a spawn that failed or of making or checking the
    [user_data_dir]. A temporary profile is removed first; a given folder stays. *)
val launch_with_port :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?port:int ->
  ?user_data_dir:string ->
  ?on_stderr_line:(string -> unit) ->
  ?extra_args:string list ->
  unit ->
  Port_launch.t Lwt.t

(** [with_launch_with_port f] launches like {!launch_with_port}, runs [f], and always kills the Chrome, also when [f]
    raises. *)
val with_launch_with_port :
  ?executable:string ->
  ?no_sandbox:bool ->
  ?headless:bool ->
  ?timeout:float ->
  ?port:int ->
  ?user_data_dir:string ->
  ?on_stderr_line:(string -> unit) ->
  ?extra_args:string list ->
  (Port_launch.t -> 'result Lwt.t) ->
  'result Lwt.t

(**/**)

(** The pipe transport over two fds, for this library's own tests; not part of the stable API. *)
module For_testing : sig
  val create_pipe_transport :
    max_message_size:int -> read_from:Unix.file_descr -> write_to:Unix.file_descr -> Transport.t
end
