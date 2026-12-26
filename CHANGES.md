# Unreleased

## Breaking

- `cdp-lwt`: `Connection.t` is abstract. Its fields (the pending calls, the
  event waiters) used to be readable and writable from outside, so
  `Hashtbl.reset connection.pending` compiled and silently broke every waiting
  call. Make one with `Connection.create` or `with_connection`, as before.
- `cdp-lwt`: `Chrome.launch` and `with_launch` talk to Chrome over a pipe, so
  Chrome opens no debugging port. `Chrome.t` is private and is now
  `{ transport; kill }`: `ws_url` is gone, and only `launch` and
  `with_launch` make one. Make the connection on `chrome.transport`, with no
  `Curl_transport.connect`:
  `let%lwt transport = Curl_transport.connect ~url:chrome.ws_url () in Connection.create transport`
  becomes `Connection.create chrome.transport`. `?port` is gone from `launch`
  and `with_launch`. A program that needs a port, for a second client or a
  DevTools frontend, uses `launch_with_port` (see Added). The README and the
  examples show the new form.
- `cdp-lwt`: `chrome.transport` carries one connection: pass it to
  `Connection.create` or `with_connection` once. Closing that connection,
  with `Connection.close` or at the end of `with_connection`, ends Chrome;
  `kill` still removes the temporary profile folder. For more than one
  connection to one Chrome, use `launch_with_port`. Two connections on one
  `chrome.transport` never share Chrome's messages: the transport's `receive`
  fails with `Invalid_argument` while another one runs, and the connection
  whose `receive` failed is closed at once. A write to a Chrome that already
  died never ends the program with SIGPIPE, and the program's SIGPIPE setting
  is left as it is. On macOS that SIGPIPE goes to the whole process.
  Lwt_unix's worker threads block every signal, so a plain Lwt program is
  fine on macOS; a program that starts its own threads or domains, or uses
  Lwt_preemptive, should ignore SIGPIPE.
- `cdp-lwt`: `Chrome.Announce_timeout` is now `Start_timeout`, with the same
  fields, for both kinds of launch. `launch` returns once Chrome answered one
  `Browser.getVersion` that `launch` sent itself. Its `timeout` (15 seconds
  by default) covers the start and that answer, and the answer never reaches
  the program. The printed texts changed for both kinds of launch:
  `Cdp_lwt.Chrome.Launch_failed: no DevTools announcement within 15s` is now
  `Cdp_lwt.Chrome.Launch_failed: Chrome was not ready within 15s`, and
  `Cdp_lwt.Chrome.Launch_failed: chrome exited before announcing a DevTools address`
  is now `Cdp_lwt.Chrome.Launch_failed: Chrome exited before it was ready`.
  Each still ends with `; stderr: ` and Chrome's last lines when it wrote
  any. A `~max_message_size` (see Added) below the size of Chrome's answer, a
  few hundred bytes, fails `launch` with `Transport.Message_too_large`, after
  it stopped Chrome and removed the temporary profile folder.
- `cdp-lwt`: `Curl_transport.Message_too_large` is now
  `Transport.Message_too_large`, which both transports raise.
  `Curl_transport.Message_too_large` is the same exception, so a match on
  either name catches it. It now prints as
  `Cdp_lwt.Transport.Message_too_large: cap 64 bytes`, where it printed
  `Cdp_lwt.Curl_transport.Message_too_large: cap 64 bytes`.
- `cdp-lwt`: `launch` and `with_launch` fail with `Invalid_argument` when an
  `extra_args` argument starts with `--remote-debugging-` or
  `-remote-debugging-`, which Chrome takes too, also after whitespace,
  which Chrome drops, before they start anything.
  For example, `~extra_args:[ "--remote-debugging-port=9222" ]`
  fails with
  `Cdp_lwt.Chrome.launch: extra_args has --remote-debugging-port=9222, but launch talks to Chrome over a pipe and opens no debugging port; use Chrome.launch_with_port for a port`.
  `launch_with_port` passes such flags on, as `launch` did before.
- `cdp-lwt`: `Curl_transport.send_all`, `send_whole_frame` and the
  `accumulation` type were public only for tests and moved to
  `Curl_transport.For_testing`. `Curl_transport.accumulate` is gone.
- `cdp-lwt`: `Connection`, `Chrome` and `Curl_transport` now have `.mli`
  files, so their internal helpers (for example `Connection.read_loop`,
  `Chrome.remove_tree`, `Curl_transport.configure`,
  `Curl_transport.default_stall_budget`) are no longer exported.
- `cdp-lwt`: `on_event` handlers of one event run in the order they
  subscribed, oldest first, with or without `~session`. Before, the newest
  ran first. Code that relied on that order must subscribe in the order it
  wants the handlers to run. A `next_event` wait that the event reaches is
  resolved before any handler runs, so a handler can no longer cancel it
  during that delivery. (#41)
- `cdp-lwt`: a call that Chrome refuses fails with `Protocol_error`, which now
  carries the command name and the session the call was sent on, next to
  Chrome's error. The session is `None` for a call without `~session`. A match
  on `Protocol_error { code; message; data }` becomes
  `Protocol_error { command_name; session; error = { code; message; data } }`.
  The printed text names the command and the session too. For example, a
  refused `Page.navigate` on session `8E2C5D1A` used to print
  `Cdp_lwt.Connection.Protocol_error: -32000 Not attached to an active page`
  and now prints
  `Cdp_lwt.Connection.Protocol_error: Page.navigate on session 8E2C5D1A: -32000 Not attached to an active page`.
  A call without a session has no "on session" part. When Chrome sends
  `data`, the text ends with it as JSON, for example
  `; data: "Failed to deserialize params.url"`. (#43)
- `cdp-lwt`: `Connection.create` and `with_connection` take a new optional
  `?on_dropped` (see Added). Calls compile as before. A module that re-exports
  either one with the old type, e.g. `let create = Connection.create` against
  `val create : Transport.t -> t`, no longer compiles; write
  `let create transport = Connection.create transport` instead. (#42)
- `cdp-lwt`: `Curl_transport.connect` fails with the new
  `Curl_transport.Unsupported_libcurl` (see Added) when the libcurl the
  program loaded is older than 8.13.0 or has no WebSockets. It fails at once,
  before it opens anything. A program that ran with libcurl 8.10 to 8.12 now
  stops there.
- `cdp-lwt`: `Curl_transport.connect` no longer takes `?max_retained_buffer`,
  and `Curl_transport.default_max_retained_buffer` is gone, because the
  transport keeps no buffer between two messages (see Changed). A call that
  passes `~max_retained_buffer` no longer compiles; drop the argument.
- `cdp`: `Cdp_json.pre_parse_scan`'s `Fits` has a new field,
  `longest_string`, the length in bytes of the message's longest string,
  before escapes are decoded. `pre_parse_scan` is not meant for users, but
  code can reach it, since the library is unwrapped. A pattern that names
  only `has_lone_surrogate` now gets warning 9; add `longest_string = _`.
- `cdp-lwt`: a call on a session that detached or was forgotten fails at once
  with `Session_detached` and sends nothing. Before, Chrome answered and the
  call failed with `Protocol_error` -32001 "Session with given id not found".
  For example, once the program closed a tab with `Target.closeTarget` and
  Chrome reported its session detached, a `Runtime.evaluate` on that session
  fails this way. After a crashed tab detaches, its calls fail this way too,
  with `Session_detached`, not `Target_crashed`. The connection remembers the
  last 4,096 sessions that detached or were forgotten. Code that matched
  -32001 still gets it for an older session. (#55)
- `cdp-lwt`: `Chrome.Exited_early` has a new field, `exit_status`, how Chrome
  ended (see Added). A pattern that lists the fields of `Exited_early`, such
  as `Exited_early { stderr }`, now gets warning 9; add `exit_status = _`.
  `Exited_early _` and `Exited_early { stderr; _ }` need no change. Code that
  builds an `Exited_early` must give `exit_status` too.
- `cdp-lwt`: `launch`, `with_launch`, `launch_with_port` and
  `with_launch_with_port` fail with `Invalid_argument` before they start
  anything when an `extra_args` argument's switch is `user-data-dir`, with two
  dashes or one, also with whitespace before or after it. Before, Chrome got
  it next to the launch's own `--user-data-dir` for the temporary profile.
  Pass the folder as `~user_data_dir` instead (see Added). For example,
  `~extra_args:[ "--user-data-dir=/tmp/p" ]` fails with
  `Cdp_lwt.Chrome.launch: extra_args has --user-data-dir=/tmp/p; pass the profile folder as ~user_data_dir`.
  An argument such as `--user-data-directory=x` passes as before.
- `cdp-lwt`: an early exit with an exit code prints that code. The text is
  `Cdp_lwt.Chrome.Launch_failed: Chrome exited with code N before it was ready`
  when Chrome exited with code N. An exit by a signal, or an `Exited_early`
  with `exit_status = None`, keeps
  `Cdp_lwt.Chrome.Launch_failed: Chrome exited before it was ready` (see
  above). Each still ends with `; stderr: ` and Chrome's last lines when it
  wrote any.

## Fixed

- `cdp-lwt`: `Chrome.kill` sometimes left the temporary profile folder behind:
  Chrome's helper processes outlived the browser for a moment and wrote their
  cache after the folder was removed. Like chromedp, `kill` now stops Chrome,
  then kills every process still using its profile (found through `/proc` on
  Linux, so no `ps` is needed), then removes the folder. Chromes still running
  at a normal program exit are cleaned up too, and a child the program forks
  never touches its parent's Chrome.
- `cdp-lwt`: every renderer crash wrote a crash dump under the user's own
  Chrome folder (`~/.config/google-chrome/Crash Reports`), outside the
  temporary profile, so dumps piled up. `launch` now points
  `BREAKPAD_DUMP_LOCATION` into the profile, unless the program set it, and
  passes `--disable-breakpad` and `--disable-crash-reporter` like Puppeteer.
- `cdp-lwt`: calling `Chrome.kill` a second time, e.g. by `with_launch` after
  the callback already killed Chrome, waits for the first call. Before, it
  tried to remove the already deleted profile 20 times and took 2 seconds.
- `cdp-lwt`: a tab crash no longer leaves calls on that tab waiting until
  their timeout (180 seconds by default, forever with `Float.infinity`).
  Chrome sends `Inspector.targetCrashed` and never answers them. Now the
  calls and `next_event` waits in flight on that tab fail at once with the
  new `Connection.Target_crashed`, and so does every later call on it, like
  Playwright. Close the tab and open a new one.
- `cdp-lwt`: an event, and a session's detach, no longer cost more as the
  connection gains sessions with `on_event` handlers and `next_event` waits.
  Each event used to check every `on_event` handler and `next_event` wait for
  that event, on every session. Each detach checked every handler and wait of
  the connection. With 1,000 sessions each listening for
  `Page.loadEventFired`, one such event took about 65 times as long as with
  one; now it takes about as long. An event now checks only its own session's
  handlers and waits and those without `~session`, and a detach only its
  session's. A detach still checks the calls in flight on every session. (#41)
- `cdp-lwt`: a `Curl_transport.connect` started right after another `connect`
  returned, in the continuation of a reply, or in an `on_event` handler failed
  with "API function called from within callback". So did any other Curl_lwt
  request started there, such as a plain HTTP GET. Both now work. With libcurl
  8.13.0 or newer, a send started there to a Chrome that stopped reading no
  longer freezes the process: timers keep running, and the call fails with
  `Connection.Call_timeout` or with the send's error. (#40)
- `cdp-lwt`: cancelling `Curl_transport.connect` before the server accepted
  the websocket upgrade left the connection open until the server answered or
  closed it. Now the cancel closes the connection, as `connect_timeout` does,
  and `connect` fails with `Lwt.Canceled`. A cancel that landed on the tick
  right after the handshake was ignored, so the caller still got the
  transport and the code after `connect` ran. Now it fails and closes the
  same way. (#48)
- `cdp-lwt`: `next_event` on a session that already detached or was forgotten
  fails at once with `Session_detached`, and `on_event` on it does nothing.
  Before, the wait never ended. As with calls (see Breaking), this covers the
  last 4,096 such sessions; a wait on an older one waits as before. (#55)
- `cdp-lwt`: Chrome from `launch` exits when the program dies, even from
  `kill -9`, because the pipe closes. Before, a program killed by a signal
  sent to its pid alone left its Chrome running. Its profile folder can stay
  in the temporary folder then. The doc of `Chrome.t` names one case where
  Chrome lives on: a child that the program forked after the launch.
  A Chrome from `launch_with_port` still outlives a program killed this way.
- `cdp-lwt`: on OCaml 5, `launch` and `launch_with_port` work in a program
  that already called `Domain.spawn`. Before, `launch` failed with
  `Failure "Unix.fork may not be called after any domain has been spawned"`
  and left the temporary profile folder behind. A launch whose spawn fails,
  for example with `E2BIG` for a very long `extra_args`, now removes the
  temporary profile folder, then fails with the spawn's `Unix.Unix_error`.

## Added

- `cdp`: Fetch, Input, Log and Performance are now generated by default, e.g.
  `Cdp.Fetch.Enable` to pause requests and `Cdp.Input.Dispatch_mouse_event` to
  click. (#44)
- `cdp`: the Inspector domain is generated, so its events are typed, e.g.
  `Cdp.Inspector.Target_crashed.event` for a crashed tab. Chrome marks the
  domain experimental, so using it prints the `experimental` alert; silence it
  with `[@alert "-experimental"]`.
- `cdp-lwt`: `Connection.forget_session connection session` treats `session`
  as closed, as when Chrome reports it detached: its in-flight calls and
  `next_event` waits fail with `Session_detached`, its `on_event` handlers
  stop, and a crash mark on it is cleared. It sends nothing to Chrome. Use it
  when the program closed the tab or detached the session itself and does not
  want to wait for Chrome's report. From then on, calls and waits on that
  session fail at once with `Session_detached`, and `on_event` on it does
  nothing; to stop one handler, use the unsubscribe function `on_event`
  returns. (#41, #55)
- `cdp-lwt`: `Connection.create` and `with_connection` take `?on_dropped`. The
  connection calls it with a `Connection.dropped` value when an `on_event`
  handler raises, when an event's params do not parse for a handler (one value
  per handler that wanted the event), and when a message is not CDP: not JSON,
  nested too deeply, or neither a reply nor an event. Before, these were
  dropped silently. A fourth kind, a message whose handling raised, comes only
  from a bug in cdp-lwt. As before, the raising handler stays subscribed, the
  other handlers still run, and the connection keeps working.
  `Connection.dropped_to_string` gives one line for a log. It cuts the raw
  message, the parse error and an exception's text to 200 bytes each and
  escapes control characters, so a page cannot send escape codes to the
  terminal. Without a hook, the connection writes that line to stderr for the
  first drop of each kind and event name, for example
  `Cdp_lwt.Connection: an on_event handler of Page.loadEventFired on session 8E2C5D1A raised Not_found; later drops like this one on this connection are not printed`.
  A drop on another session counts as the same, and a new connection prints
  again. A failed write to stderr is ignored. `~on_dropped:ignore` keeps it
  quiet. An exception from the hook goes to `Lwt.async_exception_hook`, whose
  default prints it and ends the program. (#42)
- `cdp-lwt`: `Curl_transport.check_loaded_libcurl ()` raises the new
  `Curl_transport.Unsupported_libcurl` when the libcurl the program loaded is
  older than 8.13.0 or has no WebSockets. It is the check `connect` runs
  first. Call it at boot to fail before the program connects. The
  exception carries `version`, libcurl's own version text such as `"7.88.1"`,
  and `has_websockets`. An uncaught one ends the program with
  `Fatal error: exception Cdp_lwt.Curl_transport.Unsupported_libcurl: cdp-lwt needs libcurl 8.13.0 or newer, built with WebSockets. The loaded libcurl is 7.88.1, without WebSockets.`
- `cdp-lwt`: `Chrome.launch_with_port` and `with_launch_with_port` start
  Chrome with a DevTools port, as `launch` and `with_launch` did before, with
  the arguments they had, `?port` included. They give a
  `Chrome.Port_launch.t`, `{ ws_url; kill }`, private like `Chrome.t`;
  connect to `ws_url` with `Curl_transport.connect`. Use them for a second
  client, a DevTools frontend, or more than one connection to one Chrome.
- `cdp-lwt`: `launch` and `with_launch` take `?max_message_size`, the cap on
  one message from Chrome in bytes, 256 MiB by default. A message over it
  fails the waiting calls with `Transport.Message_too_large`, and the
  connection ends. Chrome runs on until `kill` or `Connection.close`.
- `cdp-lwt`: `Transport.default_max_message_size`, 256 MiB, the default cap
  of both transports. `Curl_transport.default_max_message_size` has the same
  value.
- `cdp-lwt`: `launch`, `with_launch`, `launch_with_port` and
  `with_launch_with_port` take `?user_data_dir`, the profile folder, instead
  of a fresh temporary one. The launch makes the folder when it is missing,
  with each missing parent, all with mode 0o700, and Chrome uses it. A path
  that is there and is not a folder, such as a file or a link that does not
  lead to a folder, fails with `Invalid_argument` before anything starts, for
  example
  `Cdp_lwt.Chrome.launch: user_data_dir /tmp/notes.txt exists and is not a folder`.
  Any other failure to make the folder or to check what is there fails with
  that `Unix.Unix_error`, such as a parent that is a file, or a link into a
  folder the program may not enter. `kill`, the end of a
  `with_` form and the clean-up at a normal program exit stop Chrome and keep
  the folder with what Chrome wrote in it. They stop only the launched Chrome,
  never another process that uses the folder. A relative path is made
  absolute from the program's working folder at launch. An empty string fails
  with `Invalid_argument` before anything starts, and so does a folder that
  ends in whitespace, such as `"/tmp/job "`, which Chrome drops. The launch
  never removes the folder, not even one it made, also not when its spawn
  fails. Crash dumps go into the folder's `Crash Reports`, unless the program
  set its own location, with `BREAKPAD_DUMP_LOCATION` in its environment or an
  `extra_args` entry that starts with `--breakpad-dump-location`.
  A launch fails with `Invalid_argument` before it starts anything when its
  folder is, or is inside, the `user_data_dir` of a Chrome this program
  launched that still runs, or the temporary profile of a launch whose `kill`
  has not returned, since `kill` removes that profile with what is in it.
  Folders compare as absolute, normalized paths, so `p1` and `./p1/` are the
  same folder. For example, a second launch on `/tmp/p1` while the first
  Chrome on it runs fails with
  `Cdp_lwt.Chrome.launch: user_data_dir /tmp/p1 is in use by a Chrome this program launched, which still runs`.
  Once the launch sees that Chrome's exit, after `kill` or a crash, a launch
  on `/tmp/p1` works again. Use one folder per running Chrome: the launch
  cannot see other programs. When another program's Chrome uses the folder,
  the chrome binary exits, so the launch fails with `Exited_early`, and
  chrome-headless-shell has no such lock and starts.
- `cdp-lwt`: `launch`, `with_launch`, `launch_with_port` and
  `with_launch_with_port` take `?on_stderr_line`, called with each line Chrome
  writes to stderr, empty ones too, from the first, without the line end and
  cut at 4,096 bytes. For example, `~on_stderr_line:prerr_endline` copies
  Chrome's stderr to the program's. The calls end when Chrome's stderr ends,
  or once `kill` returned or a call of it was cancelled; later lines are read
  and dropped. The callback runs inside the reader of Chrome's stderr, so a
  slow callback slows the reading, a callback that blocks stops the reading,
  and a Chrome whose stderr pipe is full then waits. The reader lets other Lwt
  work run once per read of up to 4,096 bytes, so that work can wait for the
  calls of the callback on the lines of two reads, up to 8,192 bytes. An
  exception from the callback goes to `Lwt.async_exception_hook`. Lwt's
  default hook prints it and exits the program, so the reading goes on only
  when the program set its own hook. An exception from the program's hook is
  dropped, and the reading goes on.
- `cdp-lwt`: `Chrome.Exited_early` carries `exit_status`, how Chrome ended
  when it died before it was ready: for example `Some (Unix.WEXITED 1)` for an
  exit with code 1, or `Some (Unix.WSIGNALED Sys.sigkill)` for a Chrome killed
  with SIGKILL. After the end of Chrome's pipe (`launch`) or its stderr
  (`launch_with_port`), the launch waits up to 1 s for Chrome's own exit.
  `exit_status` is `None` when Chrome still ran then, so the launch stopped
  it, or when the program reaped it itself.

## Changed

- `cdp-lwt`: the real-Chrome tests (`make test-browser`) are split into four
  alcotest files, and each test launches its own Chrome, so one failure no
  longer stops the rest. `alcotest-lwt` is a new test-only dependency.
- `cdp-lwt`: when the program is waiting for Chrome over the WebSocket, the
  first reply, event, end of the stream or transport failure of a batch now
  arrives on Lwt's next tick, as with `Lwt.pause ()`. A batch is every message
  that libcurl reads before that tick, in one read or several. The rest of the
  batch follows on that same tick. Each message is handed over after the code
  the previous one itself woke, such as the continuation of the call it
  answered. Code that this code wakes in turn, for example through an
  `Lwt_mutex`, can run after the next message, so start a `next_event` wait
  before handing an event off. The outcome of `Curl_transport.connect` also
  arrives on the next tick, except a cancel and a failure with
  `Unsupported_libcurl`, which come at once.
  Messages keep their order. Code that times things in handlers sees the
  difference. (#40)
- `cdp-lwt`: over the pipe of `launch`, a message that Chrome had already sent
  when the connection asked for the next one is handed over one
  `Lwt.wakeup_later` turn later, after the code the previous message itself
  woke. So a `next_event` wait started when the first of two events in one
  read arrives gets the second, as on the WebSocket. A message the connection
  had to wait for gets no pause from the pipe. When Chrome keeps the pipe
  full, the pipe pauses once per read, so timers such as a call's timeout can
  run. As on the WebSocket, code that this code wakes in turn, for example
  through an `Lwt_mutex`, can run after the next message.
- `cdp-lwt`: a connection made without `on_dropped` now writes the first drop
  of each kind and event name to stderr; `~on_dropped:ignore` keeps the old
  silence. (#42)
- `cdp-lwt`, `cdp`: a large reply over the WebSocket, such as a full-page
  screenshot, needs about 3 times its size in memory at its peak. Before, it
  needed 4 times, and 5.5 times for a 32 MiB reply. No connection keeps a
  buffer after a reply. For example, a 32 MiB reply grew the process by
  176 MiB at its peak and left a 64 MiB buffer on the connection until it
  closed. Now it grows the process by 96 MiB and leaves nothing. A reply that
  arrives in one frame, as Chrome sends it, is now allocated once, at its
  full size, instead of in a growing buffer, and `Cdp.Envelope.parse_string`
  no longer copies the message before Yojson reads it. `parse_string` keeps
  its signature and its results. A frame larger than `max_message_size` now
  fails with `Transport.Message_too_large` (see Breaking) at its first chunk,
  before the rest of the frame arrives. Before, it failed once the bytes
  received passed the cap. It is the same exception, and the connection ends
  the same way.
- `cdp-lwt`: with `launch`, replies come over the pipe, where a large reply
  needs about 4 times its size in memory at its peak, and the WebSocket about
  3 times. A message on the pipe does not say its size first, so it is read
  in pieces and then joined into one string: one copy more than on the
  WebSocket. For example, a 32 MiB reply grows the process by 128 MiB at its
  peak, and a 64 MiB reply by 256 MiB. As on the WebSocket, nothing stays
  after the reply.
- `cdp-lwt`: `kill`, for both kinds of launch, waits up to 1 s for the end of
  Chrome's stderr after Chrome exited, with or without `on_stderr_line`, so
  the callback gets the last lines Chrome wrote as it stopped. When something
  still holds Chrome's stderr open after Chrome exited, such as a process
  Chrome started, `kill` takes up to 1 s longer than before. A launch that
  fails, by an early exit or by a timeout, then waits up to 1 s more after
  `kill` for the end of Chrome's stderr before it takes the last lines for
  its error, with or without `on_stderr_line`, so a slow `on_stderr_line`
  does not cut those lines short. That wait takes the full 1 s only when
  something still holds Chrome's stderr.

## Packaging

- `cdp-lwt`: not available on openSUSE Leap 16.1, and its tests are skipped
  where opam reports `os-distribution` `cygwin`, which includes Windows opam
  with its own Cygwin. Both match the `cdp-lwt.0.2.1` file in opam-repository.
  On openSUSE 16.1 the `libcurl-devel` that `conf-libcurl` installs conflicts
  with the image's own `libcurl-mini4`. On opam CI's Cygwin runner the test
  programs fail to start (0xc0000139), while they pass on a fresh Cygwin.
- `cdp-lwt`: the WebSocket needs a system libcurl 8.13.0 or newer, built with
  WebSockets. The README used to say 7.86. `Curl_transport.connect` checks the
  loaded libcurl and fails with `Unsupported_libcurl` when it is older or has
  no WebSockets. (#40)

# 0.2.1 (2026-12-01)

Packaging only: no change to the libraries.

## Packaging

- `cdp-gen`: the fetch test sent SIGTERM to `cdp-gen` after finding it with
  `ps`, which many opam CI images lack or limit (Fedora, CentOS, Debian
  testing, Alpine's BusyBox, the macOS sandbox); on FreeBSD it never found
  `cdp-gen`. The test now reads its pid from a file and needs no `ps`.

- `cdp-lwt`: needs lwt_ppx 5.9.3 or later, and no 6.0 release. On OCaml
  4.14, lwt_ppx 5.9.2, 6.0.0~beta01 and 6.0.0 put the type in
  `let%lwt (x : t) = e` on the promise instead of the value, so `cdp-lwt`
  0.2.0 failed to build with them.

- `cdp-gen`: on Windows the fetch test is skipped, and a stale-files test no
  longer compares the error text, which Windows words differently.
  `cdp-gen fetch` does not work on native Windows yet: it looks for curl with
  `command -v curl > /dev/null`, which cmd.exe cannot run.

# 0.2.0 (2026-11-30)

First opam release of `cdp-lwt`. `cdp` is generated from protocol r1756183 (0.1.0: r1687809).

## Breaking

Changes that can stop existing code from compiling or change what it gets back.

- `cdp`: `make_params` asks for a required list as a labelled argument,
  `~cookies`, like every other required field. It used to make every list
  optional with a default of `[]`, so `Network.Set_cookies.make_params ()`
  compiled and set no cookies. Breaking: 26 builders change, 2 of them
  stable commands (`Network.Set_cookies ~cookies`,
  `Dom.Set_file_input_files ~files`); the others are experimental commands
  and event params. Pass `~cookies:[]` to keep the old behaviour. The
  builders are now written by cdp-gen instead of `[@@deriving make]`, so a
  library built from generated code no longer needs `ppx_deriving.make`.

- `cdp`, `cdp-lwt`: a reply whose `error` cannot be read (not an object, or
  no whole-number `code` and string `message`) used to be dropped, so its call
  waited for the timeout. It is now `Cdp.Envelope.Malformed_response`, and the
  call fails at once with `Cdp_lwt.Connection.Malformed_reply`, which carries
  the raw error. A float `code` that is not a whole number, which used to give
  `Protocol_error` with the code truncated, now gives `Malformed_reply` too.
  Breaking: code that matches every `Envelope.incoming` case needs one more.

- `cdp`: an optional field of a generated protocol type that Chrome sends as
  `null` is no longer read as missing. `{"value":null}` (for example `Runtime.evaluate "null"`) now gives
  `` Some `Null `` and writes back as `"value":null`; an optional number sent
  as `null` gives `Some nan`, like a required one. A field whose type cannot
  be `null` (a string, a record, an enum) still reads a `null` as `None`.
  Breaking: code that matched `None` for these results now gets `Some`.
  The hand-written `Envelope.error.data` is unchanged: a `null` there is still
  `None`.

- `cdp-lwt`: `Connection.call ~timeout` accepts seconds above 0 or
  `Float.infinity`. A NaN, 0 or negative timeout now fails at once with
  `Invalid_argument` and sends nothing; NaN and `Float.neg_infinity` used to
  wait forever, and 0 or a negative number gave up with `Call_timeout`, maybe
  after the command had already gone out.
  Breaking: code that computes `deadline -. now` and catches `Call_timeout`
  gets `Invalid_argument` once the deadline has passed.

- `cdp`, `cdp-gen`, `cdp-lwt`: need yojson 3.0 or later. Older versions have
  JSON shapes the glue does not handle.

- `cdp`: two enum types are renamed because they shared a name with
  `Page.navigation_type`: `Page.Frame_started_navigating.navigation_type` is
  now `frame_started_navigating_navigation_type`, and
  `Page.Navigated_within_document.navigation_type` is now
  `navigated_within_document_navigation_type`. Field names are unchanged.

- `cdp-lwt`: `Connection.t`'s `pending` table holds a named record,
  `{ session; deliver_outcome }`, instead of a pair. Only code that reads
  that table directly is affected.

- `cdp`: `Cdp.Json.hex_value` and `Cdp.Json.unicode_escape_at` are now
  `parse_hex_digit` and `read_unicode_escape_at`. They are helpers of the
  surrogate repair; nothing else changed.

## Fixed

- `cdp-lwt`: cancelling a call while its frame is half sent (a big command,
  a full socket) returns `Canceled` at once and the frame still finishes. It
  used to stop mid-frame and let the next command's bytes land inside it, so
  Chrome read garbage and dropped the connection. A call cancelled while it
  waits for its turn to send is never sent; one cancelled later still reaches
  Chrome, and only its reply is dropped. A send that gives up after its
  retries now closes the connection even when 0 bytes were reported, since
  libcurl already holds the start of the frame.

- `cdp-lwt`: `Connection.call ~timeout` now covers sending the command too,
  not only waiting for the reply. A call queued behind a big or slow send
  used to wait far past its timeout. Like a cancel, a timeout drops a command
  still waiting for its turn and lets one already being sent finish. A
  session detach or a dead connection now fails a call at once, even while
  its send still waits. Custom transports: a timeout now cancels `send`, so
  `send` must deliver a message whole or not at all when cancelled.

- `cdp-lwt`: `Connection.call` with a command whose raw JSON holds infinity or
  NaN (like a `Runtime.CallArgument` value; typed number fields already send
  `null`) fails at once with `Invalid_argument "Cdp_lwt.Connection.call <command>: ..."` and
  sends nothing. It used to fail with a raw `Yojson.Json_error` and keep the
  call in the pending table for the life of the connection. A failed send now
  removes the call from the pending table too.

- `cdp`: `Envelope.parse_string` returns `Error "cdp: message is nested too
  deeply"` for text whose arrays and objects nest more than
  `Envelope.max_nesting_depth` (10,000) levels, checked before parsing, and
  when the stack overflows anyway. `Stack_overflow` used to escape, on OCaml
  4.14 from about 100,000 levels.

- `cdp`: a protocol `number` field is now `Cdp_json.number`, an alias of
  `float`. Chrome writes NaN and Infinity as `null`; such a value decodes as
  `nan` instead of failing the whole message, and encodes back as `null`.
  Sealed number ids such as `Network.Monotonic_time` do the same.

- `cdp`: `Cdp_json.show`, and so every derived `show` and `pp`, prints an
  infinite or NaN number as `"inf"`, `"-inf"` or `"nan"` instead of raising.
  Yojson 3 refuses to print them, and Chrome messages can hold them (`1e400`).

- `cdp`: the derived `show` and `pp` of number fields and of number aliases
  such as `Network.Monotonic_time` print a NaN as `nan` whatever its sign
  bit, the same words `Cdp.Json.show` uses. A NaN from `0. /. 0.` used to
  print as `-nan` on x86.

- `cdp`: `Cdp.Json.equal`, and so every derived `equal` on a raw JSON field,
  compares numbers with `Float.equal`: `nan` equals `nan` (it did not), and
  `0.` still equals `-0.`. A value now always equals itself, as typed number
  fields already did. Object keys still compare in any order; a key that
  appears twice keeps its order, as in yojson.

- `cdp-gen`: `generate` writes every file to a temporary file with a unique
  name, renames them into place only when all were written, and removes the
  files of dropped domains last. A failed write now leaves the output
  directory as it was; it used to delete the stale files first and leave a
  mix of new and old files that did not compile. A rename that fails midway
  (rare) can still leave a mix, without temporary files; a rerun fixes it.
  A directory named like a generated file no longer stops the run.

- `cdp-gen`: `fetch` extracts each file into its own uniquely named temporary
  file and only ever removes those. It used fixed names like
  `browser_protocol.json.tmp`, so a failed download deleted such a file even
  when it was not its own, and REVISION now moves into place together with
  the JSON files. Ctrl-C or SIGTERM while `fetch` or `generate` writes its
  files now lets them finish or removes the temporary files, then exits with
  130; Ctrl-C while curl or tar runs stops that command, so `fetch` reports it
  as failed. A signal the caller set to ignored stays ignored. Two fetches
  into the same directory at once are still not supported.

- `cdp-gen`: `generate` removes generated `cdp_*.ml` files that the current
  run does not produce, so a domain dropped from the selection no longer
  leaves stale files that break the next build. Files without the generator
  header are left alone.

## Added

- `cdp`: `Cdp.Envelope.parse_string` turns raw websocket text into a message:
  it repairs lone surrogates, keeps integers past 63 bits as floats, and
  returns an `Error` for text that is not a CDP message. A transport needs only this call.

- `cdp`: `Cdp.Envelope.build_request ~id ?session command` builds the wire
  request straight from a typed command, for transports other than `cdp-lwt`.

- `cdp-gen`: `--version`.

- `cdp-gen`: `--help` on every command, paths checked up front, and any
  number of protocol files instead of exactly two.

- `cdp-gen`: `generate` also writes the four glue modules the generated files
  need (`cdp_json.ml`, `cdp_command.ml`, `cdp_event.ml`, `cdp_envelope.ml`),
  so the output directory compiles on its own. Nothing to copy from `lib/`.

- `cdp-gen`: when the selected domains point at domains outside the
  selection, one message now lists all of them, for example
  `Fetch also needs Network,IO,Page,Runtime,Debugger,Emulation,DOM,Security`,
  instead of one missing domain per run.

- `cdp`, `cdp-gen`: protocol descriptions are now doc comments on every
  domain, type, record field, command and event, so Merlin hover and odoc
  show the Chrome text.

## Changed

- `cdp`: protocol updated from r1687809 to r1756183.

- `cdp`: large messages parse faster: one scan before parsing checks nesting
  depth and finds lone surrogates, and a message with a valid emoji is no
  longer copied. A 50 MB reply takes about 305 ms instead of 431 ms.

The next two add warnings and alerts; builds that turn alerts into errors may
need `-alert` flags.

- `cdp`, `cdp-gen`: deprecated and experimental flags now also reach record
  fields (`[@ocaml.deprecated]`, `[@alert experimental]` on the field) and
  whole domains (`[@@@...]` at the top of the domain files and on the `Cdp`
  index aliases).
  Reading a deprecated field such as `Network.Response.headers_text` now warns.
  Two call sites of the deprecated `Network.setCookie` `success` field were removed from the examples and the browser test.

- `cdp`, `cdp-gen`: a command with a protocol `redirect` names the domain that
  now handles it. Deprecated ones say `deprecated in CDP, redirected to the
  Emulation domain`; the five that are not deprecated (for example
  `DOM.hideHighlight`) get `[@@alert redirected "..."]`. Silence it with
  `-alert -redirected` if you rely on them.

## Packaging

- `cdp-lwt`: first release on opam.

- `cdp-lwt`: depends on the released ocurl 0.10.1 (`curl`, `curl_lwt`)
  instead of a git pin, so it can be published to opam.

# 0.1.0 (2026-08-29)

- Initial release
- `cdp`: typed commands, events, and JSON codecs for 10 Chrome DevTools
  Protocol domains (Browser, DOM, Debugger, Emulation, IO, Network, Page,
  Runtime, Security, Target), generated from protocol r1687809
- `cdp-gen`: the generator behind `cdp` — fetches a devtools-protocol
  snapshot and emits typed OCaml modules for the selected domains
- `cdp-lwt`: Lwt client — launches or attaches to a Chrome and drives it
  over libcurl WebSockets. Not yet published to opam: it needs an ocurl
  release with the libcurl WebSocket API (`pin-depends` covers source builds)
