fetch with a fake curl that copies a local tarball instead of downloading.

  $ mkdir -p package/json bin out
  $ echo '{"domains":[{"domain":"Alpha","types":[]}]}' > package/json/browser_protocol.json
  $ echo '{"domains":[{"domain":"Beta","types":[]}]}' > package/json/js_protocol.json
  $ echo 'BSD-3-Clause' > package/LICENSE
  $ tar -czf protocol.tgz package
  $ cat > bin/curl << 'EOF2'
  > #!/bin/sh
  > [ -n "$FAKE_CURL_FAILS" ] && exit 22
  > while [ "$1" != "-o" ]; do shift; done
  > cp "$TESTCASE_ROOT/protocol.tgz" "$2"
  > EOF2
  $ export REAL_TAR="$(command -v tar)"
  $ cat > bin/tar << 'EOF2'
  > #!/bin/sh
  > case "$*" in *js_protocol*) [ -n "$FAKE_TAR_SENDS_TERM" ] && {
  >   ancestor=$PPID
  >   for _step in 1 2 3 4; do
  >     [ "$(ps -o comm= -p "$ancestor" | tr -d ' ')" = cdp-gen ] && { kill -TERM "$ancestor"; break; }
  >     ancestor=$(ps -o ppid= -p "$ancestor" | tr -d ' ')
  >   done
  > } ;; esac
  > exec "$REAL_TAR" "$@"
  > EOF2
  $ chmod +x bin/curl bin/tar
  $ export PATH="$PWD/bin:$PATH" TESTCASE_ROOT="$PWD"

A failed download leaves a file that was already there alone.

  $ echo 'my own notes' > out/browser_protocol.json.tmp
  $ FAKE_CURL_FAILS=1 cdp-gen fetch out 123 > /dev/null 2>&1; echo "exit $?"
  exit 1
  $ cat out/browser_protocol.json.tmp
  my own notes

A good fetch puts the files in place with the usual permissions and leaves no temporary file of its own.

  $ umask 022 && cdp-gen fetch out 123
  fetched protocol r123 into out/
  $ ls out
  LICENSE
  REVISION
  browser_protocol.json
  browser_protocol.json.tmp
  js_protocol.json
  $ ls -l out/js_protocol.json | cut -c1-10
  -rw-r--r--

An extracted file that is not a protocol definition moves nothing into place and leaves nothing behind.

  $ echo 'not json' > package/json/js_protocol.json && tar -czf protocol.tgz package
  $ rm out/*.json out/LICENSE out/REVISION
  $ cdp-gen fetch out 124
  cdp-gen: downloaded js_protocol.json is not valid JSON
  [1]
  $ ls out
  browser_protocol.json.tmp

A tarball missing a file fails after the first extractions and leaves no temporary file of its own.

  $ tar -czf protocol.tgz package/LICENSE package/json/browser_protocol.json
  $ cdp-gen fetch out 125 > /dev/null 2>&1; echo "exit $?"
  exit 1
  $ ls out
  browser_protocol.json.tmp

SIGTERM during extraction still removes the temporary files.

  $ echo '{"domains":[{"domain":"Beta","types":[]}]}' > package/json/js_protocol.json && tar -czf protocol.tgz package
  $ FAKE_TAR_SENDS_TERM=1 cdp-gen fetch out 126
  cdp-gen: interrupted
  [130]
  $ ls out
  browser_protocol.json.tmp

A SIGTERM the caller set to ignored stays ignored, and the fetch finishes.

  $ (trap '' TERM; FAKE_TAR_SENDS_TERM=1 cdp-gen fetch out 127)
  fetched protocol r127 into out/
  $ cat out/REVISION
  r127
