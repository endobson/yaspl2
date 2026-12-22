#!/usr/bin/env bash
set -euo pipefail

DRIVER="$PWD/libraries/io-filesystem-test-driver"

TMP_CREATED=0
if [[ -n "${TEST_TMPDIR:-}" ]]; then
  TMP_BASE="$TEST_TMPDIR"
else
  TMP_BASE="$(mktemp -d)"
  TMP_CREATED=1
fi
cleanup() {
  if [[ "$TMP_CREATED" -eq 1 ]]; then
    rm -rf "$TMP_BASE"
  fi
}
trap cleanup EXIT

mkdir -p "$TMP_BASE/abs" "$TMP_BASE/rel" "$TMP_BASE/sizes"
"$DRIVER" read-fixture
"$DRIVER" abs-roundtrip "$TMP_BASE/abs"
"$DRIVER" write-read "///${TMP_BASE#/}/abs/multi-slash.tmp" "multi-slash-ok"
test -f "$TMP_BASE/abs/multi-slash.tmp"
rm -f "$TMP_BASE/abs/multi-slash.tmp"
(cd "$TMP_BASE/rel" && "$DRIVER" rel-roundtrip)
"$DRIVER" roundtrip-sizes "$TMP_BASE/sizes"

mkdir -p "$TMP_BASE/outside" "$TMP_BASE/work"
ln -s ../outside "$TMP_BASE/work/escape"
(
  cd "$TMP_BASE/work"
  "$DRIVER" make-dir "escape/sub"
  "$DRIVER" write-read "escape/sub/f.txt" "payload"
  "$DRIVER" delete-file "escape/sub/f.txt"
)
test -d "$TMP_BASE/outside/sub"
test ! -e "$TMP_BASE/outside/sub/f.txt"

# Negative filesystem error-path tests (open-path on "", "/", "///", missing
# absolute/relative paths, and duplicate O_EXCL create) are disabled until
# non-panicking filesystem APIs are supported (endobson/yaspl2#137).
# Currently, syscall panics emit ud2 (SIGILL) with a 4 GiB mapped heap, which
# triggers slow Ubuntu CI crash-handler overhead and times out this test.
