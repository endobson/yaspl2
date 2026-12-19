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

expect_driver_fail() {
  local desc="$1"
  shift
  local err_file="$TMP_BASE/driver-fail.stderr"
  local status=0
  "$@" 2>"$err_file" || status=$?
  if [[ "$status" -eq 0 ]]; then
    echo "Expected $desc to fail, but it succeeded" >&2
    exit 1
  fi
  if [[ "$status" -eq 64 ]]; then
    echo "Expected $desc runtime failure, got usage error (64): $(cat "$err_file")" >&2
    exit 1
  fi
  if grep -q '^Usage:' "$err_file"; then
    echo "Expected $desc runtime failure, got Usage output: $(cat "$err_file")" >&2
    exit 1
  fi
}

mkdir -p "$TMP_BASE/abs" "$TMP_BASE/rel" "$TMP_BASE/sizes"
"$DRIVER" read-fixture
"$DRIVER" abs-roundtrip "$TMP_BASE/abs"
"$DRIVER" write-read "///${TMP_BASE#/}/abs/multi-slash.tmp" "multi-slash-ok"
test -f "$TMP_BASE/abs/multi-slash.tmp"
rm -f "$TMP_BASE/abs/multi-slash.tmp"
(cd "$TMP_BASE/rel" && "$DRIVER" rel-roundtrip)
"$DRIVER" roundtrip-sizes "$TMP_BASE/sizes"

expect_driver_fail "empty path open" "$DRIVER" open-path ""
expect_driver_fail "root path / open" "$DRIVER" open-path "/"
expect_driver_fail "root path /// open" "$DRIVER" open-path "///"
expect_driver_fail "missing absolute path open" "$DRIVER" open-path "$TMP_BASE/does-not-exist"
(cd "$TMP_BASE" && expect_driver_fail "missing relative path open" "$DRIVER" open-path "does-not-exist-relative")
expect_driver_fail "duplicate O_EXCL create" "$DRIVER" create-excl-twice "$TMP_BASE/excl-check.tmp"
printf 'first\n' | cmp -s - "$TMP_BASE/excl-check.tmp"
rm -f "$TMP_BASE/excl-check.tmp"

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
