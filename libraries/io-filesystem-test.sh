#!/usr/bin/env bash
set -euo pipefail

DRIVER="$PWD/libraries/io-filesystem-test-driver"

mkdir -p "$TEST_TMPDIR/abs" "$TEST_TMPDIR/rel"
"$DRIVER" read-fixture
"$DRIVER" abs-roundtrip "$TEST_TMPDIR/abs"
(cd "$TEST_TMPDIR/rel" && "$DRIVER" rel-roundtrip)

if "$DRIVER" open-path "" 2>/dev/null; then
  echo "Expected empty path open to fail" >&2
  exit 1
fi
if "$DRIVER" open-path "/" 2>/dev/null; then
  echo "Expected root path / open to fail" >&2
  exit 1
fi
if "$DRIVER" open-path "///" 2>/dev/null; then
  echo "Expected root path /// open to fail" >&2
  exit 1
fi
if "$DRIVER" open-path "$TEST_TMPDIR/does-not-exist" 2>/dev/null; then
  echo "Expected missing absolute path open to fail" >&2
  exit 1
fi
if (cd "$TEST_TMPDIR" && "$DRIVER" open-path "does-not-exist-relative") 2>/dev/null; then
  echo "Expected missing relative path open to fail" >&2
  exit 1
fi
if "$DRIVER" create-excl-twice "$TEST_TMPDIR/excl-check.tmp" 2>/dev/null; then
  echo "Expected duplicate O_EXCL create to fail" >&2
  exit 1
fi
test -f "$TEST_TMPDIR/excl-check.tmp"
rm -f "$TEST_TMPDIR/excl-check.tmp"
