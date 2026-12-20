#!/usr/bin/env bash
set -euo pipefail

DRIVER="$PWD/libraries/io-filesystem-test-driver"

mkdir -p "$TEST_TMPDIR/abs" "$TEST_TMPDIR/rel"
"$DRIVER" read-fixture
"$DRIVER" abs-roundtrip "$TEST_TMPDIR/abs"
(cd "$TEST_TMPDIR/rel" && "$DRIVER" rel-roundtrip)

# Negative filesystem error-path tests (open-path on "", "/", "///", missing
# absolute/relative paths, and duplicate O_EXCL create) are disabled until
# non-panicking filesystem APIs are supported (endobson/yaspl2#137).
# Currently, syscall panics emit ud2 (SIGILL) with a 4 GiB mapped heap, which
# triggers slow Ubuntu CI crash-handler overhead and times out this test.
