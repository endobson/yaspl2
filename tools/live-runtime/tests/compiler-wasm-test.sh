#!/usr/bin/env bash
set -euo pipefail

RUNFILES="${TEST_SRCDIR:-$0.runfiles}"
WORKSPACE="${TEST_WORKSPACE:-_main}"

exec "${NODE_BIN}" --disable-warning=ExperimentalWarning \
  "${RUNFILES}/${WORKSPACE}/tools/live-runtime/tests/compiler-wasm-test.mjs" \
  "${RUNFILES}/${WORKSPACE}/tools/live-runtime/compiler-wasm.wasm"
