#!/usr/bin/env bash
set -euo pipefail

RUNFILES="${TEST_SRCDIR:-$0.runfiles}"
WORKSPACE="${TEST_WORKSPACE:-_main}"

exec "${NODE_BIN}" \
  "${RUNFILES}/${WORKSPACE}/tools/live-runtime/tests/server-test.mjs" \
  "${RUNFILES}/${WORKSPACE}/tools/live-runtime/live-runtime-server" \
  "${RUNFILES}/${WORKSPACE}/tools/live-runtime/compiler-wasm.wasm" \
  "${RUNFILES}/${WORKSPACE}"
