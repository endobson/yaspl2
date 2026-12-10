#!/usr/bin/env bash
set -euo pipefail

RUNFILES="${TEST_SRCDIR:-$0.runfiles}"
WORKSPACE="${TEST_WORKSPACE:-_main}"

if [[ -z "${NODE_BIN:-}" ]]; then
  echo "Error: NODE_BIN is not set" >&2
  exit 1
fi

HARNESS="${RUNFILES}/${WORKSPACE}/tools/live-runtime/e2e/harness.mjs"
if [[ ! -f "$HARNESS" ]]; then
  echo "Error: Harness not found at $HARNESS" >&2
  exit 1
fi

if [[ $# -eq 1 && "$1" == "--self-test" ]]; then
  exec "$NODE_BIN" "$HARNESS" --self-test
elif [[ $# -eq 2 && "$1" == "--tier" ]]; then
  TIER="$2"
  SERVER_BIN="${RUNFILES}/${WORKSPACE}/tools/live-runtime/live-runtime-server"
  if [[ ! -x "$SERVER_BIN" ]]; then
    echo "Error: Server binary not found or not executable at $SERVER_BIN" >&2
    exit 1
  fi
  exec "$NODE_BIN" "$HARNESS" --server "$SERVER_BIN" --tier "$TIER"
else
  echo "Usage: $0 [--self-test | --tier <1|2|3|4>]" >&2
  exit 2
fi
