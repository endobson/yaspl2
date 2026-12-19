#!/usr/bin/env bash
set -euo pipefail

# Verify prim_binary (:exit-with-deps) merged transitive default_runfiles
# from data = ["//examples:hello-world"] (including .wasm/wasi-runner/node on wasm32_wasi).
OUT="$("$PWD/examples/hello-world")"
if [[ "$OUT" != "hello world" ]]; then
  echo "Expected 'hello world', got: $OUT" >&2
  exit 1
fi

# Verify yaspl_binary (:data-runfiles-yaspl-wrapper) executes cleanly and
# merged transitive default_runfiles from data = [":exit"].
"$PWD/libraries/prim-language/examples/data-runfiles-yaspl-wrapper"

set +e
"$PWD/libraries/prim-language/examples/exit"
EXIT_CODE=$?
set -e
if [[ "$EXIT_CODE" -ne 42 ]]; then
  echo "Expected exit code 42 from :exit, got: $EXIT_CODE" >&2
  exit 1
fi
