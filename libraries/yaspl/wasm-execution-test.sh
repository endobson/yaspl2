#!/usr/bin/env bash
set -euo pipefail

EMITTER="${TEST_SRCDIR}/${TEST_WORKSPACE}/libraries/yaspl/intermediate-to-wasm-test"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

run_wasi_case() {
  local name="$1"
  local expected_exit="$2"
  local expected_stdout="$3"

  local wasm_file="${TMP_DIR}/${name}.wasm"
  local out_file="${TMP_DIR}/${name}.stdout"
  "$EMITTER" "$name" > "$wasm_file"

  set +e
  "${NODE_BIN}" -e "
    const fs = require('node:fs');
    const { WASI } = require('node:wasi');
    (async () => {
      const wasi = new WASI({
        version: 'preview1',
        returnOnExit: true,
        args: ['test-prog', 'arg1'],
        env: {},
      });
      const bytes = fs.readFileSync(process.argv[1]);
      if (!WebAssembly.validate(bytes)) {
        throw new Error('WebAssembly.validate failed');
      }
      const { instance } = await WebAssembly.instantiate(bytes, wasi.getImportObject());
      process.exit(wasi.start(instance));
    })().catch((err) => {
      console.error(err);
      process.exit(255);
    });
  " "$wasm_file" > "$out_file"
  local actual_exit=$?
  set -e

  if [[ "$actual_exit" -ne "$expected_exit" ]]; then
    echo "FAIL [$name]: expected exit $expected_exit, got $actual_exit" >&2
    exit 1
  fi

  local actual_stdout
  actual_stdout="$(cat "$out_file")"
  if [[ "$actual_stdout" != "$expected_stdout" ]]; then
    echo "FAIL [$name]: expected stdout '$expected_stdout', got '$actual_stdout'" >&2
    exit 1
  fi

  echo "PASS [$name]: exit=$actual_exit stdout='$actual_stdout'"
}

run_wasi_trap_case() {
  local name="$1"

  local wasm_file="${TMP_DIR}/${name}.wasm"
  "$EMITTER" "$name" > "$wasm_file"

  "${NODE_BIN}" -e "
    const fs = require('node:fs');
    const { WASI } = require('node:wasi');
    (async () => {
      const wasi = new WASI({
        version: 'preview1',
        returnOnExit: true,
        args: ['test-prog', 'arg1'],
        env: {},
      });
      const bytes = fs.readFileSync(process.argv[1]);
      if (!WebAssembly.validate(bytes)) {
        throw new Error('WebAssembly.validate failed');
      }
      const { instance } = await WebAssembly.instantiate(bytes, wasi.getImportObject());
      try {
        const code = wasi.start(instance);
        console.error('Expected WebAssembly.RuntimeError trap, got exit ' + code);
        process.exit(1);
      } catch (err) {
        if (!(err instanceof WebAssembly.RuntimeError)) {
          console.error('Expected WebAssembly.RuntimeError, got:', err);
          process.exit(1);
        }
      }
    })().catch((err) => {
      console.error(err);
      process.exit(1);
    });
  " "$wasm_file"

  echo "PASS [$name]: trapped as expected"
}

run_wasi_case "arith" 18 ""
run_wasi_case "join" 42 ""
run_wasi_case "bytes" 106 "hi"
run_wasi_case "adt" 75 "pair"
run_wasi_case "closures" 42 ""
run_wasi_case "tailrec" 0 ""
run_wasi_case "wasi_io" 42 "hello wasi"
run_wasi_case "io_prims" 0 ""
run_wasi_case "call6" 42 ""
run_wasi_case "try_read_bytes" 0 ""
run_wasi_trap_case "trap_neg_make_bytes"
run_wasi_trap_case "trap_oob_write_bytes"
run_wasi_trap_case "trap_oob_bytes_ref"
