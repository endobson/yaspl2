import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { WASI } from 'node:wasi';

const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
if (!runfilesDir) {
  throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
}
const workspace = process.env.TEST_WORKSPACE || '_main';
const emitter = path.join(runfilesDir, workspace, 'libraries/core-language/lower-to-wasm-test');
const wasiRunner = path.join(runfilesDir, workspace, 'libraries/yaspl/wasi-runner.mjs');

const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'core-wasm-exec-test-'));

function emitWasm(name) {
  const res = spawnSync(emitter, [name], { encoding: null, maxBuffer: 64 * 1024 * 1024 });
  assert.equal(res.error, undefined, `Failed to spawn emitter for ${name}: ${res.error}`);
  assert.equal(res.signal, null, `Emitter killed by signal for ${name}: ${res.signal}`);
  assert.equal(
    res.status,
    0,
    `Emitter failed for ${name} (exit ${res.status}): ${res.stderr.toString('utf8')}`,
  );
  assert.ok(res.stdout.length > 0, `Emitter produced empty output for ${name}`);
  assert.ok(WebAssembly.validate(res.stdout), `[${name}] WebAssembly.validate failed`);
  const wasmFile = path.join(tmpDir, `${name}.wasm`);
  fs.writeFileSync(wasmFile, res.stdout);
  return { wasmFile, bytes: res.stdout };
}

function runWasiCase({ name, expectedExit }) {
  const { wasmFile } = emitWasm(name);
  const res = spawnSync(
    process.execPath,
    ['--disable-warning=ExperimentalWarning', wasiRunner, wasmFile],
    { encoding: null, maxBuffer: 16 * 1024 * 1024 },
  );
  assert.equal(res.error, undefined, `Failed to run ${name}: ${res.error}`);
  assert.equal(res.signal, null, `${name} terminated by signal ${res.signal}`);
  assert.equal(
    res.status,
    expectedExit,
    `[${name}] expected exit ${expectedExit}, got ${res.status}; stderr=${JSON.stringify(res.stderr.toString('utf8'))}`,
  );
  assert.equal(res.stdout.length, 0, `[${name}] expected empty stdout`);
  assert.equal(res.stderr.length, 0, `[${name}] expected empty stderr`);
  console.log(`PASS [${name}]: exit=${res.status}`);
}

async function runTrapCase(name, expectedSubstr) {
  const { bytes } = emitWasm(name);
  const devNullFd = fs.openSync('/dev/null', 'r');
  try {
    const wasi = new WASI({
      version: 'preview1',
      returnOnExit: true,
      args: [`${name}.wasm`],
      env: {},
      stdin: devNullFd,
    });
    const { instance } = await WebAssembly.instantiate(bytes, wasi.getImportObject());
    assert.throws(
      () => {
        const code = wasi.start(instance);
        throw new Error(`Expected WebAssembly.RuntimeError trap, got exit ${code}`);
      },
      (err) => err instanceof WebAssembly.RuntimeError && err.message.includes(expectedSubstr),
    );
  } finally {
    fs.closeSync(devNullFd);
  }
  console.log(`PASS [${name}]: trapped with ${JSON.stringify(expectedSubstr)}`);
}

try {
  runWasiCase({ name: 'highbit_literals', expectedExit: 0 });
  runWasiCase({ name: 'many_locals', expectedExit: 0 });
  await runTrapCase('trap_div0', 'divide by zero');
  await runTrapCase('trap_rem0', 'remainder by zero');
  await runTrapCase('trap_fallthrough', 'unreachable');
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
