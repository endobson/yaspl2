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
const emitter = path.join(runfilesDir, workspace, 'libraries/prim-language/prim-to-wasm-test');
const wasiRunner = path.join(runfilesDir, workspace, 'libraries/yaspl/wasi-runner.mjs');

const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'prim-wasm-exec-test-'));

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
  const wasmFile = path.join(tmpDir, `${name}.wasm`);
  fs.writeFileSync(wasmFile, res.stdout);
  return { wasmFile, bytes: res.stdout };
}

function runWasiCase({
  name,
  args = [],
  expectedExit,
  expectedStdout = '',
  expectedStderr = '',
}) {
  const { wasmFile, bytes } = emitWasm(name);
  assert.ok(WebAssembly.validate(bytes), `[${name}] WebAssembly.validate failed`);
  const res = spawnSync(
    process.execPath,
    ['--disable-warning=ExperimentalWarning', wasiRunner, wasmFile, ...args],
    {
      encoding: null,
      maxBuffer: 16 * 1024 * 1024,
    },
  );
  assert.equal(res.error, undefined, `Failed to run ${name}: ${res.error}`);
  assert.equal(res.signal, null, `${name} terminated by signal ${res.signal}`);
  assert.equal(
    res.status,
    expectedExit,
    `[${name}] expected exit ${expectedExit}, got ${res.status}; stderr=${JSON.stringify(res.stderr.toString('utf8'))}`,
  );
  assert.ok(
    Buffer.compare(res.stdout, Buffer.from(expectedStdout, 'utf8')) === 0,
    `[${name}] stdout mismatch: expected ${JSON.stringify(expectedStdout)}, got ${JSON.stringify(res.stdout.toString('utf8'))}`,
  );
  assert.ok(
    Buffer.compare(res.stderr, Buffer.from(expectedStderr, 'utf8')) === 0,
    `[${name}] stderr mismatch: expected ${JSON.stringify(expectedStderr)}, got ${JSON.stringify(res.stderr.toString('utf8'))}`,
  );
  console.log(`PASS [${name}]: exit=${res.status} stdout=${JSON.stringify(res.stdout.toString('utf8'))}`);
}

async function runTrapCase(name) {
  const { bytes } = emitWasm(name);
  assert.ok(WebAssembly.validate(bytes), `[${name}] WebAssembly.validate failed`);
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
      (err) => err instanceof WebAssembly.RuntimeError,
    );
  } finally {
    fs.closeSync(devNullFd);
  }
  console.log(`PASS [${name}]: trapped as expected`);
}

try {
  runWasiCase({ name: 'write_stdout', expectedExit: 5, expectedStdout: 'hello' });
  runWasiCase({ name: 'nested_write', expectedExit: 4, expectedStdout: 'abcdabcd' });
  runWasiCase({ name: 'mem_packed', expectedExit: 42 });
  runWasiCase({ name: 'casts_trunc', expectedExit: 43 });
  runWasiCase({ name: 'binops_runtime', expectedExit: 42 });
  runWasiCase({ name: 'while_local_and_shadow', expectedExit: 42 });
  runWasiCase({ name: 'non_first_int8_main', args: ['a', 'b'], expectedExit: 13 });
  runWasiCase({ name: 'multi_lib_write', expectedExit: 2, expectedStdout: 'AB' });
  await runTrapCase('trap_fallthrough');
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
