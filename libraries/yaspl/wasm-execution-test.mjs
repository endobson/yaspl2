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
const emitter = path.join(runfilesDir, workspace, 'libraries/yaspl/intermediate-to-wasm-test');
const wasiRunner = path.join(runfilesDir, workspace, 'libraries/yaspl/wasi-runner.mjs');

const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'wasm-exec-test-'));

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
  stdin = Buffer.alloc(0),
  expectedExit,
  expectedStdout = '',
  expectedStderr = '',
}) {
  const { wasmFile } = emitWasm(name);
  const res = spawnSync(
    process.execPath,
    ['--disable-warning=ExperimentalWarning', wasiRunner, wasmFile, ...args],
    {
      input: stdin,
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
  const wantOut = Buffer.isBuffer(expectedStdout) ? expectedStdout : Buffer.from(expectedStdout, 'utf8');
  const wantErr = Buffer.isBuffer(expectedStderr) ? expectedStderr : Buffer.from(expectedStderr, 'utf8');
  assert.ok(
    Buffer.compare(res.stdout, wantOut) === 0,
    `[${name}] stdout mismatch: expected ${JSON.stringify(wantOut.toString('utf8'))}, got ${JSON.stringify(res.stdout.toString('utf8'))}`,
  );
  assert.ok(
    Buffer.compare(res.stderr, wantErr) === 0,
    `[${name}] stderr mismatch: expected ${JSON.stringify(wantErr.toString('utf8'))}, got ${JSON.stringify(res.stderr.toString('utf8'))}`,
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
      args: [`${name}.wasm`, 'arg1'],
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
  runWasiCase({ name: 'arith', expectedExit: 18 });
  runWasiCase({ name: 'join', expectedExit: 42 });
  runWasiCase({ name: 'bytes', expectedExit: 106, expectedStdout: 'hi' });
  runWasiCase({ name: 'adt', expectedExit: 75, expectedStdout: 'pair' });
  runWasiCase({ name: 'closures', expectedExit: 42 });
  runWasiCase({ name: 'tailrec', expectedExit: 0 });
  runWasiCase({ name: 'wasi_io', args: ['arg1'], expectedExit: 42, expectedStdout: 'hello wasi\n' });
  runWasiCase({ name: 'io_prims', expectedExit: 0 });
  runWasiCase({ name: 'call6', expectedExit: 42 });
  runWasiCase({ name: 'abi', expectedExit: 3 });
  runWasiCase({ name: 'try_read_err', expectedExit: 0 });
  await runTrapCase('trap_neg_make_bytes');
  await runTrapCase('trap_oob_write_bytes');
  await runTrapCase('trap_oob_bytes_ref');
  runWasiCase({
    name: 'cli_io',
    args: ['a b', 'quote"\''],
    stdin: Buffer.from('hello', 'utf8'),
    expectedExit: 255,
    expectedStdout: 'hello',
    expectedStderr: 'err-line\n',
  });
  runWasiCase({ name: 'dce', expectedExit: 27 });
  runWasiCase({ name: 'multi_module', expectedExit: 0, expectedStdout: 'hello-wasm' });
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
