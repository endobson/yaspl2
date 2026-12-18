import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { WASI } from 'node:wasi';

export function resolveRunfilesPath(relPath) {
  const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
  if (!runfilesDir) {
    throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
  }
  const workspace = process.env.TEST_WORKSPACE || '_main';
  return path.join(runfilesDir, workspace, relPath);
}

export async function withTempDir(prefix, fn) {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), prefix));
  try {
    return await fn(tmpDir);
  } finally {
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

export function runTool(exe, args, label, opts = {}) {
  const res = spawnSync(exe, args, { encoding: null, maxBuffer: 64 * 1024 * 1024, ...opts });
  assert.equal(res.error, undefined, `Failed to spawn ${label}: ${res.error}`);
  assert.equal(res.signal, null, `${label} killed by signal: ${res.signal}`);
  assert.equal(
    res.status,
    0,
    `${label} failed (exit ${res.status}): ${res.stderr.toString('utf8')}`,
  );
  return res;
}

export function emitWasmBytes(emitter, name) {
  const res = runTool(emitter, [name], `Emitter for ${name}`);
  assert.ok(res.stdout.length > 0, `Emitter produced empty output for ${name}`);
  assert.ok(WebAssembly.validate(res.stdout), `[${name}] WebAssembly.validate failed`);
  return res.stdout;
}

export function emitWasmFile(emitter, tmpDir, name) {
  const bytes = emitWasmBytes(emitter, name);
  const wasmFile = path.join(tmpDir, `${name}.wasm`);
  fs.writeFileSync(wasmFile, bytes);
  return { wasmFile, bytes };
}

export function runWasiFileCase({
  wasiRunner,
  name,
  wasmFile,
  args = [],
  stdin = Buffer.alloc(0),
  expectedExit,
  expectedStdout = '',
  expectedStderr = '',
  formatDiff = 'utf8',
}) {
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
  const fmt = (buf) =>
    formatDiff === 'hex' ? buf.toString('hex') : JSON.stringify(buf.toString('utf8'));
  assert.ok(
    Buffer.compare(res.stdout, wantOut) === 0,
    `[${name}] stdout mismatch: expected ${fmt(wantOut)}, got ${fmt(res.stdout)}`,
  );
  assert.ok(
    Buffer.compare(res.stderr, wantErr) === 0,
    `[${name}] stderr mismatch: expected ${fmt(wantErr)}, got ${fmt(res.stderr)}`,
  );
  console.log(`PASS [${name}]: exit=${res.status}`);
}

export async function runWasiTrapBytesCase({
  name,
  bytes,
  args = [],
  expectedSubstr = '',
  expectedStderr = null,
  tmpDir = null,
}) {
  assert.ok(WebAssembly.validate(bytes), `[${name}] WebAssembly.validate failed`);
  const devNullFd = fs.openSync('/dev/null', 'r');
  let errFile = null;
  let errFd = null;
  if (expectedStderr !== null) {
    if (!tmpDir) {
      throw new Error(`[${name}] tmpDir is required when expectedStderr is non-null`);
    }
    errFile = path.join(tmpDir, `${name}.stderr`);
    errFd = fs.openSync(errFile, 'w');
  }
  try {
    const wasi = new WASI({
      version: 'preview1',
      returnOnExit: true,
      args: [`${name}.wasm`, ...args],
      env: {},
      stdin: devNullFd,
      ...(errFd !== null ? { stderr: errFd } : {}),
    });
    const { instance } = await WebAssembly.instantiate(bytes, wasi.getImportObject());
    assert.throws(
      () => {
        const code = wasi.start(instance);
        throw new Error(`Expected WebAssembly.RuntimeError trap, got exit ${code}`);
      },
      (err) =>
        err instanceof WebAssembly.RuntimeError &&
        (expectedSubstr === '' || err.message.includes(expectedSubstr)),
    );
  } finally {
    fs.closeSync(devNullFd);
    if (errFd !== null) {
      fs.closeSync(errFd);
    }
  }
  if (expectedStderr !== null) {
    const actualErr = fs.readFileSync(errFile, 'utf8');
    assert.equal(actualErr, expectedStderr);
    console.log(`PASS [${name}]: trapped and wrote ${JSON.stringify(actualErr)}`);
  } else {
    console.log(`PASS [${name}]: trapped as expected`);
  }
}
