import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { WASI } from 'node:wasi';

const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
if (!runfilesDir) {
  throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
}
const workspace = process.env.TEST_WORKSPACE || '_main';
const emitter = path.join(runfilesDir, workspace, 'libraries/yaspl/intermediate-to-wasm-test');
const wasiRunner = path.join(runfilesDir, workspace, 'libraries/yaspl/wasi-runner.mjs');
const { createWrappedWasi, retryViaRoot } = await import(pathToFileURL(wasiRunner).href);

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

async function runPanicNewlineCase(name, expectedStderr) {
  const { bytes } = emitWasm(name);
  const devNullFd = fs.openSync('/dev/null', 'r');
  const errFile = path.join(tmpDir, `${name}.stderr`);
  const errFd = fs.openSync(errFile, 'w');
  try {
    const wasi = new WASI({
      version: 'preview1',
      returnOnExit: true,
      args: [`${name}.wasm`],
      env: {},
      stdin: devNullFd,
      stderr: errFd,
    });
    const { instance } = await WebAssembly.instantiate(bytes, wasi.getImportObject());
    assert.throws(
      () => {
        const code = wasi.start(instance);
        throw new Error(`Expected WebAssembly.RuntimeError trap, got exit ${code}`);
      },
      (err) => err instanceof WebAssembly.RuntimeError && err.message.includes('unreachable'),
    );
  } finally {
    fs.closeSync(devNullFd);
    fs.closeSync(errFd);
  }
  const actualErr = fs.readFileSync(errFile, 'utf8');
  assert.equal(actualErr, expectedStderr);
  console.log(`PASS [${name}]: trapped and wrote ${JSON.stringify(actualErr)}`);
}

async function runMockPreopenCase({ label, wasmName, preopens, expectedDirFd, expectedPath }) {
  const { bytes } = emitWasm(wasmName);
  let memory = null;
  let openedCall = null;
  const mockWasi = {
    args_sizes_get(argcPtr, argvBufSizePtr) {
      const view = new DataView(memory.buffer);
      view.setUint32(argcPtr, 0, true);
      view.setUint32(argvBufSizePtr, 0, true);
      return 0;
    },
    args_get() {
      return 0;
    },
    fd_prestat_get(fd, prestatPtr) {
      const name = preopens[fd];
      if (!name) return 8; // WASI_ERRNO_BADF
      const view = new DataView(memory.buffer);
      view.setUint8(prestatPtr, 0); // __WASI_PREOPENTYPE_DIR
      view.setUint32(prestatPtr + 4, name.length, true);
      return 0;
    },
    fd_prestat_dir_name(fd, pathPtr, pathLen) {
      const name = preopens[fd];
      if (!name) return 8;
      assert.equal(pathLen, name.length, `[${label}] unexpected prestat_dir_name length`);
      new Uint8Array(memory.buffer, pathPtr, pathLen).set(name);
      return 0;
    },
    path_open(dirfd, _dirflags, pathPtr, pathLen, _oflags, _rb, _ri, _fdflags, openedFdPtr) {
      const openedPath = Buffer.from(memory.buffer, pathPtr, pathLen).toString('utf8');
      openedCall = { dirfd, openedPath };
      new DataView(memory.buffer).setUint32(openedFdPtr, 99, true);
      return 0;
    },
    proc_exit(code) {
      const err = new Error(`mock proc_exit(${code})`);
      err.mockExitCode = code;
      throw err;
    },
  };
  const { instance } = await WebAssembly.instantiate(bytes, {
    wasi_snapshot_preview1: mockWasi,
  });
  memory = instance.exports.memory;
  try {
    instance.exports._start();
    assert.fail(`[${label}] expected proc_exit call`);
  } catch (err) {
    if (err?.mockExitCode !== 0) {
      throw err;
    }
  }
  assert.deepEqual(openedCall, { dirfd: expectedDirFd, openedPath: expectedPath }, `[${label}] path_open mismatch`);
  console.log(`PASS [${label}]: dirfd=${openedCall.dirfd} path=${JSON.stringify(openedCall.openedPath)}`);
}

function runInvalidWasmDiagnosticTest() {
  const badWasm = path.join(tmpDir, 'invalid.wasm');
  fs.writeFileSync(badWasm, Buffer.from([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0xff]));
  const res = spawnSync(
    process.execPath,
    ['--disable-warning=ExperimentalWarning', wasiRunner, badWasm],
    { encoding: 'utf8', maxBuffer: 1024 * 1024 },
  );
  assert.equal(res.error, undefined, `Failed to spawn wasi-runner: ${res.error}`);
  assert.equal(res.signal, null, `wasi-runner terminated by signal ${res.signal}`);
  assert.notEqual(res.status, 0, 'Expected non-zero exit for invalid wasm');
  assert.ok(
    res.stderr.includes('CompileError'),
    `Expected CompileError in stderr, got ${JSON.stringify(res.stderr)}`,
  );
  assert.ok(
    !res.stderr.includes('WebAssembly.validate() failed'),
    `Unexpected validate() message in stderr: ${JSON.stringify(res.stderr)}`,
  );
  console.log('PASS [invalid_wasm_diagnostic]: reported CompileError');
}

function runRetryViaRootTests() {
  const pathBytes = Buffer.from('etc/hosts', 'utf8');

  // Normal case: writes at scratch 32, preserves [16..20), restores [32..32+len).
  {
    const memory = new WebAssembly.Memory({ initial: 1 });
    const view = new Uint8Array(memory.buffer);
    for (let i = 0; i < 64; i++) view[i] = i + 1;
    const origAvoid = view.slice(16, 20);
    const origScratch = view.slice(32, 32 + pathBytes.length);
    const res = retryViaRoot(memory, pathBytes, 16, 20, (ptr, len) => {
      assert.equal(ptr, 32);
      assert.equal(len, pathBytes.length);
      assert.deepEqual(Buffer.from(view.slice(ptr, ptr + len)), pathBytes);
      return 123;
    });
    assert.equal(res, 123);
    assert.deepEqual(view.slice(16, 20), origAvoid);
    assert.deepEqual(view.slice(32, 32 + pathBytes.length), origScratch);
  }

  // End-of-memory fallback: [65532..65536) cannot fit scratch after avoidEnd, uses [32..32+len).
  {
    const memory = new WebAssembly.Memory({ initial: 1 });
    const view = new Uint8Array(memory.buffer);
    for (let i = 32; i < 64; i++) view[i] = 0xa5;
    const origScratch = view.slice(32, 32 + pathBytes.length);
    const res = retryViaRoot(memory, pathBytes, 65532, 65536, (ptr, len) => {
      assert.equal(ptr, 32);
      assert.equal(len, pathBytes.length);
      assert.deepEqual(Buffer.from(view.slice(ptr, ptr + len)), pathBytes);
      new DataView(memory.buffer).setUint32(65532, 0x12345678, true);
      return 0;
    });
    assert.equal(res, 0);
    assert.equal(new DataView(memory.buffer).getUint32(65532, true), 0x12345678);
    assert.deepEqual(view.slice(32, 32 + pathBytes.length), origScratch);
  }

  // Unsatisfiable case: neither [avoidEnd, mem.length) nor [32, avoidStart) fits.
  {
    const memory = new WebAssembly.Memory({ initial: 1 });
    const view = new Uint8Array(memory.buffer);
    view.fill(0x5a);
    let called = false;
    const res = retryViaRoot(memory, Buffer.from('0123456789', 'utf8'), 36, 65530, () => {
      called = true;
      return 0;
    });
    assert.equal(res, null);
    assert.equal(called, false);
    assert.ok(view.every((b) => b === 0x5a));
  }

  console.log('PASS [retry_via_root]: normal, fallback, and unsatisfiable cases');
}

function runWrappedWasiTests() {
  const workDir = path.join(tmpDir, 'wrapped-wasi');
  fs.mkdirSync(path.join(workDir, 'existing-dir'), { recursive: true });
  fs.writeFileSync(path.join(workDir, 'existing.txt'), 'ok');
  fs.symlinkSync(path.join(workDir, 'no-such-target'), path.join(workDir, 'dangling-link'));

  const prevCwd = process.cwd();
  process.chdir(workDir);
  try {
    const memory = new WebAssembly.Memory({ initial: 1 });
    const memView = new Uint8Array(memory.buffer);
    const writePath = (str, offset = 64) => {
      const buf = Buffer.from(str, 'utf8');
      memView.set(buf, offset);
      return { ptr: offset, len: buf.length };
    };
    const makeHarness = (firstErr) => {
      const calls = [];
      const preopens = { 3: Buffer.from('./\0', 'utf8'), 4: Buffer.from('/\0', 'utf8') };
      const baseWasi = {
        fd_prestat_dir_name(fd, ptr, len) {
          const name = preopens[fd];
          if (!name) return 8;
          memView.set(name.subarray(0, len), ptr);
          return 0;
        },
        path_open(dirfd, dirflags, ptr, len, oflags, rb, ri, fdflags, openedFdPtr) {
          const p = Buffer.from(memory.buffer, ptr, len).toString('utf8');
          calls.push({ op: 'path_open', dirfd, p, dirflags, oflags });
          if (calls.length === 1) return firstErr;
          new DataView(memory.buffer).setUint32(openedFdPtr, 7, true);
          return 0;
        },
        path_unlink_file(dirfd, ptr, len) {
          const p = Buffer.from(memory.buffer, ptr, len).toString('utf8');
          calls.push({ op: 'path_unlink_file', dirfd, p });
          return calls.length === 1 ? firstErr : 0;
        },
        path_create_directory(dirfd, ptr, len) {
          const p = Buffer.from(memory.buffer, ptr, len).toString('utf8');
          calls.push({ op: 'path_create_directory', dirfd, p });
          return calls.length === 1 ? firstErr : 0;
        },
      };
      const wrapped = createWrappedWasi(baseWasi, () => memory);
      assert.equal(wrapped.fd_prestat_dir_name(3, 28, 3), 0);
      assert.equal(wrapped.fd_prestat_dir_name(4, 28, 2), 0);
      return { wrapped, calls };
    };

    // path_open: ENOENT on missing.txt does not retry.
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('missing.txt');
      assert.equal(wrapped.path_open(3, 1, ptr, len, 0, 0n, 0n, 0, 16), 44);
      assert.equal(calls.length, 1);
    }

    // path_open: ENOTCAPABLE on missing.txt retries unconditionally via rootFd.
    {
      const { wrapped, calls } = makeHarness(76);
      const { ptr, len } = writePath('missing.txt');
      assert.equal(wrapped.path_open(3, 1, ptr, len, 0, 0n, 0n, 0, 16), 0);
      assert.equal(calls.length, 2);
      assert.equal(calls[1].dirfd, 4);
    }

    // path_open: ENOENT on existing.txt retries via rootFd.
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('existing.txt');
      assert.equal(wrapped.path_open(3, 1, ptr, len, 0, 0n, 0n, 0, 16), 0);
      assert.equal(calls.length, 2);
      assert.equal(calls[1].dirfd, 4);
    }

    // path_open: ENOENT on embedded-NUL path does not throw and does not retry.
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('bad\0path');
      assert.equal(wrapped.path_open(3, 1, ptr, len, 0, 0n, 0n, 0, 16), 44);
      assert.equal(calls.length, 1);
    }

    // path_unlink_file: ENOENT on dangling symlink retries (lstatSync); missing.txt does not.
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('dangling-link');
      assert.equal(wrapped.path_unlink_file(3, ptr, len), 0);
      assert.equal(calls.length, 2);
      assert.equal(calls[1].dirfd, 4);
    }
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('missing.txt');
      assert.equal(wrapped.path_unlink_file(3, ptr, len), 44);
      assert.equal(calls.length, 1);
    }

    // path_create_directory: ENOENT retries when parent exists, skips when parent is missing.
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('existing-dir/newsub');
      assert.equal(wrapped.path_create_directory(3, ptr, len), 0);
      assert.equal(calls.length, 2);
      assert.equal(calls[1].dirfd, 4);
    }
    {
      const { wrapped, calls } = makeHarness(44);
      const { ptr, len } = writePath('missing-dir/newsub');
      assert.equal(wrapped.path_create_directory(3, ptr, len), 44);
      assert.equal(calls.length, 1);
    }

    console.log('PASS [wrapped_wasi]: preopen matching, ENOENT/ENOTCAPABLE, NUL, lstat, and mkdir parent checks');
  } finally {
    process.chdir(prevCwd);
  }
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
  await runTrapCase('trap_4gib_make_bytes');
  await runTrapCase('trap_oob_write_bytes');
  await runTrapCase('trap_oob_bytes_ref');
  await runPanicNewlineCase('panic_nl', 'boom\n');
  await runMockPreopenCase({
    label: 'preopen_nul_root_single',
    wasmName: 'open_root',
    preopens: { 3: Buffer.from('.\0', 'utf8'), 4: Buffer.from('/\0', 'utf8') },
    expectedDirFd: 4,
    expectedPath: '.',
  });
  await runMockPreopenCase({
    label: 'preopen_slash_cwd_root_multi',
    wasmName: 'open_root_multi',
    preopens: { 3: Buffer.from('./', 'utf8'), 4: Buffer.from('/', 'utf8') },
    expectedDirFd: 4,
    expectedPath: '.',
  });
  await runMockPreopenCase({
    label: 'preopen_nul_cwd_relative',
    wasmName: 'fs_open',
    preopens: { 3: Buffer.from('.\0', 'utf8'), 4: Buffer.from('/\0', 'utf8') },
    expectedDirFd: 3,
    expectedPath: 'input.txt',
  });
  await runMockPreopenCase({
    label: 'preopen_dot_slash_cwd_relative',
    wasmName: 'fs_open',
    preopens: { 3: Buffer.from('./', 'utf8'), 4: Buffer.from('/\0', 'utf8') },
    expectedDirFd: 3,
    expectedPath: 'input.txt',
  });
  await runMockPreopenCase({
    label: 'preopen_dot_slash_nul_cwd',
    wasmName: 'fs_open',
    preopens: { 3: Buffer.from('./\0', 'utf8'), 4: Buffer.from('/\0', 'utf8') },
    expectedDirFd: 3,
    expectedPath: 'input.txt',
  });
  await runMockPreopenCase({
    label: 'preopen_skips_similar_names_cwd',
    wasmName: 'fs_open',
    preopens: {
      3: Buffer.from('..', 'utf8'),
      4: Buffer.from('./x', 'utf8'),
      5: Buffer.from('.\0a', 'utf8'),
      6: Buffer.from('/a', 'utf8'),
      7: Buffer.from('./\0', 'utf8'),
      8: Buffer.from('/\0', 'utf8'),
    },
    expectedDirFd: 7,
    expectedPath: 'input.txt',
  });
  await runMockPreopenCase({
    label: 'preopen_skips_similar_names_root',
    wasmName: 'open_root',
    preopens: {
      3: Buffer.from('..', 'utf8'),
      4: Buffer.from('./x', 'utf8'),
      5: Buffer.from('.\0a', 'utf8'),
      6: Buffer.from('/a', 'utf8'),
      7: Buffer.from('./\0', 'utf8'),
      8: Buffer.from('/\0', 'utf8'),
    },
    expectedDirFd: 8,
    expectedPath: '.',
  });
  runInvalidWasmDiagnosticTest();
  runRetryViaRootTests();
  runWrappedWasiTests();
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
  runWasiCase({ name: 'variant5_br_table', expectedExit: 0 });
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
