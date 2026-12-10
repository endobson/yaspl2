import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';

import {
  EXAMPLES,
  compileAndRun,
  compileWithCompiler,
  decodeResponse,
  encodeRequest,
  initApp,
} from '../web/app.js';
import { WasiExit, runWasi } from '../web/wasi.js';

const compilerWasmPath = process.argv[2];
const workspaceRoot = process.argv[3];

if (!compilerWasmPath || !workspaceRoot) {
  throw new Error('Usage: web-runtime-test.mjs <compiler-wasm.wasm> <workspace-root>');
}

const STDLIB_PATHS = [
  'libraries/data/maybe.yaspl',
  'libraries/data/ordering.yaspl',
  'libraries/data/tuples.yaspl',
  'libraries/data/either.yaspl',
  'libraries/data/lifted-primitives.yaspl',
  'libraries/data/list.yaspl',
  'libraries/data/numbers.yaspl',
  'libraries/data/bytes.yaspl',
  'libraries/data/source-location.yaspl',
  'libraries/panic.yaspl',
  'libraries/io.yaspl',
  'libraries/data/join-list.yaspl',
];

const stdlibLibs = STDLIB_PATHS.map((relPath) => ({
  name: relPath,
  source: fs.readFileSync(path.join(workspaceRoot, relPath), 'utf8'),
}));

const compilerWasmBytes = fs.readFileSync(compilerWasmPath);
assert.ok(WebAssembly.validate(compilerWasmBytes), 'compiler-wasm.wasm must validate');
const compilerModule = await WebAssembly.compile(compilerWasmBytes);

// 1. Compile and run all 5 EXAMPLES
const expectedOutputs = {
  hello: 'Hello from Yaspl in WebAssembly!\n',
  'math-demo': '10! = 3628800\nfib(15) = 610\n',
  'expr-eval': '6 + 7 * 5 = 41\n',
  'list-bytes-demo': 'count = 4\nsum(doubled) = 200\n',
  echo: 'Echo (26 bytes):\nHello, Yaspl WASI!\nLine 2\n',
};

assert.equal(EXAMPLES.length, 5, 'Expected 5 examples in EXAMPLES');

for (const ex of EXAMPLES) {
  const res = await compileAndRun(compilerModule, stdlibLibs, ex.source, {
    stdin: ex.defaultStdin || '',
  });
  assert.equal(res.ok, true, `Example ${ex.id} failed to compile: ${res.error}`);
  assert.equal(res.compiled, true);
  assert.equal(res.trapError, null, `Example ${ex.id} trapped: ${res.trapError}`);
  assert.equal(res.exitCode, 0, `Example ${ex.id} exited ${res.exitCode}`);
  assert.equal(res.stdout, expectedOutputs[ex.id], `Unexpected stdout for ${ex.id}`);
  assert.ok(res.moduleName.length > 0, `Missing moduleName for ${ex.id}`);
  assert.ok(res.imports.length > 0, `Missing imports for ${ex.id}`);
  assert.ok(res.exports.includes('main'), `Missing main in exports for ${ex.id}`);
  assert.ok(res.ir.length > 0, `Missing ir for ${ex.id}`);
  assert.ok(res.wasm.length > 0, `Empty wasm for ${ex.id}`);
  assert.ok(WebAssembly.validate(res.wasm), `Invalid wasm for ${ex.id}`);
  assert.ok(res.compileMs >= 0 && res.runMs >= 0);
  console.log(`PASS Example: ${ex.id} (${res.wasm.length} bytes)`);
}

// 2. Invalid Yaspl modules (syntax error & type error)
{
  const syntaxErrSrc = '#:module (bad-syntax\n';
  const res = await compileAndRun(compilerModule, stdlibLibs, syntaxErrSrc);
  assert.equal(res.ok, false);
  assert.equal(res.compiled, false);
  assert.equal(res.exitCode, null);
  assert.ok(res.error.length > 0, 'Expected non-empty syntax error');
  assert.equal(res.wasm.length, 0, 'Expected empty wasm on syntax error');
  console.log('PASS Invalid syntax module');
}

{
  const typeErrSrc = `#:module (bad-type)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  #"not-an-int")
`;
  const res = await compileWithCompiler(compilerModule, stdlibLibs, typeErrSrc);
  assert.equal(res.ok, false);
  assert.equal(res.moduleName, '(bad-type)');
  assert.ok(res.imports.includes('(prim)'));
  assert.ok(res.exports.includes('main'));
  assert.ok(res.error.length > 0, 'Expected non-empty type error');
  assert.equal(res.wasm.length, 0, 'Expected empty wasm on type error');
  console.log('PASS Invalid typecheck module with metadata preserved');
}

// 3. Large stdin/stdout + memory.grow + multi-chunk fd_read/fd_write via echo example
{
  const echoEx = EXAMPLES.find((e) => e.id === 'echo');
  const bigPayload = 'Yaspl-WASI-Chunk-0123456789ABCDEF\n'.repeat(4500); // ~153 KB (> 2 Wasm pages)
  const res = await compileAndRun(compilerModule, stdlibLibs, echoEx.source, {
    stdin: bigPayload,
  });
  assert.equal(res.ok, true);
  assert.equal(res.exitCode, 0);
  const expectedPrefix = `Echo (${Buffer.byteLength(bigPayload, 'utf8')} bytes):\n`;
  assert.equal(res.stdout, expectedPrefix + bigPayload);
  console.log(`PASS Large multi-chunk I/O + memory.grow (${bigPayload.length} bytes)`);
}

// 4. Runtime trap / panic captures stderr and surfaces trapError
{
  const panicSrc = `#:module (panic-test)
#:import {
  (panic)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (panic/int #"boom-from-yaspl"))
`;
  const res = await compileAndRun(compilerModule, stdlibLibs, panicSrc);
  assert.equal(res.ok, true);
  assert.equal(res.compiled, true);
  assert.equal(res.exitCode, null);
  assert.ok(res.trapError && res.trapError.includes('boom-from-yaspl'), `Expected panic msg in trapError: ${res.trapError}`);
  assert.ok(res.stderr.includes('boom-from-yaspl'), `Expected panic msg in stderr: ${res.stderr}`);
  console.log('PASS Runtime panic/trap surfaces stderr');
}

// 5. WASI args_get / args_sizes_get & WasiExit unit check
{
  const argsSrc = `#:module (args-test)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-all-bytes args stdout)
    7))
`;
  const res = await compileAndRun(compilerModule, stdlibLibs, argsSrc, {
    args: ['prog', 'arg1', 'utf8-λ'],
  });
  assert.equal(res.ok, true);
  assert.equal(res.exitCode, 7);
  assert.equal(res.stdout, 'prog\0arg1\0utf8-λ\0');
  const exitErr = new WasiExit(-1);
  assert.equal(exitErr.code, 4294967295);
  console.log('PASS WASI args_get & WasiExit');
}

// 6. Direct WASI edge cases: fd_close EBADF, fd_write EBADF, fd_read EBADF, multi-iovec, memory.grow
{
  const uleb = (n) => {
    const out = [];
    let v = n >>> 0;
    do {
      let b = v & 0x7f;
      v >>>= 7;
      if (v !== 0) b |= 0x80;
      out.push(b);
    } while (v !== 0);
    return out;
  };
  const section = (id, payload) => [id, ...uleb(payload.length), ...payload];
  const str = (s) => {
    const b = Buffer.from(s, 'utf8');
    return [...uleb(b.length), ...b];
  };

  const typeSec = section(1, [
    0x05,
    0x60, 0x04, 0x7f, 0x7f, 0x7f, 0x7f, 0x01, 0x7f, // 0: fd_write/fd_read
    0x60, 0x01, 0x7f, 0x00,                         // 1: proc_exit
    0x60, 0x02, 0x7f, 0x7f, 0x01, 0x7f,             // 2: args_sizes_get/args_get
    0x60, 0x01, 0x7f, 0x01, 0x7f,                   // 3: fd_close
    0x60, 0x00, 0x00,                               // 4: _start
  ]);
  const importSec = section(2, [
    0x06,
    ...str('wasi_snapshot_preview1'), ...str('fd_write'), 0x00, 0x00,
    ...str('wasi_snapshot_preview1'), ...str('fd_read'), 0x00, 0x00,
    ...str('wasi_snapshot_preview1'), ...str('proc_exit'), 0x00, 0x01,
    ...str('wasi_snapshot_preview1'), ...str('args_sizes_get'), 0x00, 0x02,
    ...str('wasi_snapshot_preview1'), ...str('args_get'), 0x00, 0x02,
    ...str('wasi_snapshot_preview1'), ...str('fd_close'), 0x00, 0x03,
  ]);
  const funcSec = section(3, [0x01, 0x04]);
  const memSec = section(5, [0x01, 0x00, 0x01]);
  const exportSec = section(7, [
    0x02,
    ...str('memory'), 0x02, 0x00,
    ...str('_start'), 0x00, 0x06,
  ]);
  const body = [
    0x00, // 0 locals
    // memory.grow(2); drop
    0x41, 0x02, 0x40, 0x00, 0x1a,
    // if fd_close(99) != 8 -> unreachable
    0x41, 0xe3, 0x00, 0x10, 0x05, 0x41, 0x08, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // if fd_write(0, 0, 0, 0) != 8 -> unreachable
    0x41, 0x00, 0x41, 0x00, 0x41, 0x00, 0x41, 0x00, 0x10, 0x00, 0x41, 0x08, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // if fd_read(1, 0, 0, 0) != 8 -> unreachable
    0x41, 0x01, 0x41, 0x00, 0x41, 0x00, 0x41, 0x00, 0x10, 0x01, 0x41, 0x08, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // Setup 2 iovecs at addr 65536 (in newly grown page!):
    // iovec0: ptr=65600, len=3; iovec1: ptr=65700, len=4
    0x41, 0x80, 0x80, 0x04, 0x41, 0xc0, 0x80, 0x04, 0x36, 0x02, 0x00,
    0x41, 0x84, 0x80, 0x04, 0x41, 0x03, 0x36, 0x02, 0x00,
    0x41, 0x88, 0x80, 0x04, 0x41, 0xa4, 0x81, 0x04, 0x36, 0x02, 0x00,
    0x41, 0x8c, 0x80, 0x04, 0x41, 0x04, 0x36, 0x02, 0x00,
    // fd_read(0, 65536, 2, 65552); drop
    0x41, 0x00, 0x41, 0x80, 0x80, 0x04, 0x41, 0x02, 0x41, 0x90, 0x80, 0x04, 0x10, 0x01, 0x1a,
    // fd_write(1, 65536, 2, 65556); drop
    0x41, 0x01, 0x41, 0x80, 0x80, 0x04, 0x41, 0x02, 0x41, 0x94, 0x80, 0x04, 0x10, 0x00, 0x1a,
    // if fd_close(1) != 0 -> unreachable
    0x41, 0x01, 0x10, 0x05, 0x41, 0x00, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // if fd_close(1) != 8 (EBADF on already closed fd) -> unreachable
    0x41, 0x01, 0x10, 0x05, 0x41, 0x08, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // if fd_write(1, 65536, 2, 65556) != 8 (EBADF after close) -> unreachable
    0x41, 0x01, 0x41, 0x80, 0x80, 0x04, 0x41, 0x02, 0x41, 0x94, 0x80, 0x04, 0x10, 0x00, 0x41, 0x08, 0x47, 0x04, 0x40, 0x00, 0x0b,
    // proc_exit(0)
    0x41, 0x00, 0x10, 0x02,
    0x0b,
  ];
  const codeSec = section(10, [0x01, ...uleb(body.length), ...body]);
  const wasmBytes = new Uint8Array([
    0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
    ...typeSec,
    ...importSec,
    ...funcSec,
    ...memSec,
    ...exportSec,
    ...codeSec,
  ]);
  const res = await runWasi(wasmBytes, { stdin: new TextEncoder().encode('abcdefg') });
  assert.equal(res.exitCode, 0);
  assert.equal(new TextDecoder().decode(res.stdout), 'abcdefg');
  console.log('PASS Multi-iovec + EBADF + memory.grow WASI edge cases');
}

// 7. Protocol framing validation
{
  const reqWithPath = encodeRequest([{ path: 'a.yaspl', source: 'src' }], 'user');
  const reqWithName = encodeRequest([{ name: 'a.yaspl', source: 'src' }], 'user');
  assert.deepEqual(reqWithPath, reqWithName);
  assert.throws(() => decodeResponse(new Uint8Array(0)), /empty/);
  assert.throws(() => decodeResponse(new Uint8Array([2])), /invalid ok byte/);
  assert.throws(() => decodeResponse(new Uint8Array([1, 0, 0])), /truncated/);
  // ArrayBuffer, DataView, truncated payload bytes, trailing bytes
  const emptyValidResp = new Uint8Array([
    1,
    0, 0, 0, 0,
    0, 0, 0, 0,
    0, 0, 0, 0,
    0, 0, 0, 0,
    0, 0, 0, 0,
    0, 0, 0, 0,
  ]);
  assert.equal(decodeResponse(emptyValidResp.buffer).ok, true);
  assert.equal(decodeResponse(new DataView(emptyValidResp.buffer)).ok, true);
  assert.throws(() => decodeResponse(new Uint8Array([1, 0, 0, 0, 10, 65])), /truncated bytes/);
  assert.throws(
    () => decodeResponse(new Uint8Array([...emptyValidResp, 0x42])),
    /trailing bytes/,
  );
  console.log('PASS Protocol framing validation');
}

// Helper to build minimal raw Wasm modules for WASI unit tests
function buildWasiTestWasm({
  body,
  hasMemory = true,
  hasStart = true,
  imports = [
    ['fd_write', 0],
    ['fd_read', 0],
    ['proc_exit', 1],
    ['args_sizes_get', 2],
    ['args_get', 2],
    ['fd_close', 3],
  ],
}) {
  const uleb = (n) => {
    const out = [];
    let v = n >>> 0;
    do {
      let b = v & 0x7f;
      v >>>= 7;
      if (v !== 0) b |= 0x80;
      out.push(b);
    } while (v !== 0);
    return out;
  };
  const section = (id, payload) => [id, ...uleb(payload.length), ...payload];
  const str = (s) => {
    const b = Buffer.from(s, 'utf8');
    return [...uleb(b.length), ...b];
  };
  const typeSec = section(1, [
    0x05,
    0x60, 0x04, 0x7f, 0x7f, 0x7f, 0x7f, 0x01, 0x7f,
    0x60, 0x01, 0x7f, 0x00,
    0x60, 0x02, 0x7f, 0x7f, 0x01, 0x7f,
    0x60, 0x01, 0x7f, 0x01, 0x7f,
    0x60, 0x00, 0x00,
  ]);
  const importEntries = imports.flatMap(([name, typeIdx]) => [
    ...str('wasi_snapshot_preview1'), ...str(name), 0x00, typeIdx,
  ]);
  const importSec = imports.length > 0 ? section(2, [imports.length, ...importEntries]) : [];
  const funcSec = section(3, [0x01, 0x04]);
  const memSec = hasMemory ? section(5, [0x01, 0x00, 0x01]) : [];
  const exportsList = [];
  if (hasMemory) exportsList.push([...str('memory'), 0x02, 0x00]);
  if (hasStart) exportsList.push([...str('_start'), 0x00, imports.length]);
  const exportSec = section(7, [exportsList.length, ...exportsList.flat()]);
  const codeSec = section(10, [0x01, ...uleb(body.length), ...body]);
  return new Uint8Array([
    0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
    ...typeSec,
    ...importSec,
    ...funcSec,
    ...memSec,
    ...exportSec,
    ...codeSec,
  ]);
}

// 8. WASI fd_write out-of-bounds iovec (WASI_EFAULT = 21) & fd_read/fd_close/split-UTF8/missing-exports
{
  const i32Const = (n) => {
    const out = [0x41];
    let v = n | 0;
    let more = true;
    while (more) {
      let b = v & 0x7f;
      v >>= 7;
      if ((v === 0 && (b & 0x40) === 0) || (v === -1 && (b & 0x40) !== 0)) {
        more = false;
      } else {
        b |= 0x80;
      }
      out.push(b);
    }
    return out;
  };

  // 8a: Out-of-bounds fd_write(1, iov, 1, nwrittenPtr) with ptr = 65534, len = 10 -> WASI_EFAULT (21)
  const oobWasm = buildWasiTestWasm({
    body: [
      0x00,
      // iov[0] at 100: ptr=65534, len=10
      ...i32Const(100), ...i32Const(65534), 0x36, 0x02, 0x00,
      ...i32Const(104), ...i32Const(10), 0x36, 0x02, 0x00,
      // if fd_write(1, 100, 1, 200) != 21 -> unreachable
      ...i32Const(1), ...i32Const(100), ...i32Const(1), ...i32Const(200), 0x10, 0x00,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // proc_exit(0)
      ...i32Const(0), 0x10, 0x02,
      0x0b,
    ],
  });
  const oobRes = await runWasi(oobWasm);
  assert.equal(oobRes.exitCode, 0);
  assert.equal(oobRes.stdout.length, 0, 'OOB fd_write must not push partial bytes to stdout');

  // 8b: fd_read partial multi-iovec, zero-length iovec, EOF nread=0, fd_close(0) -> EBADF
  // and fd_write(2, ...) split UTF-8 🚀 ([0xF0,0x9F] + [0x9A,0x80]) with onStderr/onStdout
  const multiIovecWasm = buildWasiTestWasm({
    body: [
      0x00,
      // iov[0] at 100: ptr=200, len=0
      ...i32Const(100), ...i32Const(200), 0x36, 0x02, 0x00,
      ...i32Const(104), ...i32Const(0), 0x36, 0x02, 0x00,
      // iov[1] at 108: ptr=300, len=4
      ...i32Const(108), ...i32Const(300), 0x36, 0x02, 0x00,
      ...i32Const(112), ...i32Const(4), 0x36, 0x02, 0x00,
      // iov[2] at 116: ptr=310, len=4
      ...i32Const(116), ...i32Const(310), 0x36, 0x02, 0x00,
      ...i32Const(120), ...i32Const(4), 0x36, 0x02, 0x00,
      // fd_read(0, 100, 3, 400); assert nread at 400 == 6
      ...i32Const(0), ...i32Const(100), ...i32Const(3), ...i32Const(400), 0x10, 0x01, 0x1a,
      ...i32Const(400), 0x28, 0x02, 0x00, ...i32Const(6), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // Second fd_read(0, 100, 3, 400) at EOF; assert nread at 400 == 0
      ...i32Const(0), ...i32Const(100), ...i32Const(3), ...i32Const(400), 0x10, 0x01, 0x1a,
      ...i32Const(400), 0x28, 0x02, 0x00, ...i32Const(0), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // fd_close(0) == 0, then fd_read(0, ...) == 8
      ...i32Const(0), 0x10, 0x05, ...i32Const(0), 0x47, 0x04, 0x40, 0x00, 0x0b,
      ...i32Const(0), ...i32Const(100), ...i32Const(1), ...i32Const(400), 0x10, 0x01,
      ...i32Const(8), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // Write read bytes to stdout: iov[1] (4 bytes) + iov[2] (2 bytes)
      ...i32Const(120), ...i32Const(2), 0x36, 0x02, 0x00,
      ...i32Const(1), ...i32Const(108), ...i32Const(2), ...i32Const(404), 0x10, 0x00, 0x1a,
      // Split 🚀 (F0 9F 9A 80) across two iovecs at 500..502 and 510..512 -> stderr
      ...i32Const(500), ...i32Const(0x9ff0), 0x3b, 0x01, 0x00, // i32.store16
      ...i32Const(510), ...i32Const(0x809a), 0x3b, 0x01, 0x00, // i32.store16
      ...i32Const(600), ...i32Const(500), 0x36, 0x02, 0x00,
      ...i32Const(604), ...i32Const(2), 0x36, 0x02, 0x00,
      ...i32Const(608), ...i32Const(510), 0x36, 0x02, 0x00,
      ...i32Const(612), ...i32Const(2), 0x36, 0x02, 0x00,
      ...i32Const(2), ...i32Const(600), ...i32Const(2), ...i32Const(408), 0x10, 0x00, 0x1a,
      ...i32Const(0), 0x10, 0x02,
      0x0b,
    ],
  });
  const streamedStdout = [];
  const streamedStderr = [];
  const multiRes = await runWasi(multiIovecWasm, {
    stdin: new TextEncoder().encode('abcdef').buffer, // ArrayBuffer stdin + empty args
    args: [],
    onStdout: (chunk) => streamedStdout.push(...chunk),
    onStderr: (chunk) => streamedStderr.push(...chunk),
  });
  assert.equal(multiRes.exitCode, 0);
  assert.equal(new TextDecoder().decode(multiRes.stdout), 'abcdef');
  assert.equal(new TextDecoder().decode(multiRes.stderr), '🚀');
  assert.equal(new TextDecoder().decode(new Uint8Array(streamedStdout)), 'abcdef');
  assert.equal(new TextDecoder().decode(new Uint8Array(streamedStderr)), '🚀');

  // 8c: Missing memory export / missing _start export
  const noMemWasm = buildWasiTestWasm({ body: [0x00, 0x0b], hasMemory: false, imports: [] });
  await assert.rejects(() => runWasi(noMemWasm), /does not export memory/);

  const noStartWasm = buildWasiTestWasm({ body: [0x00, 0x0b], hasStart: false, imports: [] });
  await assert.rejects(() => runWasi(noStartWasm), /does not export _start/);

  // 8d: args_sizes_get / args_get OOB -> WASI_EFAULT (21), including empty string at mem.length
  const argsOobWasm = buildWasiTestWasm({
    body: [
      0x00,
      // args_sizes_get(65534, 100) == 21
      ...i32Const(65534), ...i32Const(100), 0x10, 0x03,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // args_sizes_get(100, 65534) == 21
      ...i32Const(100), ...i32Const(65534), 0x10, 0x03,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // args_get(65534, 100) == 21
      ...i32Const(65534), ...i32Const(100), 0x10, 0x04,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // args_get(100, 65535) == 21 (totalArgBufSize=2, so 65535+2 > 65536)
      ...i32Const(100), ...i32Const(65535), 0x10, 0x04,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      ...i32Const(0), 0x10, 0x02,
      0x0b,
    ],
  });
  const argsOobRes = await runWasi(argsOobWasm, { args: ['a'] });
  assert.equal(argsOobRes.exitCode, 0);

  const emptyArgAtEndWasm = buildWasiTestWasm({
    body: [
      0x00,
      // args_get(100, 65536) == 21 for args: ['']
      ...i32Const(100), ...i32Const(65536), 0x10, 0x04,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      ...i32Const(0), 0x10, 0x02,
      0x0b,
    ],
  });
  const emptyArgRes = await runWasi(emptyArgAtEndWasm, { args: [''] });
  assert.equal(emptyArgRes.exitCode, 0);

  // 8e: fd_write / fd_read OOB iovsPtr, nwrittenPtr, nreadPtr, -1 (0xFFFFFFFF), and multi-iovec fd_read atomicity
  const fdOobAndAtomicWasm = buildWasiTestWasm({
    body: [
      0x00,
      // Valid iov[0] at 100: ptr=300, len=4
      ...i32Const(100), ...i32Const(300), 0x36, 0x02, 0x00,
      ...i32Const(104), ...i32Const(4), 0x36, 0x02, 0x00,
      // fd_write(1, 65536, 1, 200) == 21 (iovsPtr OOB)
      ...i32Const(1), ...i32Const(65536), ...i32Const(1), ...i32Const(200), 0x10, 0x00,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // fd_write(1, 100, 1, 65534) == 21 (nwrittenPtr OOB)
      ...i32Const(1), ...i32Const(100), ...i32Const(1), ...i32Const(65534), 0x10, 0x00,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // fd_write(1, -1, 1, 200) == 21 (0xFFFFFFFF)
      ...i32Const(1), ...i32Const(-1), ...i32Const(1), ...i32Const(200), 0x10, 0x00,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // fd_read(0, 100, 1, 65534) == 21 (nreadPtr OOB)
      ...i32Const(0), ...i32Const(100), ...i32Const(1), ...i32Const(65534), 0x10, 0x01,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // iov[1] at 108: ptr=65534, len=4 (OOB)
      ...i32Const(108), ...i32Const(65534), 0x36, 0x02, 0x00,
      ...i32Const(112), ...i32Const(4), 0x36, 0x02, 0x00,
      // fd_read(0, 100, 2, 400) == 21 (must NOT mutate mem[300] or stdinOffset)
      ...i32Const(0), ...i32Const(100), ...i32Const(2), ...i32Const(400), 0x10, 0x01,
      ...i32Const(21), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // Assert mem[300] == 0
      ...i32Const(300), 0x28, 0x02, 0x00, ...i32Const(0), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // Fix iov[1] at 108: ptr=310, len=4, then fd_read(0, 100, 2, 400) == 0, nread == 6
      ...i32Const(108), ...i32Const(310), 0x36, 0x02, 0x00,
      ...i32Const(0), ...i32Const(100), ...i32Const(2), ...i32Const(400), 0x10, 0x01,
      ...i32Const(0), 0x47, 0x04, 0x40, 0x00, 0x0b,
      ...i32Const(400), 0x28, 0x02, 0x00, ...i32Const(6), 0x47, 0x04, 0x40, 0x00, 0x0b,
      // Write iov[0] (4 bytes) + iov[1] (2 bytes) to stdout
      ...i32Const(112), ...i32Const(2), 0x36, 0x02, 0x00,
      ...i32Const(1), ...i32Const(100), ...i32Const(2), ...i32Const(404), 0x10, 0x00, 0x1a,
      ...i32Const(0), 0x10, 0x02,
      0x0b,
    ],
  });
  const fdAtomicRes = await runWasi(fdOobAndAtomicWasm, {
    stdin: new TextEncoder().encode('abcdef'),
  });
  assert.equal(fdAtomicRes.exitCode, 0);
  assert.equal(new TextDecoder().decode(fdAtomicRes.stdout), 'abcdef');

  console.log('PASS WASI OOB EFAULT, fd_read/fd_close, split UTF-8, missing exports');
}

// 9. app.js compileWithCompiler / compileAndRun trap & non-zero exit & binary stdin
{
  const exit2Wasm = buildWasiTestWasm({
    body: [0x00, 0x41, 0x02, 0x10, 0x02, 0x0b],
  });
  await assert.rejects(
    () => compileWithCompiler(exit2Wasm, [], '#:module (a)\n'),
    /Compiler exited with code 2/,
  );

  const trapWasm = buildWasiTestWasm({
    body: [0x00, 0x00, 0x0b], // unreachable
  });
  await assert.rejects(
    () => compileAndRun(trapWasm, [], '#:module (a)\n'),
    (err) => err.name === 'WasiTrapError',
  );

  // Binary (non-UTF-8) Uint8Array stdin passed through compileAndRun
  const echoEx = EXAMPLES.find((e) => e.id === 'echo');
  const binStdin = new Uint8Array([0x00, 0xff, 0x80, 0x01]);
  const binRes = await compileAndRun(compilerModule, stdlibLibs, echoEx.source, {
    stdin: binStdin,
  });
  assert.equal(binRes.ok, true);
  assert.equal(binRes.exitCode, 0);
  const expectedPrefix = new TextEncoder().encode('Echo (4 bytes):\n');
  assert.deepEqual(
    binRes.stdoutBytes,
    new Uint8Array([...expectedPrefix, ...binStdin]),
  );

  // Explicit { stdin: null } must pass 0 bytes rather than coercing to "null"
  const nullStdinRes = await compileAndRun(compilerModule, stdlibLibs, echoEx.source, {
    stdin: null,
  });
  assert.equal(nullStdinRes.ok, true);
  assert.equal(nullStdinRes.exitCode, 0);
  assert.equal(nullStdinRes.stdout, 'Echo (0 bytes):\n');
  console.log('PASS compileWithCompiler/compileAndRun trap, non-zero exit, binary/null stdin');
}

// 10. Mocked-DOM initApp() UI workflow, tab switching, stale state, single-fetch, XSS
{
  function createMockElement(id = '') {
    const listeners = new Map();
    const classSet = new Set();
    const el = {
      id,
      value: '',
      textContent: '',
      hidden: false,
      disabled: false,
      selectionStart: 0,
      selectionEnd: 0,
      dataset: {},
      attributes: {},
      children: [],
      classList: {
        toggle(cls, force) {
          if (force === undefined) {
            if (classSet.has(cls)) classSet.delete(cls);
            else classSet.add(cls);
          } else if (force) {
            classSet.add(cls);
          } else {
            classSet.delete(cls);
          }
        },
        contains(cls) {
          return classSet.has(cls);
        },
      },
      setAttribute(k, v) {
        this.attributes[k] = String(v);
      },
      appendChild(child) {
        this.children.push(child);
        if (this.children.length === 1 && !this.value) {
          this.value = child.value;
        }
        return child;
      },
      addEventListener(type, fn) {
        if (!listeners.has(type)) listeners.set(type, []);
        listeners.get(type).push(fn);
      },
      async dispatch(type, event = {}) {
        const fns = listeners.get(type) || [];
        for (const fn of fns) {
          await fn(event);
        }
      },
    };
    return el;
  }

  function createMockDom() {
    const elements = new Map();
    for (const id of [
      'status-badge',
      'example-select',
      'source-input',
      'stdin-input',
      'run-btn',
      'compile-btn',
      'tab-output',
      'tab-analysis',
      'panel-output',
      'panel-analysis',
      'exit-badge',
      'compile-error-section',
      'compile-error',
      'stdout-output',
      'stderr-section',
      'stderr-output',
      'meta-module-name',
      'meta-wasm-size',
      'meta-compile-time',
      'meta-run-time',
      'analysis-imports',
      'analysis-exports',
      'analysis-ir',
    ]) {
      elements.set(id, createMockElement(id));
    }
    elements.get('exit-badge').textContent = 'Ready';
    return {
      elements,
      document: {
        readyState: 'complete',
        getElementById(id) {
          return elements.get(id);
        },
        createElement() {
          return createMockElement();
        },
        addEventListener() {},
      },
    };
  }

  const origDocument = globalThis.document;
  const origFetch = globalThis.fetch;
  const origCompileStreaming = WebAssembly.compileStreaming;

  try {
    // 10a: Test fetchCompilerModule single-fetch on HTTP 500 (Bug 5) and Load Failed stale-state (Bug 2)
    let compilerFetchCount = 0;
    const domFail = createMockDom();
    globalThis.document = domFail.document;
    WebAssembly.compileStreaming = async () => {
      throw new Error('should not be called on 500');
    };
    globalThis.fetch = async (url) => {
      if (url === '/compiler.wasm') {
        compilerFetchCount++;
        return { ok: false, status: 500 };
      }
      return { ok: true, status: 200, json: async () => stdlibLibs };
    };
    await initApp();
    assert.equal(compilerFetchCount, 1, 'fetchCompilerModule must not double-fetch on HTTP error');
    assert.equal(domFail.elements.get('status-badge').textContent, 'Load Failed');
    assert.equal(domFail.elements.get('exit-badge').textContent, 'Load Failed');
    assert.equal(domFail.elements.get('compile-error-section').hidden, false);

    // 10a-ii: /stdlib.json HTTP 500 failure
    const domStdlib500 = createMockDom();
    globalThis.document = domStdlib500.document;
    WebAssembly.compileStreaming = async () => compilerModule;
    globalThis.fetch = async (url) => {
      if (url === '/compiler.wasm') {
        return { ok: true, status: 200 };
      }
      if (url === '/stdlib.json') {
        return { ok: false, status: 500 };
      }
      throw new Error(`Unexpected fetch: ${url}`);
    };
    await initApp();
    assert.equal(domStdlib500.elements.get('status-badge').textContent, 'Load Failed');
    assert.equal(domStdlib500.elements.get('exit-badge').textContent, 'Load Failed');
    assert.equal(domStdlib500.elements.get('compile-error-section').hidden, false);
    assert.ok(
      domStdlib500.elements.get('compile-error').textContent.includes('HTTP 500 fetching /stdlib.json'),
    );

    // 10a-iii: /stdlib.json invalid JSON format (e.g. {})
    const domStdlibInvalid = createMockDom();
    globalThis.document = domStdlibInvalid.document;
    globalThis.fetch = async (url) => {
      if (url === '/compiler.wasm') {
        return { ok: true, status: 200 };
      }
      if (url === '/stdlib.json') {
        return { ok: true, status: 200, json: async () => ({}) };
      }
      throw new Error(`Unexpected fetch: ${url}`);
    };
    await initApp();
    assert.equal(domStdlibInvalid.elements.get('status-badge').textContent, 'Load Failed');
    assert.equal(domStdlibInvalid.elements.get('exit-badge').textContent, 'Load Failed');
    assert.equal(domStdlibInvalid.elements.get('compile-error-section').hidden, false);
    assert.ok(
      domStdlibInvalid.elements.get('compile-error').textContent.includes('Invalid /stdlib.json format'),
    );

    // 10b: Full UI workflow: initApp (compileStreaming fallback) -> Compile Only -> Run -> isBusy -> XSS -> Internal Error
    const dom = createMockDom();
    globalThis.document = dom.document;
    let compileStreamingCalls = 0;
    WebAssembly.compileStreaming = async () => {
      compileStreamingCalls++;
      throw new Error('compileStreaming rejected in test');
    };
    let activeCompilerBytes = compilerWasmBytes;
    let totalFetchCount = 0;
    globalThis.fetch = async (url) => {
      totalFetchCount++;
      if (url === '/compiler.wasm') {
        const makeResp = () => ({
          ok: true,
          status: 200,
          clone: () => makeResp(),
          arrayBuffer: async () => activeCompilerBytes.buffer.slice(
            activeCompilerBytes.byteOffset,
            activeCompilerBytes.byteOffset + activeCompilerBytes.byteLength,
          ),
        });
        return makeResp();
      }
      if (url === '/stdlib.json') {
        return { ok: true, status: 200, json: async () => stdlibLibs };
      }
      throw new Error(`Unexpected fetch: ${url}`);
    };

    await initApp();
    assert.equal(compileStreamingCalls, 1, 'compileStreaming should be attempted once');
    assert.equal(totalFetchCount, 2, 'initial load must fetch only /compiler.wasm and /stdlib.json');
    const statusBadge = dom.elements.get('status-badge');
    const exampleSelect = dom.elements.get('example-select');
    const sourceInput = dom.elements.get('source-input');
    const stdinInput = dom.elements.get('stdin-input');
    const runBtn = dom.elements.get('run-btn');
    const compileBtn = dom.elements.get('compile-btn');
    const tabOutput = dom.elements.get('tab-output');
    const tabAnalysis = dom.elements.get('tab-analysis');
    const panelOutput = dom.elements.get('panel-output');
    const panelAnalysis = dom.elements.get('panel-analysis');
    const exitBadge = dom.elements.get('exit-badge');
    const stdoutEl = dom.elements.get('stdout-output');
    const stderrSection = dom.elements.get('stderr-section');
    const stderrEl = dom.elements.get('stderr-output');
    const compileErrorEl = dom.elements.get('compile-error');

    assert.equal(exampleSelect.children.length, 5);
    assert.equal(statusBadge.textContent, 'Ready (client-side Wasm)');
    assert.equal(runBtn.disabled, false);

    // Switch example
    exampleSelect.value = 'echo';
    await exampleSelect.dispatch('change');
    assert.ok(stdinInput.value.includes('Hello, Yaspl WASI!'));

    // Tab key indentation & Shift+Tab must not trap focus or indent
    sourceInput.value = 'abc';
    sourceInput.selectionStart = 1;
    sourceInput.selectionEnd = 1;
    let prevented = false;
    await sourceInput.dispatch('keydown', {
      key: 'Tab',
      preventDefault: () => { prevented = true; },
    });
    assert.equal(prevented, true);
    assert.equal(sourceInput.value, 'a  bc');

    let shiftTabPrevented = false;
    await sourceInput.dispatch('keydown', {
      key: 'Tab',
      shiftKey: true,
      preventDefault: () => { shiftTabPrevented = true; },
    });
    assert.equal(shiftTabPrevented, false, 'Shift+Tab must not call preventDefault()');
    assert.equal(sourceInput.value, 'a  bc', 'Shift+Tab must not modify sourceInput.value');

    // Switch back to hello, Compile Only -> Analysis tab active (and exampleSelect disabled while busy)
    exampleSelect.value = 'hello';
    await exampleSelect.dispatch('change');
    const compilePromise = compileBtn.dispatch('click');
    assert.equal(runBtn.disabled, true, 'runBtn must be disabled while compile is busy');
    assert.equal(compileBtn.disabled, true, 'compileBtn must be disabled while compile is busy');
    assert.equal(exampleSelect.disabled, true, 'exampleSelect must be disabled while compile is busy');
    await compilePromise;
    assert.equal(runBtn.disabled, false);
    assert.equal(compileBtn.disabled, false);
    assert.equal(exampleSelect.disabled, false);
    assert.equal(panelAnalysis.hidden, false);
    assert.equal(panelOutput.hidden, true);
    assert.equal(tabAnalysis.classList.contains('active'), true);

    // Click Run -> MUST switch back to Output tab (Bug 1 regression)
    // Also test isBusy re-entrancy guard while Run is in flight (including exampleSelect)
    const runPromise = runBtn.dispatch('click');
    assert.equal(runBtn.disabled, true, 'runBtn must be disabled while busy');
    assert.equal(compileBtn.disabled, true, 'compileBtn must be disabled while busy');
    assert.equal(exampleSelect.disabled, true, 'exampleSelect must be disabled while busy');
    await compileBtn.dispatch('click');
    exampleSelect.value = 'echo';
    await exampleSelect.dispatch('change');
    await sourceInput.dispatch('keydown', {
      key: 'Enter',
      ctrlKey: true,
      preventDefault: () => {},
    });
    await runPromise;
    assert.equal(runBtn.disabled, false);
    assert.equal(compileBtn.disabled, false);
    assert.equal(exampleSelect.disabled, false);
    assert.equal(panelOutput.hidden, false, 'Run must switch to output tab');
    assert.equal(panelAnalysis.hidden, true);
    assert.equal(tabOutput.classList.contains('active'), true);
    assert.equal(exitBadge.textContent, 'Exit 0');
    assert.equal(stdoutEl.textContent, 'Hello from Yaspl in WebAssembly!\n');
    assert.equal(totalFetchCount, 2, 'zero post-load fetch calls after Compile Only and Run');

    // Switching examples must clear stale output and analysis state
    exampleSelect.value = 'math-demo';
    await exampleSelect.dispatch('change');
    assert.equal(statusBadge.textContent, 'Ready (client-side Wasm)');
    assert.equal(exitBadge.textContent, 'Not run yet');
    assert.equal(stdoutEl.textContent, '');
    assert.equal(stderrSection.hidden, true);
    assert.equal(dom.elements.get('compile-error-section').hidden, true);
    assert.equal(dom.elements.get('meta-module-name').textContent, '—');
    assert.equal(dom.elements.get('analysis-ir').textContent, '(no IR generated)');

    // Multi-line/long panic trap: exitBadge must be single-line concise, stderrEl has full message
    const longPanicTail = 'very-long-panic-message-' + 'x'.repeat(200);
    sourceInput.value = `#:module (multiline-panic)
#:import { (panic) (prim) }
(export (#:values main))
(types)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (panic/int #"line1\\nline2\\n${longPanicTail}"))
`;
    await runBtn.dispatch('click');
    assert.equal(statusBadge.textContent, 'Runtime Trap');
    assert.ok(!exitBadge.textContent.includes('\n'), `exitBadge must not contain newlines: ${exitBadge.textContent}`);
    assert.ok(!exitBadge.textContent.includes('\r'), `exitBadge must not contain CR: ${exitBadge.textContent}`);
    assert.ok(exitBadge.textContent.length < 160, `exitBadge too long: ${exitBadge.textContent.length}`);
    assert.equal(stderrSection.hidden, false);
    assert.ok(stderrEl.textContent.includes('line1\nline2\n' + longPanicTail), 'stderr must preserve full multi-line panic');

    // XSS payload via textContent (stdout + stderr/panic)
    sourceInput.value = `#:module (xss-test)
#:import { (io) (panic) (prim) }
(export (#:values main))
(types)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"<script>alert(1)</script>" stdout)
    (panic/int #"<img src=x onerror=alert(1)>")))
`;
    await runBtn.dispatch('click');
    assert.equal(stdoutEl.textContent, '<script>alert(1)</script>\n');
    assert.equal(stdoutEl.children.length, 0);
    assert.equal(stderrSection.hidden, false);
    assert.ok(stderrEl.textContent.includes('<img src=x onerror=alert(1)>'));
    assert.equal(stderrEl.children.length, 0);

    // Ctrl+Enter shortcut
    exampleSelect.value = 'hello';
    await exampleSelect.dispatch('change');
    await sourceInput.dispatch('keydown', {
      key: 'Enter',
      ctrlKey: true,
      preventDefault: () => {},
    });
    while (runBtn.disabled) {
      await new Promise((r) => setTimeout(r, 10));
    }
    assert.equal(exitBadge.textContent, 'Exit 0');
    assert.equal(stdoutEl.textContent, 'Hello from Yaspl in WebAssembly!\n');
    assert.equal(totalFetchCount, 2, 'zero post-load fetch calls after Ctrl+Enter Run');

    // Trigger Internal Error when compiler.wasm traps/exits non-zero: must clear stale exitBadge/stdout/stderr & Analysis fields
    const domTrap = createMockDom();
    globalThis.document = domTrap.document;
    WebAssembly.compileStreaming = undefined;
    activeCompilerBytes = buildWasiTestWasm({
      body: [0x00, 0x41, 0x03, 0x10, 0x02, 0x0b], // proc_exit(3)
    });
    await initApp();
    // Seed stale UI state (Output + Analysis)
    const seedStale = () => {
      domTrap.elements.get('exit-badge').textContent = 'Exit 0';
      domTrap.elements.get('stdout-output').textContent = 'stale stdout';
      domTrap.elements.get('stderr-section').hidden = false;
      domTrap.elements.get('stderr-output').textContent = 'stale stderr';
      domTrap.elements.get('meta-module-name').textContent = 'stale-mod';
      domTrap.elements.get('meta-wasm-size').textContent = '1234 bytes';
      domTrap.elements.get('meta-compile-time').textContent = '9.9 ms';
      domTrap.elements.get('meta-run-time').textContent = '1.1 ms';
      domTrap.elements.get('analysis-imports').textContent = 'stale-imp';
      domTrap.elements.get('analysis-exports').textContent = 'stale-exp';
      domTrap.elements.get('analysis-ir').textContent = 'stale-ir';
    };
    const assertCleared = () => {
      assert.equal(domTrap.elements.get('status-badge').textContent, 'Internal Error');
      assert.equal(domTrap.elements.get('exit-badge').textContent, 'Internal Error');
      assert.equal(domTrap.elements.get('stdout-output').textContent, '');
      assert.equal(domTrap.elements.get('stderr-section').hidden, true);
      assert.ok(domTrap.elements.get('compile-error').textContent.includes('Compiler exited with code 3'));
      assert.equal(domTrap.elements.get('meta-module-name').textContent, '—');
      assert.equal(domTrap.elements.get('meta-wasm-size').textContent, '—');
      assert.equal(domTrap.elements.get('meta-compile-time').textContent, '—');
      assert.equal(domTrap.elements.get('meta-run-time').textContent, '—');
      assert.equal(domTrap.elements.get('analysis-imports').textContent, '(none)');
      assert.equal(domTrap.elements.get('analysis-exports').textContent, '(none)');
      assert.equal(domTrap.elements.get('analysis-ir').textContent, '(no IR generated)');
    };

    seedStale();
    await domTrap.elements.get('run-btn').dispatch('click');
    assertCleared();

    seedStale();
    await domTrap.elements.get('compile-btn').dispatch('click');
    assertCleared();

    console.log('PASS Mocked-DOM initApp UI workflow, tab switching, stale state, single-fetch, XSS');
  } finally {
    globalThis.document = origDocument;
    globalThis.fetch = origFetch;
    WebAssembly.compileStreaming = origCompileStreaming;
  }
}
