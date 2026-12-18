import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { after, before, describe, it } from 'node:test';
import { WASI } from 'node:wasi';

function resolveRunfile(relPath) {
  const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
  if (!runfilesDir) {
    throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
  }
  const workspace = process.env.TEST_WORKSPACE || '_main';
  return path.join(runfilesDir, workspace, relPath);
}

const protocolPath = resolveRunfile('tools/live-runtime/web/protocol.js');
const compilerWasmPath = resolveRunfile('tools/live-runtime/compiler.wasm');
const stdlibBinPath = resolveRunfile('tools/live-runtime/stdlib.bin');

const { encodeRequest, decodeResponse } = await import(protocolPath);

const compilerWasmBytes = fs.readFileSync(compilerWasmPath);
const stdlibBundleBytes = fs.readFileSync(stdlibBinPath);

assert.ok(WebAssembly.validate(compilerWasmBytes), 'compiler.wasm must be valid WebAssembly');
assert.equal(stdlibBundleBytes.subarray(0, 4).toString('ascii'), 'YSB1', 'stdlib.bin must start with YSB1');

const compilerModule = await WebAssembly.compile(compilerWasmBytes);
let tmpDir = null;
let runSeq = 0;

before(() => {
  tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'compiler-wasm-test-'));
});

after(() => {
  if (tmpDir) {
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
});

async function runWasiModule(moduleOrBytes, stdinBytes, args = ['prog']) {
  const mod =
    moduleOrBytes instanceof WebAssembly.Module
      ? moduleOrBytes
      : await WebAssembly.compile(moduleOrBytes);

  const id = runSeq++;
  const stdinPath = path.join(tmpDir, `in-${id}.bin`);
  const stdoutPath = path.join(tmpDir, `out-${id}.bin`);
  const stderrPath = path.join(tmpDir, `err-${id}.bin`);

  fs.writeFileSync(stdinPath, Buffer.from(stdinBytes));
  const stdinFd = fs.openSync(stdinPath, 'r');
  const stdoutFd = fs.openSync(stdoutPath, 'w');
  const stderrFd = fs.openSync(stderrPath, 'w');

  try {
    const wasi = new WASI({
      version: 'preview1',
      args,
      env: {},
      stdin: stdinFd,
      stdout: stdoutFd,
      stderr: stderrFd,
      returnOnExit: true,
    });
    // Wrap preview1 imports in JS closures so V8 creates normal JS exit frames
    // with GC safepoints, avoiding Node v22 node:wasi FastCallback SIGSEGV on external memory GC.
    const rawImports = wasi.getImportObject();
    const wrappedPreview1 = Object.fromEntries(
      Object.entries(rawImports.wasi_snapshot_preview1).map(([k, fn]) => [k, (...a) => fn(...a)]),
    );
    const instance = await WebAssembly.instantiate(mod, {
      ...rawImports,
      wasi_snapshot_preview1: wrappedPreview1,
    });
    const exitCode = wasi.start(instance);
    return {
      exitCode,
      stdout: new Uint8Array(fs.readFileSync(stdoutPath)),
      stderr: fs.readFileSync(stderrPath, 'utf8'),
    };
  } finally {
    fs.closeSync(stdinFd);
    fs.closeSync(stdoutFd);
    fs.closeSync(stderrFd);
    fs.rmSync(stdinPath, { force: true });
    fs.rmSync(stdoutPath, { force: true });
    fs.rmSync(stderrPath, { force: true });
  }
}

async function compileYaspl(userSource, { stdlib = stdlibBundleBytes } = {}) {
  const reqBytes = encodeRequest(stdlib, userSource);
  const start = performance.now();
  const res = await runWasiModule(compilerModule, reqBytes, ['compiler']);
  const elapsedMs = performance.now() - start;
  assert.equal(res.exitCode, 0, `compiler exited with ${res.exitCode}: ${res.stderr}`);
  const resp = decodeResponse(res.stdout);
  return { resp, elapsedMs };
}

describe('compiler.wasm with precompiled YSB1 stdlib bundle', () => {
  it('compiles minimal (prim)-only program with empty stdlib bundle and preserves exit code', async () => {
    const src = `#:module (exit-forty-two)
#:import {
  (prim)
}
(export (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  42)
`;
    const { resp, elapsedMs } = await compileYaspl(src, { stdlib: new Uint8Array(0) });
    assert.equal(resp.ok, true, resp.error);
    assert.equal(resp.moduleName, '(exit-forty-two)');
    assert.match(resp.imports, /^\(prim\)$/);
    assert.match(resp.exports, /value main/);
    assert.ok(resp.ir.includes('\n'), 'IR output must be formatted across multiple lines');
    assert.ok(!resp.ir.includes('NYI'), 'IR output must not contain NYI');
    assert.ok(WebAssembly.validate(resp.wasm), 'emitted wasm must validate');

    const runRes = await runWasiModule(resp.wasm, new Uint8Array(0));
    assert.equal(runRes.exitCode, 42);
    console.log(
      `[metrics] compiler.wasm=${compilerWasmBytes.length}B stdlib.bin=${stdlibBundleBytes.length}B minimalCompile=${elapsedMs.toFixed(1)}ms`,
    );
  });

  it('compiles programs using (io), (dict), (set), (regexp), and (pretty-printer) from stdlib.bin', async () => {
    const src = `#:module (stdlib-demo)
#:import {
  (bytes)
  (dict)
  (io)
  (join-list)
  (list)
  (maybe)
  (numbers)
  (pretty-printer)
  (prim)
  (regexp)
  (set)
}
(export (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define d (dict-set (ann (Dict Bytes Bytes) (make-dict bytes-cmp)) #"k" #"ok"))
  (match-define s (set-add (ann (Set Bytes) (make-set bytes-cmp)) #"yes"))
  (match-define re (varargs seq-regexp* (const-regexp #"yaspl") (rep+-regexp (digit-regexp))))
  (match-define d-val
    (case (dict-ref d #"k")
      [(nothing) #"miss"]
      [(just v) v]))
  (match-define s-val (if (set-member? s #"yes") #"1" #"0"))
  (match-define r-val (if (regexp-match? re #"yaspl2") #"matched" #"nope"))
  (match-define doc-out
    (case (pretty-print
            (doc-append (doc-text #"pretty:") (doc-text (bytes-append (varargs list d-val #"/" s-val #"/" r-val)))))
      [(nothing) #"err"]
      [(just jl) (bytes-append (jl->list jl))]))
  (begin
    (write-line doc-out stdout)
    0))
`;
    await compileYaspl(src);
    const { resp, elapsedMs } = await compileYaspl(src);
    assert.equal(resp.ok, true, resp.error);
    assert.ok(resp.ir.includes('\n'), 'IR output should be multi-line');
    assert.ok(!resp.ir.includes('NYI'), 'IR printer should have no NYI placeholders');
    assert.ok(WebAssembly.validate(resp.wasm));

    const runRes = await runWasiModule(resp.wasm, new Uint8Array(0));
    assert.equal(runRes.exitCode, 0);
    assert.equal(new TextDecoder().decode(runRes.stdout), 'pretty:ok/1/matched\n');
    console.log(`[metrics] warmStdlibCompile=${elapsedMs.toFixed(1)}ms outputWasm=${resp.wasm.length}B`);
  });

  it('rejects user module colliding with transitively imported stdlib module cleanly', async () => {
    const collideStdlib = `#:module (maybe)
#:import { (list) (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`;
    const collRes = await compileYaspl(collideStdlib);
    assert.equal(collRes.resp.ok, false);
    assert.match(collRes.resp.error, /maybe/);
  });

  it('returns structured ok=false on parse errors, type errors, bad main, and invalid UTF-8', async () => {
    const cases = [
      { name: 'parse error', src: '#:module (broken' },
      {
        name: 'type error',
        src: `#:module (bad-type)
#:import { (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int #"str")
`,
      },
      {
        name: 'missing main',
        src: `#:module (no-main)
#:import { (prim) }
(export)
(types)
`,
      },
      {
        name: 'wrong main signature',
        src: `#:module (wrong-main)
#:import { (prim) }
(export (#:values main))
(types)
(define (main) : Int 0)
`,
      },
      {
        name: 'invalid UTF-8 in user source',
        src: new Uint8Array([0xff, 0xfe, 0xfd]),
      },
    ];

    for (const c of cases) {
      const { resp } = await compileYaspl(c.src);
      assert.equal(resp.ok, false, `Expected failure for ${c.name}`);
      assert.ok(resp.error.length > 0, `Expected non-empty diagnostic for ${c.name}`);
    }
  });

  it('exits non-zero cleanly when stdin CompileRequest framing is malformed', async () => {
    const emptyRes = await runWasiModule(compilerModule, new Uint8Array(0), ['compiler']);
    assert.notEqual(emptyRes.exitCode, 0);
    assert.ok(emptyRes.stderr.length > 0);

    const truncatedRes = await runWasiModule(compilerModule, new Uint8Array([10, 0, 0, 0, 1, 2]), ['compiler']);
    assert.notEqual(truncatedRes.exitCode, 0);
    assert.ok(truncatedRes.stderr.length > 0);

    const validReq = encodeRequest(
      new Uint8Array(0),
      '#:module (m) #:import { (prim) } (export) (types)',
    );
    const trailing = new Uint8Array(validReq.length + 2);
    trailing.set(validReq, 0);
    trailing.set([0xde, 0xad], validReq.length);
    const trailingRes = await runWasiModule(compilerModule, trailing, ['compiler']);
    assert.notEqual(trailingRes.exitCode, 0);
    assert.match(trailingRes.stderr, /trailing/i);
  });
});
