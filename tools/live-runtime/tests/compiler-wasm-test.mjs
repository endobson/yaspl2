import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { after, describe, it } from 'node:test';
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
const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'compiler-wasm-test-'));

after(() => {
  fs.rmSync(tmpDir, { recursive: true, force: true });
});

let runSeq = 0;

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
    const instance = await WebAssembly.instantiate(mod, wasi.getImportObject());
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

async function compileYaspl(userSource, { stdlib = stdlibBundleBytes, libs = [] } = {}) {
  const reqBytes = encodeRequest(stdlib, userSource, libs);
  const start = performance.now();
  const res = await runWasiModule(compilerModule, reqBytes, ['compiler']);
  const elapsedMs = performance.now() - start;
  assert.equal(res.exitCode, 0, `compiler exited with ${res.exitCode}: ${res.stderr}`);
  const resp = decodeResponse(res.stdout);
  return { resp, elapsedMs };
}

function encodeYsb1Bundle(modules) {
  const encoder = new TextEncoder();
  const encoded = modules.map((m) => ({
    name: typeof m.name === 'string' ? encoder.encode(m.name) : m.name,
    sig: typeof m.sig === 'string' ? encoder.encode(m.sig) : m.sig,
    obj: typeof m.obj === 'string' ? encoder.encode(m.obj) : m.obj,
    deps: m.deps || [],
  }));
  let len = 8;
  for (const m of encoded) {
    len += 4 + m.name.length + 4 + m.sig.length + 4 + m.obj.length + 4 + m.deps.length * 4;
  }
  const out = new Uint8Array(len);
  const view = new DataView(out.buffer);
  out.set(encoder.encode('YSB1'), 0);
  view.setUint32(4, encoded.length, false);
  let off = 8;
  for (const m of encoded) {
    view.setUint32(off, m.name.length, false);
    off += 4;
    out.set(m.name, off);
    off += m.name.length;

    view.setUint32(off, m.sig.length, false);
    off += 4;
    out.set(m.sig, off);
    off += m.sig.length;

    view.setUint32(off, m.obj.length, false);
    off += 4;
    out.set(m.obj, off);
    off += m.obj.length;

    view.setUint32(off, m.deps.length, false);
    off += 4;
    for (const d of m.deps) {
      view.setUint32(off, d, false);
      off += 4;
    }
  }
  return out;
}

function parseYsb1Modules(bundleBytes) {
  const view = new DataView(bundleBytes.buffer, bundleBytes.byteOffset, bundleBytes.byteLength);
  const decoder = new TextDecoder();
  assert.equal(decoder.decode(bundleBytes.subarray(0, 4)), 'YSB1');
  const count = view.getUint32(4, false);
  let off = 8;
  const mods = [];
  for (let i = 0; i < count; i++) {
    const nameLen = view.getUint32(off, false);
    off += 4;
    const name = decoder.decode(bundleBytes.subarray(off, off + nameLen));
    off += nameLen;

    const sigLen = view.getUint32(off, false);
    off += 4;
    const sig = bundleBytes.slice(off, off + sigLen);
    off += sigLen;

    const objLen = view.getUint32(off, false);
    off += 4;
    const obj = bundleBytes.slice(off, off + objLen);
    off += objLen;

    const depCount = view.getUint32(off, false);
    off += 4;
    const deps = [];
    for (let j = 0; j < depCount; j++) {
      deps.push(view.getUint32(off, false));
      off += 4;
    }
    mods.push({ name, sig, obj, deps });
  }
  assert.equal(off, bundleBytes.byteLength);
  return mods;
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
    // Warm up once, then measure warm compile time.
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

  it('supports re-exported main from an extra library via import renaming', async () => {
    const baseLib = `#:module (runner-lib)
#:import {
  (io)
  (prim)
}
(export (#:values run-entry))
(types)

(define (run-entry [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"reexported ok" stdout)
    9))
`;
    const reexportUser = `#:module (reexport-main)
#:import {
  {(runner-lib) {#:values [run-entry main]}}
}
(export (#:values main))
(types)
`;
    const reexported = await compileYaspl(reexportUser, {
      libs: [{ path: 'runner-lib.yaspl', source: baseLib }],
    });
    assert.equal(reexported.resp.ok, true, reexported.resp.error);
    const runReexported = await runWasiModule(reexported.resp.wasm, new Uint8Array(0));
    assert.equal(runReexported.exitCode, 9);
    assert.equal(new TextDecoder().decode(runReexported.stdout), 'reexported ok\n');
  });

  it('seeds stdlib closure from extra source library imports', async () => {
    const helperSrc = `#:module (custom-helper)
#:import {
  (bytes)
  (dict)
  (maybe)
  (prim)
}
(export (#:values lookup-greeting))
(types)

(define (lookup-greeting) : Bytes
  (match-define d (dict-set (ann (Dict Bytes Bytes) (make-dict bytes-cmp)) #"who" #"extra-lib"))
  (case (dict-ref d #"who")
    [(nothing) #"none"]
    [(just v) v]))
`;
    const userSrc = `#:module (uses-helper)
#:import {
  (custom-helper)
  (io)
  (prim)
}
(export (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line (lookup-greeting) stdout)
    0))
`;
    const { resp } = await compileYaspl(userSrc, {
      libs: [{ path: 'custom-helper.yaspl', source: helperSrc }],
    });
    assert.equal(resp.ok, true, resp.error);
    const runRes = await runWasiModule(resp.wasm, new Uint8Array(0));
    assert.equal(runRes.exitCode, 0);
    assert.equal(new TextDecoder().decode(runRes.stdout), 'extra-lib\n');
  });

  it('rejects duplicate module collisions cleanly with ok=false', async () => {
    const validUser = `#:module (dup-test)
#:import { (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`;

    // User module named (prim)
    const primUser = validUser.replace('(dup-test)', '(prim)');
    assert.equal((await compileYaspl(primUser)).resp.ok, false);

    // Extra lib named (prim)
    assert.equal(
      (await compileYaspl(validUser, { libs: [{ path: 'p.yaspl', source: primUser }] })).resp.ok,
      false,
    );

    // Duplicate extra libs
    const libA = `#:module (dup-lib) #:import { (prim) } (export) (types)`;
    assert.equal(
      (
        await compileYaspl(validUser, {
          libs: [
            { path: 'a.yaspl', source: libA },
            { path: 'b.yaspl', source: libA },
          ],
        })
      ).resp.ok,
      false,
    );

    // Extra lib matching user module name
    assert.equal(
      (
        await compileYaspl(validUser, {
          libs: [{ path: 'u.yaspl', source: `#:module (dup-test) #:import { (prim) } (export) (types)` }],
        })
      ).resp.ok,
      false,
    );

    // User module colliding with transitively imported stdlib module (maybe) via (list)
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

  it('lazily deserializes stdlib and reports structured errors on corrupt bundles', async () => {
    const simpleUser = `#:module (uses-prim)
#:import { (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`;
    const importsFake = `#:module (uses-fake)
#:import { (fake-bad) (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`;

    // Invalid magic & truncated bundle
    assert.equal(
      (await compileYaspl(simpleUser, { stdlib: new Uint8Array([66, 65, 68, 49, 0, 0, 0, 0]) })).resp.ok,
      false,
    );
    assert.equal(
      (await compileYaspl(simpleUser, { stdlib: new Uint8Array([89, 83, 66, 49]) })).resp.ok,
      false,
    );

    // Bundle with a corrupt unimported module should still allow compiling simpleUser
    const mods = parseYsb1Modules(stdlibBundleBytes);
    const maybeMod = mods.find((m) => m.name === '(maybe)');
    assert.ok(maybeMod, 'stdlib.bin must contain (maybe)');

    const lazyBundle = encodeYsb1Bundle([
      { name: '(maybe)', sig: maybeMod.sig, obj: maybeMod.obj, deps: [] },
      { name: '(fake-bad)', sig: '<<<not a valid sexp>>>', obj: 'not-wasm', deps: [0] },
    ]);
    const okLazy = await compileYaspl(
      `#:module (uses-maybe)
#:import { (maybe) (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`,
      { stdlib: lazyBundle },
    );
    assert.equal(okLazy.resp.ok, true, okLazy.resp.error);

    // Importing (fake-bad) triggers deserialization and returns structured ok=false
    const badSigRes = await compileYaspl(importsFake, { stdlib: lazyBundle });
    assert.equal(badSigRes.resp.ok, false);
    assert.match(badSigRes.resp.error, /\(fake-bad\)/);

    // Spoofed signature module name
    const spoofBundle = encodeYsb1Bundle([
      { name: '(fake-bad)', sig: maybeMod.sig, obj: maybeMod.obj, deps: [] },
    ]);
    const spoofRes = await compileYaspl(importsFake, { stdlib: spoofBundle });
    assert.equal(spoofRes.resp.ok, false);
    assert.match(spoofRes.resp.error, /mismatch/i);

    // Corrupt object bytes with valid signature
    const badObjBundle = encodeYsb1Bundle([
      { name: '(maybe)', sig: maybeMod.sig, obj: new Uint8Array([1, 2, 3, 4]), deps: [] },
    ]);
    const badObjRes = await compileYaspl(
      `#:module (uses-maybe)
#:import { (maybe) (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)
`,
      { stdlib: badObjBundle },
    );
    assert.equal(badObjRes.resp.ok, false);
    assert.match(badObjRes.resp.error, /object/i);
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

    const badLibPathReq = encodeRequest(
      new Uint8Array(0),
      '#:module (ok) #:import { (prim) } (export (#:values main)) (types) (define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0)',
      [{ path: new Uint8Array([0xff, 0x80]), source: '#:module (l) #:import { (prim) } (export) (types)' }],
    );
    const badLibRes = await runWasiModule(compilerModule, badLibPathReq, ['compiler']);
    assert.equal(badLibRes.exitCode, 0);
    assert.equal(decodeResponse(badLibRes.stdout).ok, false);
  });

  it('exits non-zero cleanly when stdin CompileRequest framing is malformed', async () => {
    const emptyRes = await runWasiModule(compilerModule, new Uint8Array(0), ['compiler']);
    assert.notEqual(emptyRes.exitCode, 0);
    assert.ok(emptyRes.stderr.length > 0);

    const truncatedRes = await runWasiModule(compilerModule, new Uint8Array([0, 0, 0, 10, 1, 2]), ['compiler']);
    assert.notEqual(truncatedRes.exitCode, 0);
    assert.ok(truncatedRes.stderr.length > 0);

    const validReq = encodeRequest(
      new Uint8Array(0),
      '#:module (m) #:import { (prim) } (export) (types)',
      [],
    );
    const trailing = new Uint8Array(validReq.length + 2);
    trailing.set(validReq, 0);
    trailing.set([0xde, 0xad], validReq.length);
    const trailingRes = await runWasiModule(compilerModule, trailing, ['compiler']);
    assert.notEqual(trailingRes.exitCode, 0);
    assert.match(trailingRes.stderr, /trailing/i);
  });
});
