#!/usr/bin/env node
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { WASI } from 'node:wasi';

import { decodeResponse, encodeRequest } from '../web/protocol.js';

const compilerWasmPath = process.argv[2];
if (!compilerWasmPath) {
  throw new Error('Usage: compiler-wasm-test.mjs <path-to-compiler-wasm.wasm>');
}

const compilerWasmBytes = fs.readFileSync(compilerWasmPath);
assert.ok(WebAssembly.validate(compilerWasmBytes), 'compiler-wasm.wasm must pass WebAssembly.validate');
const compilerModule = await WebAssembly.compile(compilerWasmBytes);

function encodeU32Be(n) {
  const buf = Buffer.allocUnsafe(4);
  buf.writeUInt32BE(n >>> 0, 0);
  return buf;
}

async function runWasiModule(wasmModuleOrBytes, stdinBuf = Buffer.alloc(0)) {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'compiler-wasm-test-'));
  let stdinFd = null;
  let stdoutFd = null;
  let stderrFd = null;
  try {
    const stdinPath = path.join(tmpDir, 'stdin.bin');
    const stdoutPath = path.join(tmpDir, 'stdout.bin');
    const stderrPath = path.join(tmpDir, 'stderr.bin');
    fs.writeFileSync(stdinPath, stdinBuf);
    stdinFd = fs.openSync(stdinPath, 'r');
    stdoutFd = fs.openSync(stdoutPath, 'w');
    stderrFd = fs.openSync(stderrPath, 'w');

    const wasi = new WASI({
      version: 'preview1',
      args: ['prog'],
      env: {},
      returnOnExit: true,
      stdin: stdinFd,
      stdout: stdoutFd,
      stderr: stderrFd,
    });

    const mod = wasmModuleOrBytes instanceof WebAssembly.Module
      ? wasmModuleOrBytes
      : await WebAssembly.compile(wasmModuleOrBytes);
    const instance = await WebAssembly.instantiate(mod, wasi.getImportObject());
    const exitCode = wasi.start(instance);

    fs.closeSync(stdinFd); stdinFd = null;
    fs.closeSync(stdoutFd); stdoutFd = null;
    fs.closeSync(stderrFd); stderrFd = null;

    return {
      exitCode,
      stdout: fs.readFileSync(stdoutPath),
      stderr: fs.readFileSync(stderrPath),
    };
  } finally {
    if (stdinFd !== null) try { fs.closeSync(stdinFd); } catch {}
    if (stdoutFd !== null) try { fs.closeSync(stdoutFd); } catch {}
    if (stderrFd !== null) try { fs.closeSync(stderrFd); } catch {}
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

// Test 1: Standalone user module
{
  const userSrc = `#:module (hello)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([_ (write-bytes #"hello from user wasm\\n" stdout 0 21)])
    42))
`;
  const reqBuf = encodeRequest([], userSrc);
  const compRes = await runWasiModule(compilerModule, reqBuf);
  assert.equal(compRes.exitCode, 0, `compiler exited ${compRes.exitCode}: ${compRes.stderr.toString('utf8')}`);
  const resp = decodeResponse(compRes.stdout);
  assert.equal(resp.ok, true, `expected ok=1, got error: ${resp.error}`);
  assert.equal(resp.moduleName, '(hello)');
  assert.ok(resp.imports.includes('(prim)'), `expected (prim) in imports: ${resp.imports}`);
  assert.ok(resp.exports.includes('main'), `expected main in exports: ${resp.exports}`);
  assert.ok(resp.ir.length > 0 && !resp.ir.includes('NYI'), `unexpected ir: ${resp.ir}`);
  assert.equal(resp.error, '');
  assert.ok(WebAssembly.validate(resp.wasm), 'compiled user wasm must validate');

  const userRun = await runWasiModule(resp.wasm);
  assert.equal(userRun.exitCode, 42);
  assert.equal(userRun.stdout.toString('utf8'), 'hello from user wasm\n');
  console.log('PASS Test 1: standalone user module compiled and executed');
}

// Test 2: Stdlib module + user module importing it
{
  const libSrc = `#:module (helper)
#:import {
  (prim)
}
(export
  (#:values add-one))
(types)

(define (add-one [x : Int]) : Int
  (+ x 1))
`;
  const userSrc = `#:module (use-helper)
#:import {
  (helper)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([_ (write-bytes #"lib ok" stdout 0 6)])
    (add-one 6)))
`;
  const reqBuf = encodeRequest([{ path: 'helper.yaspl', source: libSrc }], userSrc);
  const compRes = await runWasiModule(compilerModule, reqBuf);
  assert.equal(compRes.exitCode, 0, `compiler exited ${compRes.exitCode}: ${compRes.stderr.toString('utf8')}`);
  const resp = decodeResponse(compRes.stdout);
  assert.equal(resp.ok, true, `expected ok=1, got error: ${resp.error}`);
  assert.equal(resp.moduleName, '(use-helper)');
  assert.ok(resp.imports.includes('(helper)'), `expected (helper) in imports: ${resp.imports}`);
  assert.ok(WebAssembly.validate(resp.wasm), 'compiled user+lib wasm must validate');

  const userRun = await runWasiModule(resp.wasm);
  assert.equal(userRun.exitCode, 7);
  assert.equal(userRun.stdout.toString('utf8'), 'lib ok');
  console.log('PASS Test 2: stdlib + user module compiled and executed');
}

// Test 3: Invalid user modules (parse error, typecheck error, missing main)
{
  // 3a: Parse error
  const badParseSrc = `#:module (bad-parse
`;
  const resParse = await runWasiModule(compilerModule, encodeRequest([], badParseSrc));
  assert.equal(resParse.exitCode, 0);
  const respParse = decodeResponse(resParse.stdout);
  assert.equal(respParse.ok, false);
  assert.ok(respParse.error.length > 0, 'expected non-empty parse error');
  assert.equal(respParse.wasm.length, 0, 'expected empty wasm on parse error');

  // 3b: Typecheck error (metadata still extracted!)
  const badTypeSrc = `#:module (bad-type)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  #"not an int")
`;
  const resType = await runWasiModule(compilerModule, encodeRequest([], badTypeSrc));
  assert.equal(resType.exitCode, 0);
  const respType = decodeResponse(resType.stdout);
  assert.equal(respType.ok, false);
  assert.equal(respType.moduleName, '(bad-type)');
  assert.ok(respType.imports.includes('(prim)'));
  assert.ok(respType.exports.includes('main'));
  assert.ok(respType.error.length > 0, 'expected non-empty type error');
  assert.equal(respType.wasm.length, 0, 'expected empty wasm on type error');

  // 3c: Missing main export
  const noMainSrc = `#:module (no-main)
#:import {
  (prim)
}
(export
  (#:values foo))
(types)

(define (foo) : Int 1)
`;
  const resNoMain = await runWasiModule(compilerModule, encodeRequest([], noMainSrc));
  assert.equal(resNoMain.exitCode, 0);
  const respNoMain = decodeResponse(resNoMain.stdout);
  assert.equal(respNoMain.ok, false);
  assert.equal(respNoMain.moduleName, '(no-main)');
  assert.ok(respNoMain.error.includes('Main function not found'), `unexpected error: ${respNoMain.error}`);
  assert.equal(respNoMain.wasm.length, 0);

  // 3d: Wrong-arity main
  const zeroArityMainSrc = `#:module (zero-arity-main)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main) : Int 0)
`;
  const resZeroArity = await runWasiModule(compilerModule, encodeRequest([], zeroArityMainSrc));
  assert.equal(resZeroArity.exitCode, 0);
  const respZeroArity = decodeResponse(resZeroArity.stdout);
  assert.equal(respZeroArity.ok, false);
  assert.equal(respZeroArity.moduleName, '(zero-arity-main)');
  assert.ok(respZeroArity.error.includes('Invalid main signature'), `unexpected error: ${respZeroArity.error}`);
  assert.equal(respZeroArity.wasm.length, 0);

  // 3e: Wrong-return-type main
  const wrongRetMainSrc = `#:module (wrong-ret-main)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Bytes
  #"hi")
`;
  const resWrongRet = await runWasiModule(compilerModule, encodeRequest([], wrongRetMainSrc));
  assert.equal(resWrongRet.exitCode, 0);
  const respWrongRet = decodeResponse(resWrongRet.stdout);
  assert.equal(respWrongRet.ok, false);
  assert.equal(respWrongRet.moduleName, '(wrong-ret-main)');
  assert.ok(respWrongRet.error.includes('Invalid main signature'), `unexpected error: ${respWrongRet.error}`);
  assert.equal(respWrongRet.wasm.length, 0);

  console.log('PASS Test 3: parse error, typecheck error, missing main, and invalid main signatures handled cleanly');
}

// Test 4: Malformed protocol requests exit non-zero without OOM/trap
{
  const resBadProto = await runWasiModule(compilerModule, Buffer.from([0xff, 0xff]));
  assert.equal(resBadProto.exitCode, 1, 'expected exit code 1 on malformed protocol request');
  assert.ok(resBadProto.stderr.length > 0, 'expected stderr message on malformed protocol request');

  // 4a: Empty stdin (0 bytes)
  const resEmpty = await runWasiModule(compilerModule, Buffer.alloc(0));
  assert.equal(resEmpty.exitCode, 1, 'expected exit code 1 on empty stdin');
  assert.ok(
    resEmpty.stderr.toString('utf8').includes('Truncated request: missing num_libs'),
    `unexpected stderr on empty stdin: ${resEmpty.stderr.toString('utf8')}`,
  );

  // 4b: Trailing bytes after valid request
  const validReq = encodeRequest([], '#:module (m) #:import {} (export) (types)\n');
  const resTrailing = await runWasiModule(
    compilerModule,
    Buffer.concat([validReq, Buffer.from([0x01, 0x02])]),
  );
  assert.equal(resTrailing.exitCode, 1, 'expected exit code 1 on trailing bytes');
  assert.ok(
    resTrailing.stderr.toString('utf8').toLowerCase().includes('trailing bytes'),
    `unexpected stderr on trailing bytes: ${resTrailing.stderr.toString('utf8')}`,
  );

  // 4c: Huge length fields (num_libs = 0xFFFFFFFF, user_src_len = 0x7FFFFFFF)
  const resHugeLibs = await runWasiModule(compilerModule, encodeU32Be(0xffffffff));
  assert.equal(resHugeLibs.exitCode, 1, 'expected exit code 1 on huge num_libs');
  assert.ok(resHugeLibs.stderr.length > 0);

  const resHugeUserLen = await runWasiModule(
    compilerModule,
    Buffer.concat([encodeU32Be(0), encodeU32Be(0x7fffffff), Buffer.from('abc')]),
  );
  assert.equal(resHugeUserLen.exitCode, 1, 'expected exit code 1 on huge user_src_len');
  assert.ok(resHugeUserLen.stderr.length > 0);

  console.log('PASS Test 4: malformed protocol requests exit 1 cleanly');
}

// Test 5: Adversarial compiler pipeline edge cases
{
  const validUser = `#:module (user-ok)
#:import { (prim) }
(export (#:values main))
(types)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int 0)
`;

  // 5a: Duplicate library module name
  const dupLib = `#:module (dup-mod)
#:import { (prim) }
(export (#:values x))
(types)
(define (x) : Int 1)
`;
  const resDupLib = await runWasiModule(
    compilerModule,
    encodeRequest(
      [
        { path: 'dup1.yaspl', source: dupLib },
        { path: 'dup2.yaspl', source: dupLib },
      ],
      validUser,
    ),
  );
  assert.equal(resDupLib.exitCode, 0);
  const respDupLib = decodeResponse(resDupLib.stdout);
  assert.equal(respDupLib.ok, false);
  assert.ok(respDupLib.error.length > 0, 'expected duplicate library module error');

  // 5b: User module with same module name as a library
  const userSameName = `#:module (dup-mod)
#:import { (prim) }
(export (#:values main))
(types)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int 0)
`;
  const resUserDup = await runWasiModule(
    compilerModule,
    encodeRequest([{ path: 'dup.yaspl', source: dupLib }], userSameName),
  );
  assert.equal(resUserDup.exitCode, 0);
  const respUserDup = decodeResponse(resUserDup.stdout);
  assert.equal(respUserDup.ok, false);
  assert.ok(respUserDup.error.length > 0, 'expected duplicate user/lib module error');

  // 5c: Library parse error
  const resLibParse = await runWasiModule(
    compilerModule,
    encodeRequest([{ path: 'bad-lib.yaspl', source: '#:module (bad-lib' }], validUser),
  );
  assert.equal(resLibParse.exitCode, 0);
  const respLibParse = decodeResponse(resLibParse.stdout);
  assert.equal(respLibParse.ok, false);
  assert.ok(respLibParse.error.includes('bad-lib.yaspl'), `unexpected lib parse err: ${respLibParse.error}`);

  // 5d: Library compile error
  const badLibCompile = `#:module (bad-comp)
#:import { (prim) }
(export (#:values x))
(types)
(define (x) : Int #"not-an-int")
`;
  const resLibComp = await runWasiModule(
    compilerModule,
    encodeRequest([{ path: 'bad-comp.yaspl', source: badLibCompile }], validUser),
  );
  assert.equal(resLibComp.exitCode, 0);
  const respLibComp = decodeResponse(resLibComp.stdout);
  assert.equal(respLibComp.ok, false);
  assert.ok(respLibComp.error.length > 0, 'expected library compile error');

  // 5e: Import resolution error
  const badImportSrc = `#:module (bad-imp)
#:import { (nonexistent-mod) (prim) }
(export (#:values main))
(types)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int 0)
`;
  const resBadImport = await runWasiModule(compilerModule, encodeRequest([], badImportSrc));
  assert.equal(resBadImport.exitCode, 0);
  const respBadImport = decodeResponse(resBadImport.stdout);
  assert.equal(respBadImport.ok, false);
  assert.ok(respBadImport.error.length > 0, 'expected import resolution error');

  // 5f: Unknown type error
  const badTypeRefSrc = `#:module (bad-type-ref)
#:import { (prim) }
(export (#:values main))
(types)
(define (f [x : NoSuchType]) : Int 0)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int 0)
`;
  const resBadTypeRef = await runWasiModule(compilerModule, encodeRequest([], badTypeRefSrc));
  assert.equal(resBadTypeRef.exitCode, 0);
  const respBadTypeRef = decodeResponse(resBadTypeRef.stdout);
  assert.equal(respBadTypeRef.ok, false);
  assert.ok(respBadTypeRef.error.length > 0, 'expected unknown type error');

  // 5g: Empty user_src
  const resEmptySrc = await runWasiModule(compilerModule, encodeRequest([], ''));
  assert.equal(resEmptySrc.exitCode, 0);
  const respEmptySrc = decodeResponse(resEmptySrc.stdout);
  assert.equal(respEmptySrc.ok, false);
  assert.ok(respEmptySrc.error.length > 0, 'expected error for empty user_src');

  // 5h: Invalid UTF-8 bytes in user_src (truncated 2/3/4-byte, overlongs, surrogates, > U+10FFFF)
  for (const badBuf of [
    Buffer.from([0x80]),
    Buffer.concat([Buffer.from('#:module (a)\n', 'utf8'), Buffer.from([0x80])]),
    Buffer.from([0xc2]), // truncated 2-byte at EOF
    Buffer.concat([Buffer.from('#:module (a)\n', 'utf8'), Buffer.from([0xdf])]), // truncated 2-byte at EOF
    Buffer.from([0xe2, 0x82]), // truncated 3-byte at EOF
    Buffer.from([0xf0, 0x9f, 0x9a]), // truncated 4-byte at EOF
    Buffer.from([0xc0, 0xaf]), // overlong 2-byte
    Buffer.from([0xe0, 0x80, 0xaf]), // overlong 3-byte
    Buffer.from([0xf0, 0x80, 0x80, 0xaf]), // overlong 4-byte
    Buffer.from([0xed, 0xa0, 0x80]), // UTF-16 high surrogate
    Buffer.from([0xed, 0xbf, 0xbf]), // UTF-16 low surrogate
    Buffer.from([0xf4, 0x90, 0x80, 0x80]), // > U+10FFFF
    Buffer.from([0xff, 0xfe, 0x00, 0x80, 0x28]),
  ]) {
    const resUtf8 = await runWasiModule(compilerModule, encodeRequest([], badBuf));
    assert.equal(resUtf8.exitCode, 0, 'invalid UTF-8 must not trap compiler.wasm');
    const respUtf8 = decodeResponse(resUtf8.stdout);
    assert.equal(respUtf8.ok, false);
    assert.ok(respUtf8.error.length > 0, 'expected error message for invalid UTF-8');
    assert.equal(respUtf8.wasm.length, 0);
  }

  // Valid U+10FFFF (F4 8F BF BF) in comment must compile cleanly
  const validMaxUtf8 = Buffer.concat([
    Buffer.from(';; ', 'utf8'),
    Buffer.from([0xf4, 0x8f, 0xbf, 0xbf]),
    Buffer.from('\n', 'utf8'),
    Buffer.from(validUser, 'utf8'),
  ]);
  const resValidMaxUtf8 = await runWasiModule(compilerModule, encodeRequest([], validMaxUtf8));
  assert.equal(resValidMaxUtf8.exitCode, 0);
  const respValidMaxUtf8 = decodeResponse(resValidMaxUtf8.stdout);
  assert.equal(respValidMaxUtf8.ok, true, `valid U+10FFFF should succeed, got error: ${respValidMaxUtf8.error}`);

  // 5i: Invalid UTF-8 bytes in lib src and lib path
  const resLibUtf8 = await runWasiModule(
    compilerModule,
    encodeRequest([{ path: 'bad-utf8.yaspl', source: Buffer.from([0xff, 0xfe]) }], validUser),
  );
  assert.equal(resLibUtf8.exitCode, 0);
  const respLibUtf8 = decodeResponse(resLibUtf8.stdout);
  assert.equal(respLibUtf8.ok, false);
  assert.ok(respLibUtf8.error.includes('bad-utf8.yaspl'));

  for (const [badPath, libSrc] of [
    [Buffer.from([0xff, 0xfe]), validUser],
    [Buffer.from([0xc2]), '#:module (broken'],
  ]) {
    const resBadPath = await runWasiModule(
      compilerModule,
      encodeRequest([{ path: badPath, source: libSrc }], validUser),
    );
    assert.equal(resBadPath.exitCode, 0, 'invalid UTF-8 LibSource.path must not trap');
    const respBadPath = decodeResponse(resBadPath.stdout);
    assert.equal(respBadPath.ok, false);
    assert.ok(respBadPath.error.length > 0, 'expected error for invalid UTF-8 LibSource.path');
    assert.ok(!respBadPath.error.includes('\uFFFD'), 'error must be valid UTF-8 without replacement chars');
  }

  console.log('PASS Test 5: adversarial compiler pipeline & UTF-8 edge cases');
}
