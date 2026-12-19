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
const compiler = path.join(runfilesDir, workspace, 'libraries/prim-language/prim-language-compiler');
const libCompiler = path.join(
  runfilesDir,
  workspace,
  'libraries/prim-language/prim-language-library-compiler',
);
const emitter = path.join(runfilesDir, workspace, 'libraries/prim-language/prim-to-wasm-test');
const linker = path.join(runfilesDir, workspace, 'libraries/linker');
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

function runTool(exe, args, label) {
  const res = spawnSync(exe, args, { encoding: null, maxBuffer: 64 * 1024 * 1024 });
  assert.equal(res.error, undefined, `Failed to spawn ${label}: ${res.error}`);
  assert.equal(res.signal, null, `${label} killed by signal: ${res.signal}`);
  assert.equal(
    res.status,
    0,
    `${label} failed (exit ${res.status}): ${res.stderr.toString('utf8')}`,
  );
  return res;
}

function validateWasmObject(objBytes, label) {
  assert.ok(WebAssembly.validate(objBytes), `[${label}] object WebAssembly.validate failed`);
  const mod = new WebAssembly.Module(objBytes);
  const linking = WebAssembly.Module.customSections(mod, 'linking');
  assert.equal(linking.length, 1, `[${label}] expected 1 linking section, found ${linking.length}`);
}

function compilePrimObj(toolExe, name, src) {
  const srcFile = path.join(tmpDir, `${name}.prim`);
  const objFile = path.join(tmpDir, `${name}.o`);
  fs.writeFileSync(srcFile, src, 'utf8');
  runTool(toolExe, ['wasm', srcFile, objFile], `compile ${name}`);
  const objBytes = fs.readFileSync(objFile);
  validateWasmObject(objBytes, name);
  return objFile;
}

function linkWasm(name, objFiles) {
  const wasmFile = path.join(tmpDir, `${name}.wasm`);
  runTool(linker, ['wasm', wasmFile, ...objFiles], `link ${name}`);
  const bytes = fs.readFileSync(wasmFile);
  assert.ok(WebAssembly.validate(bytes), `[${name}] linked WebAssembly.validate failed`);
  return { wasmFile, bytes };
}

function compileAndLinkPrim(name, src) {
  const objFile = compilePrimObj(compiler, name, src);
  return linkWasm(name, [objFile]);
}

function runWasiFileCase({
  name,
  wasmFile,
  args = [],
  expectedExit,
  expectedStdout = '',
  expectedStderr = '',
}) {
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
  const wantOut = Buffer.isBuffer(expectedStdout) ? expectedStdout : Buffer.from(expectedStdout, 'utf8');
  const wantErr = Buffer.isBuffer(expectedStderr) ? expectedStderr : Buffer.from(expectedStderr, 'utf8');
  assert.ok(
    Buffer.compare(res.stdout, wantOut) === 0,
    `[${name}] stdout mismatch: expected ${wantOut.toString('hex')}, got ${res.stdout.toString('hex')}`,
  );
  assert.ok(
    Buffer.compare(res.stderr, wantErr) === 0,
    `[${name}] stderr mismatch: expected ${wantErr.toString('hex')}, got ${res.stderr.toString('hex')}`,
  );
  console.log(`PASS [${name}]: exit=${res.status}`);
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
  runWasiFileCase({ name, wasmFile, args, expectedExit, expectedStdout, expectedStderr });
}

async function runTrapBytesCase(name, bytes, expectedSubstr, args = []) {
  assert.ok(WebAssembly.validate(bytes), `[${name}] WebAssembly.validate failed`);
  const devNullFd = fs.openSync('/dev/null', 'r');
  try {
    const wasi = new WASI({
      version: 'preview1',
      returnOnExit: true,
      args: [`${name}.wasm`, ...args],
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

async function runTrapCase(name, expectedSubstr) {
  const { bytes } = emitWasm(name);
  await runTrapBytesCase(name, bytes, expectedSubstr);
}

const MEMORY_EDGE_SRC = `
(module mem_edge
  (types)
  (define (main [argc : int64]) : int64
    (def i64_min (- (- 0 #x7FFFFFFFFFFFFFFF) 1))
    (def neg1 (- 0 1))

    ; Unaligned int64 at odd address 1025
    (def unal (cast (refine-pointer int64) (cast int64->pointer 1025)))
    (ptr-set! unal #x0123456789ABCDEF)
    (if (!= (ptr-ref unal) #x0123456789ABCDEF) (then (return 1)) (else))
    (ptr-set! unal i64_min)
    (if (!= (ptr-ref unal) i64_min) (then (return 2)) (else))
    (ptr-set! unal neg1)
    (if (!= (ptr-ref unal) neg1) (then (return 3)) (else))

    ; (array-index (pointer int64) ...), (pointer (pointer int64)), and stride-8 array-index types
    (def v0 (cast (refine-pointer int64) (cast int64->pointer 1300)))
    (def v1 (cast (refine-pointer int64) (cast int64->pointer 1308)))
    (ptr-set! v0 777)
    (ptr-set! v1 888)
    (def parr (cast (refine-pointer (array (pointer int64))) (cast int64->pointer 1320)))
    (ptr-set! (array-index (pointer int64) parr 0) v0)
    (ptr-set! (array-index (pointer int64) parr 1) v1)
    (if (!= (ptr-ref (ptr-ref (array-index (pointer int64) parr 0))) 777) (then (return 4)) (else))
    (def pp (cast (refine-pointer (pointer int64)) (cast int64->pointer 1360)))
    (ptr-set! pp v1)
    (if (!= (ptr-ref (ptr-ref pp)) 888) (then (return 5)) (else))

    (def bp (cast (refine-pointer (array boolean)) (cast int64->pointer 1400)))
    (ptr-set! (array-index boolean bp 0) (= 0 0))
    (ptr-set! (array-index boolean bp 1) (= 0 1))
    (if (!= (- (cast pointer->int64 (cast (unrefine-pointer boolean) (array-index boolean bp 1)))
               (cast pointer->int64 (cast (unrefine-pointer boolean) (array-index boolean bp 0)))) 8)
      (then (return 6))
      (else))
    (if (ptr-ref (array-index boolean bp 0)) (then) (else (return 7)))
    (if (ptr-ref (array-index boolean bp 1)) (then (return 8)) (else))

    (def p8cell (cast (refine-pointer int8) (cast int64->pointer 1200)))
    (ptr-set! p8cell (cast int64->int8 #x42))
    (def p8arr (cast (refine-pointer (array (pointer int8))) (cast int64->pointer 1440)))
    (ptr-set! (array-index (pointer int8) p8arr 0) p8cell)
    (if (!= (cast int8->int64 (ptr-ref (ptr-ref (array-index (pointer int8) p8arr 0)))) #x42)
      (then (return 9))
      (else))

    (def up (cast (refine-pointer (array undetermined-pointer)) (cast int64->pointer 1472)))
    (ptr-set! (array-index undetermined-pointer up 1) (cast int64->pointer 8192))
    (if (!= (cast pointer->int64 (ptr-ref (array-index undetermined-pointer up 1))) 8192)
      (then (return 10))
      (else))

    ; Valid 64 KiB linear-memory boundary access at [65528..65535]
    (def edge64 (cast (refine-pointer int64) (cast int64->pointer 65528)))
    (def edge8 (cast (refine-pointer int8) (cast int64->pointer 65535)))
    (ptr-set! edge64 #x1122334455667788)
    (if (!= (cast int8->int64 (ptr-ref edge8)) #x11) (then (return 11)) (else))
    (ptr-set! edge8 (cast int64->int8 #xAB))
    (if (!= (ptr-ref edge64) #xAB22334455667788) (then (return 12)) (else))
    (return 0)))
`;

const SIGNED_DIV_WRAP_HEX64_SRC = `
(module signed_div_wrap_hex64
  (types)
  (define (main [argc : int64]) : int64
    (def i64_max #x7FFFFFFFFFFFFFFF)
    (def i64_min (- (- 0 #x7FFFFFFFFFFFFFFF) 1))
    (def neg1 (- 0 1))

    ; Signed / all 4 sign combinations & two's-complement wraparound
    (if (!= (/ 7 2) 3) (then (return 1)) (else))
    (if (!= (/ (- 0 7) 2) (- 0 3)) (then (return 2)) (else))
    (if (!= (/ 7 (- 0 2)) (- 0 3)) (then (return 3)) (else))
    (if (!= (/ (- 0 7) (- 0 2)) 3) (then (return 4)) (else))
    (if (!= (/ 0 (- 0 5)) 0) (then (return 5)) (else))
    (if (!= (/ neg1 2) 0) (then (return 6)) (else))
    (if (!= (/ i64_min 2) (- 0 #x4000000000000000)) (then (return 7)) (else))
    (if (!= (+ i64_max 1) i64_min) (then (return 8)) (else))
    (if (!= (- i64_min 1) i64_max) (then (return 9)) (else))
    (if (!= (- 0 i64_min) i64_min) (then (return 10)) (else))
    (if (!= (* i64_max 2) (- 0 2)) (then (return 11)) (else))

    ; Direct >= 2^63 hex literals & signed comparisons
    (if (!= #x8000000000000000 i64_min) (then (return 12)) (else))
    (if (!= #xFFFFFFFFFFFFFFFF neg1) (then (return 13)) (else))
    (if (< #x8000000000000000 0) (then) (else (return 14)))
    (if (< #x8000000000000000 #xFFFFFFFFFFFFFFFF) (then) (else (return 15)))

    ; 64-bit boolean truthiness via pointer with low 32 bits == 0
    (def p64 (cast (refine-pointer int64) (cast int64->pointer 1024)))
    (def pb (cast (refine-pointer boolean) (cast int64->pointer 1024)))
    (ptr-set! p64 #x0000000100000000)
    (def b64 (ptr-ref pb))
    (if b64 (then) (else (return 16)))
    (def iters 0)
    (while b64
      (set! iters (+ iters 1))
      (set! b64 (= 0 1)))
    (if (!= iters 1) (then (return 17)) (else))
    (return 0)))
`;

const WRITE_EDGE_AND_ERRNO_SRC = `
(module write_edge_errno
  (types)
  (define (main [argc : int64]) : int64
    (def ba (cast (refine-pointer (array int8)) (cast int64->pointer 2048)))
    (ptr-set! (array-index int8 ba 0) (cast int64->int8 #x41))
    (ptr-set! (array-index int8 ba 1) (cast int64->int8 #x00))
    (ptr-set! (array-index int8 ba 2) (cast int64->int8 #x80))
    (ptr-set! (array-index int8 ba 3) (cast int64->int8 #xFF))
    (ptr-set! (array-index int8 ba 4) (cast int64->int8 #x0A))

    (def bb (cast (refine-pointer (array int8)) (cast int64->pointer 2100)))
    (ptr-set! (array-index int8 bb 0) (cast int64->int8 #x4F))
    (ptr-set! (array-index int8 bb 1) (cast int64->int8 #x4B))
    (ptr-set! (array-index int8 bb 2) (cast int64->int8 #x0A))

    (def bc (cast (refine-pointer (array int8)) (cast int64->pointer 2200)))
    (ptr-set! (array-index int8 bc 0) (cast int64->int8 #x45))
    (ptr-set! (array-index int8 bc 1) (cast int64->int8 #x52))
    (ptr-set! (array-index int8 bc 2) (cast int64->int8 #x52))
    (ptr-set! (array-index int8 bc 3) (cast int64->int8 #x0A))

    (if (!= (syscall write 1 ba 0) 0) (then (return 1)) (else))
    (if (!= (syscall write 1 ba 5) 5) (then (return 2)) (else))
    (if (!= (syscall write 1 bb 3) 3) (then (return 3)) (else))
    (if (!= (cast int8->int64 (ptr-ref (array-index int8 ba 3))) #xFF) (then (return 4)) (else))
    (if (!= (syscall write 2 bc 4) 4) (then (return 5)) (else))

    ; Invalid fd, negative len, OOB buffer, and straddling buffer return negative errno without trapping
    (def b_oob (cast (refine-pointer (array int8)) (cast int64->pointer 70000)))
    (def b_straddle (cast (refine-pointer (array int8)) (cast int64->pointer 65534)))
    (if (>= (syscall write 99 bb 3) 0) (then (return 6)) (else))
    (if (>= (syscall write (- 0 1) bb 3) 0) (then (return 7)) (else))
    (if (>= (syscall write 1 ba (- 0 1)) 0) (then (return 8)) (else))
    (if (>= (syscall write 1 b_oob 4) 0) (then (return 9)) (else))
    (if (>= (syscall write 1 b_straddle 4) 0) (then (return 10)) (else))
    (if (>= (syscall write 1 b_oob 0) 0) (then (return 11)) (else))
    (if (!= (syscall write #x100000001 bb 3) (- 0 8)) (then (return 12)) (else))
    (if (!= (syscall write 1 bb (- 0 1)) (- 0 28)) (then (return 13)) (else))
    (if (!= (syscall write 1 bb #x100000001) (- 0 28)) (then (return 14)) (else))
    (def b_wrap (cast (refine-pointer (array int8)) (cast int64->pointer #x100000000)))
    (if (!= (syscall write 1 b_wrap 3) (- 0 28)) (then (return 15)) (else))
    (if (!= (syscall write (- 0 1) bb 3) (- 0 8)) (then (return 16)) (else))
    (if (!= (syscall write #x100000000 bb 3) (- 0 8)) (then (return 17)) (else))
    (if (!= (syscall write 1 bb #x100000000) (- 0 28)) (then (return 18)) (else))
    (if (!= (syscall write 1 b_wrap 0) (- 0 28)) (then (return 19)) (else))
    (return 0)))
`;

const NESTED_WRITE_ALL_SRC = `
(module nested_write_all
  (types)
  (define (main [argc : int64]) : int64
    (def b1 (cast (refine-pointer (array int8)) (cast int64->pointer 1024)))
    (def b2 (cast (refine-pointer (array int8)) (cast int64->pointer 1056)))
    (ptr-set! (array-index int8 b1 0) (cast int64->int8 65))
    (ptr-set! (array-index int8 b1 1) (cast int64->int8 66))
    (ptr-set! (array-index int8 b1 2) (cast int64->int8 67))
    (ptr-set! (array-index int8 b2 0) (cast int64->int8 120))
    (ptr-set! (array-index int8 b2 1) (cast int64->int8 121))
    (ptr-set! (array-index int8 b2 2) (cast int64->int8 122))

    (def n1 (syscall write 1 b1 (syscall write 1 b2 3)))
    (def n2 (syscall write (syscall write 1 b2 1) b1 2))
    (def n3
      (syscall write 1
        (cast (refine-pointer (array int8))
          (cast int64->pointer (+ 1056 (- (syscall write 1 b2 1) 1))))
        2))
    (return (+ (+ n1 n2) (+ n3 (- argc 1))))))
`;

const EXIT_AND_ARGC_SRC = `
(module exit_and_argc
  (types)
  (define (id [v : int64]) : int64
    (return v))
  (define (helper_exit [code : int64]) : int64
    (def i 0)
    (while (< i 5)
      (if (= i 2) (then (def _ (syscall exit code))) (else))
      (set! i (+ i 1)))
    (return 99))
  (define (main [argc : int64]) : int64
    (def buf (cast (refine-pointer (array int8)) (cast int64->pointer 1024)))
    (def slot (cast (refine-pointer int64) (cast int64->pointer 1040)))
    (if (= argc 999) (then (def _ (syscall exit 111))) (else))
    (if (= argc 1) (then (return (call helper_exit 77))) (else))
    (if (= argc 2) (then (def _ (syscall exit 256))) (else))
    (if (= argc 3) (then (def _ (syscall exit (- 0 1)))) (else))
    (if (= argc 4) (then (return (+ 10 (syscall exit 11)))) (else))
    (if (= argc 5) (then (return (call id (syscall exit 12)))) (else))
    (if (= argc 6) (then (def x 0) (set! x (syscall exit 13)) (return x)) (else))
    (if (= argc 7) (then (ptr-set! slot (syscall exit 14)) (return 99)) (else))
    (if (= argc 8) (then (if (= (syscall exit 15) 0) (then (return 98)) (else (return 97)))) (else))
    (if (= argc 9) (then (while (= (syscall exit 16) 0) (def _l 0)) (return 96)) (else))
    (return (syscall write 1 buf (syscall exit 17)))))
`;

const LIB_A_SRC = `
(module prim_lib_a
  (types)
  (define (emit_a [addr : int64]) : int64
    (def buf (cast (refine-pointer (array int8)) (cast int64->pointer addr)))
    (ptr-set! (array-index int8 buf 0) (cast int64->int8 65))
    (ptr-set! (array-index int8 buf 1) (cast int64->int8 66))
    (return (syscall write 1 buf 2))))
`;

const LIB_B_SRC = `
(module prim_lib_b
  (types)
  (define (weighted8 [a : int64] [b : int64] [c : int64] [d : int64]
                     [e : int64] [f : int64] [g : int64] [h : int64]) : int64
    (return (+ (+ (+ (* a 1) (* b 2)) (+ (* c 3) (* d 4)))
               (+ (+ (* e 5) (* f 6)) (+ (* g 7) (* h 8))))))
  (define (fib [n : int64]) : int64
    (if (<= n 1) (then (return n)) (else (return (+ (call fib (- n 1)) (call fib (- n 2)))))))
  (define (emit_b [addr : int64]) : int64
    (if (!= (call weighted8 1 2 3 4 5 6 7 8) 204) (then (return 91)) (else))
    (if (!= (call fib 10) 55) (then (return 92)) (else))
    (def buf (cast (refine-pointer (array int8)) (cast int64->pointer addr)))
    (ptr-set! (array-index int8 buf 0) (cast int64->int8 (+ (cast int8->int64 (ptr-ref (array-index int8 buf 0))) 2)))
    (ptr-set! (array-index int8 buf 1) (cast int64->int8 (+ (cast int8->int64 (ptr-ref (array-index int8 buf 1))) 2)))
    (return (syscall write 1 buf 2))))
`;

const CLI_TRAP_CASES = [
  ['trap_div_zero', '(module t1 (types) (define (main [argc : int64]) : int64 (return (/ 10 (- argc argc)))))', 'divide by zero'],
  ['trap_div_overflow', '(module t2 (types) (define (main [argc : int64]) : int64 (return (/ (- (- 0 #x7FFFFFFFFFFFFFFF) 1) (- 0 argc)))))', 'divide result unrepresentable'],
  ['trap_empty_body', '(module t4 (types) (define (f) : int64) (define (main [argc : int64]) : int64 (return (call f))))', 'unreachable'],
  ['trap_oob_load8', '(module t5 (types) (define (main [argc : int64]) : int64 (return (ptr-ref (cast (refine-pointer int64) (cast int64->pointer 65529))))))', 'out of bounds'],
  ['trap_oob_load1', '(module t6 (types) (define (main [argc : int64]) : int64 (return (cast int8->int64 (ptr-ref (cast (refine-pointer int8) (cast int64->pointer 65536)))))))', 'out of bounds'],
  ['trap_oob_store8', '(module t7 (types) (define (main [argc : int64]) : int64 (ptr-set! (cast (refine-pointer int64) (cast int64->pointer 65529)) 1) (return 0)))', 'out of bounds'],
  ['trap_oob_store1', '(module t8 (types) (define (main [argc : int64]) : int64 (ptr-set! (cast (refine-pointer int8) (cast int64->pointer 65536)) (cast int64->int8 1)) (return 0)))', 'out of bounds'],
];

try {
  // Upstream PR #84 cases
  runWasiCase({ name: 'write_stdout', expectedExit: 5, expectedStdout: 'hello' });
  runWasiCase({ name: 'nested_write', expectedExit: 4, expectedStdout: 'abcdabcd' });
  runWasiCase({ name: 'mem_packed', expectedExit: 42 });
  runWasiCase({ name: 'casts_trunc', expectedExit: 43 });
  runWasiCase({ name: 'binops_runtime', expectedExit: 42 });
  runWasiCase({ name: 'while_local_and_shadow', expectedExit: 42 });
  runWasiCase({ name: 'non_first_int8_main', args: ['a', 'b'], expectedExit: 13 });
  runWasiCase({ name: 'multi_lib_write', expectedExit: 2, expectedStdout: 'AB' });
  await runTrapCase('trap_fallthrough', 'unreachable');

  // Additional CLI compiler + linker edge, syscall, memory, library-linking, and trap cases
  runWasiFileCase({
    name: 'memory_edge',
    wasmFile: compileAndLinkPrim('memory_edge', MEMORY_EDGE_SRC).wasmFile,
    expectedExit: 0,
  });
  runWasiFileCase({
    name: 'signed_div_wrap_hex64',
    wasmFile: compileAndLinkPrim('signed_div_wrap_hex64', SIGNED_DIV_WRAP_HEX64_SRC).wasmFile,
    expectedExit: 0,
  });
  runWasiFileCase({
    name: 'write_edge_and_errno',
    wasmFile: compileAndLinkPrim('write_edge_and_errno', WRITE_EDGE_AND_ERRNO_SRC).wasmFile,
    expectedExit: 0,
    expectedStdout: Buffer.from('410080ff0a4f4b0a', 'hex'),
    expectedStderr: Buffer.from('ERR\n', 'utf8'),
  });
  runWasiFileCase({
    name: 'nested_write_all_positions',
    wasmFile: compileAndLinkPrim('nested_write_all_positions', NESTED_WRITE_ALL_SRC).wasmFile,
    expectedExit: 7,
    expectedStdout: 'xyzABCxABxxy',
  });

  const argcBin = compileAndLinkPrim(
    'argc_check',
    '(module argc_check (types) (define (main [argc : int64]) : int64 (return argc)))',
  ).wasmFile;
  runWasiFileCase({ name: 'argc_0', wasmFile: argcBin, args: [], expectedExit: 1 });
  runWasiFileCase({ name: 'argc_1', wasmFile: argcBin, args: ['one'], expectedExit: 2 });
  runWasiFileCase({
    name: 'argc_5',
    wasmFile: argcBin,
    args: ['a', 'b', 'c', 'd', 'e'],
    expectedExit: 6,
  });

  const exitBin = compileAndLinkPrim('exit_and_argc', EXIT_AND_ARGC_SRC).wasmFile;
  const exitCases = [
    ['helper_while', [], 77],
    ['wrap_256', ['1'], 0],
    ['wrap_neg1', ['1', '2'], 255],
    ['expr_binop', ['1', '2', '3'], 11],
    ['expr_call', ['1', '2', '3', '4'], 12],
    ['expr_set', ['1', '2', '3', '4', '5'], 13],
    ['expr_ptr_set', ['1', '2', '3', '4', '5', '6'], 14],
    ['expr_if', ['1', '2', '3', '4', '5', '6', '7'], 15],
    ['expr_while', ['1', '2', '3', '4', '5', '6', '7', '8'], 16],
    ['expr_write_arg', ['1', '2', '3', '4', '5', '6', '7', '8', '9'], 17],
  ];
  for (const [label, args, code] of exitCases) {
    runWasiFileCase({ name: `exit_${label}`, wasmFile: exitBin, args, expectedExit: code });
  }

  const callerRes = runTool(emitter, ['emit_multi_lib_caller'], 'emit_multi_lib_caller');
  validateWasmObject(callerRes.stdout, 'multi_lib_caller');
  const callerObj = path.join(tmpDir, 'caller.o');
  fs.writeFileSync(callerObj, callerRes.stdout);
  const libAObj = compilePrimObj(libCompiler, 'prim_lib_a', LIB_A_SRC);
  const libBObj = compilePrimObj(libCompiler, 'prim_lib_b', LIB_B_SRC);
  const linkedMulti = linkWasm('prim_library_cli_multi_link', [callerObj, libAObj, libBObj]);
  runWasiFileCase({
    name: 'prim_library_cli_multi_link',
    wasmFile: linkedMulti.wasmFile,
    expectedExit: 4,
    expectedStdout: 'ABCD',
  });

  for (const [name, src, expectedSubstr] of CLI_TRAP_CASES) {
    const { bytes } = compileAndLinkPrim(name, src);
    await runTrapBytesCase(name, bytes, expectedSubstr);
  }

  // Unsupported ABI rejection (fail-fast without panicking)
  const dummySrc = path.join(tmpDir, 'dummy_yasplos.prim');
  const dummyOut = path.join(tmpDir, 'dummy_yasplos.o');
  fs.writeFileSync(dummySrc, '(module dummy (types) (define (main [argc : int64]) : int64 (return argc)))', 'utf8');
  for (const [label, exe] of [
    ['prim-language-compiler', compiler],
    ['prim-language-library-compiler', libCompiler],
  ]) {
    const res = spawnSync(exe, ['yasplos', dummySrc, dummyOut], { encoding: 'utf8' });
    assert.equal(res.error, undefined, `Failed to spawn ${label}: ${res.error}`);
    assert.equal(res.signal, null, `${label} killed by signal: ${res.signal}`);
    assert.equal(res.status, 1, `[${label}] expected exit 1 for yasplos, got ${res.status}`);
    assert.ok(
      res.stderr.includes('yasplos-abi is not supported'),
      `[${label}] unexpected stderr for yasplos: ${JSON.stringify(res.stderr)}`,
    );
    console.log(`PASS [${label} rejects yasplos]: exit=${res.status}`);
  }

  for (const [tool, exe, args] of [
    ['prim-language-compiler', compiler, ['bogus', 'ignored.prim', path.join(tmpDir, 'ignored.o')]],
    [
      'prim-language-library-compiler',
      libCompiler,
      ['bogus', 'ignored.prim', path.join(tmpDir, 'ignored-lib.o')],
    ],
    ['linker', linker, ['bogus', path.join(tmpDir, 'ignored.wasm')]],
  ]) {
    const res = spawnSync(exe, args, { encoding: null, maxBuffer: 1024 * 1024 });
    assert.equal(res.error, undefined, `Failed to spawn ${tool}: ${res.error}`);
    assert.equal(res.signal, null, `${tool} killed by signal: ${res.signal}`);
    assert.equal(res.status, 1, `${tool} expected exit 1 on bogus abi, got ${res.status}`);
    assert.equal(res.stderr.toString('utf8'), 'Unknown abi: bogus\n');
  }

  const corruptObj = path.join(tmpDir, 'corrupt.o');
  fs.writeFileSync(corruptObj, Buffer.from('not-wasm'));
  const corruptRes = spawnSync(
    linker,
    ['wasm', path.join(tmpDir, 'corrupt.wasm'), corruptObj],
    { encoding: null, maxBuffer: 1024 * 1024 },
  );
  assert.equal(corruptRes.error, undefined, `Failed to spawn linker: ${corruptRes.error}`);
  assert.equal(corruptRes.signal, null, `linker killed by signal: ${corruptRes.signal}`);
  assert.equal(corruptRes.status, 1, `linker expected exit 1 on corrupt object`);
  const corruptStderr = corruptRes.stderr.toString('utf8');
  assert.match(corruptStderr, /corrupt\.o:/);
  assert.ok(corruptStderr.endsWith('\n'), `Expected trailing newline in stderr: ${corruptStderr}`);
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
