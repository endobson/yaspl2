import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { after, before, describe, it } from 'node:test';
import { pathToFileURL } from 'node:url';
import { Worker } from 'node:worker_threads';

function resolveRunfile(relPath) {
  const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
  if (!runfilesDir) {
    throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
  }
  const workspace = process.env.TEST_WORKSPACE || '_main';
  return path.join(runfilesDir, workspace, relPath);
}

const compilerWasmPath = resolveRunfile('tools/live-runtime/compiler.wasm');
const stdlibBinPath = resolveRunfile('tools/live-runtime/stdlib.bin');
const protocolJsPath = resolveRunfile('tools/live-runtime/web/protocol.js');
const wasiJsPath = resolveRunfile('tools/live-runtime/web/wasi.js');
const workerJsPath = resolveRunfile('tools/live-runtime/web/worker.js');
const runtimeJsPath = resolveRunfile('tools/live-runtime/web/runtime.js');

const { decodeResponse, encodeRequest } = await import(pathToFileURL(protocolJsPath).href);
const { WasiExit, runWasi } = await import(pathToFileURL(wasiJsPath).href);
const { CancelledError, createWorkerRuntime } = await import(pathToFileURL(runtimeJsPath).href);

const compilerWasmBytes = new Uint8Array(fs.readFileSync(compilerWasmPath));
const stdlibBytes = new Uint8Array(fs.readFileSync(stdlibBinPath));
const compilerModule = await WebAssembly.compile(compilerWasmBytes);

let tmpDir = null;
let workerShimUrl = null;

before(() => {
  tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'wasi-and-worker-test-'));
  const workerShimPath = path.join(tmpDir, 'node-worker-shim.mjs');
  fs.writeFileSync(
    workerShimPath,
    `import { parentPort, workerData } from 'node:worker_threads';
import { pathToFileURL } from 'node:url';

const { createWorkerHandler } = await import(pathToFileURL(workerData.workerJsPath).href);
const handler = createWorkerHandler((msg) => parentPort.postMessage(msg));
parentPort.on('message', (msg) => {
  void handler(msg);
});
`,
  );
  workerShimUrl = pathToFileURL(workerShimPath);
});

after(() => {
  if (tmpDir) {
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
});

function buildWasiFsStubProbeWasm() {
  // Minimal Wasm module calling all 5 WASI FS stubs and returning 0 iff their
  // errno codes match [EBADF(8), EBADF(8), ENOSYS(52), ENOSYS(52), ENOSYS(52)],
  // otherwise exiting via proc_exit(100 + idx). Also verifies proc_exit(-1) unsigned masking
  // separately via helper or explicit Wasm below.
  function uleb(n) {
    const out = [];
    let v = n >>> 0;
    do {
      let b = v & 0x7f;
      v >>>= 7;
      if (v !== 0) b |= 0x80;
      out.push(b);
    } while (v !== 0);
    return out;
  }
  function str(s) {
    const b = Array.from(Buffer.from(s, 'utf8'));
    return [...uleb(b.length), ...b];
  }
  function sec(id, body) {
    return [id, ...uleb(body.length), ...body];
  }
  function fnType(params, results) {
    return [0x60, ...uleb(params.length), ...params, ...uleb(results.length), ...results];
  }
  const I32 = 0x7f;
  const I64 = 0x7e;

  const types = [
    ...uleb(5),
    ...fnType([I32], []),
    ...fnType([I32, I32], [I32]),
    ...fnType([I32, I32, I32], [I32]),
    ...fnType([I32, I32, I32, I32, I32, I64, I64, I32, I32], [I32]),
    ...fnType([], []),
  ];

  const imports = [
    ...uleb(6),
    ...str('wasi_snapshot_preview1'), ...str('proc_exit'), 0x00, ...uleb(0),
    ...str('wasi_snapshot_preview1'), ...str('fd_prestat_get'), 0x00, ...uleb(1),
    ...str('wasi_snapshot_preview1'), ...str('fd_prestat_dir_name'), 0x00, ...uleb(2),
    ...str('wasi_snapshot_preview1'), ...str('path_open'), 0x00, ...uleb(3),
    ...str('wasi_snapshot_preview1'), ...str('path_unlink_file'), 0x00, ...uleb(2),
    ...str('wasi_snapshot_preview1'), ...str('path_create_directory'), 0x00, ...uleb(2),
  ];

  const functions = [...uleb(1), ...uleb(4)];
  const memories = [...uleb(1), 0x00, ...uleb(1)];
  const exports = [
    ...uleb(2),
    ...str('memory'), 0x02, ...uleb(0),
    ...str('_start'), 0x00, ...uleb(6),
  ];

  function checkCall(callInsts, expected, failCode) {
    return [
      ...callInsts,
      0x41, ...uleb(expected),
      0x47,
      0x04, 0x40,
        0x41, ...uleb(failCode),
        0x10, 0x00,
      0x0b,
    ];
  }

  const startBody = [
    ...uleb(0),
    ...checkCall([0x41, 3, 0x41, 0, 0x10, 1], 8, 101),
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 16, 0x10, 2], 8, 102),
    ...checkCall(
      [0x41, 3, 0x41, 0, 0x41, 0, 0x41, 1, 0x41, 0, 0x42, 0, 0x42, 0, 0x41, 0, 0x41, 16, 0x10, 3],
      52,
      103,
    ),
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 1, 0x10, 4], 52, 104),
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 1, 0x10, 5], 52, 105),
    0x41, 0, 0x10, 0,
    0x0b,
  ];
  const code = [...uleb(1), ...uleb(startBody.length), ...startBody];

  return new Uint8Array([
    0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
    ...sec(1, types),
    ...sec(2, imports),
    ...sec(3, functions),
    ...sec(5, memories),
    ...sec(7, exports),
    ...sec(10, code),
  ]);
}

function createNodeWorkerAdapter() {
  const worker = new Worker(workerShimUrl, {
    workerData: { workerJsPath },
  });
  return {
    postMessage(msg) {
      worker.postMessage(msg);
    },
    async terminate() {
      await worker.terminate();
    },
    subscribe(onMessage, onError) {
      worker.on('message', onMessage);
      worker.on('error', onError);
      return () => {
        worker.off('message', onMessage);
        worker.off('error', onError);
      };
    },
  };
}

async function compileWithJs(source) {
  const reqBytes = encodeRequest(stdlibBytes, source);
  const res = await runWasi(compilerModule, {
    stdin: reqBytes,
    args: ['compiler'],
    maxStdoutBytes: 32 * 1024 * 1024,
  });
  assert.equal(res.exitCode, 0, new TextDecoder().decode(res.stderr));
  return decodeResponse(res.stdout);
}

describe('browser WASI sandbox and Web Worker runtime', () => {
  it('enforces stdout/stderr capture limits, handles large stdin, traps, and WASI FS stubs', async () => {
    assert.equal(new WasiExit(-1).code, 0xFFFFFFFF);

    // 1. Bounded stdout & stderr truncation without hanging write-all-bytes
    const floodSrc = `#:module (flood)
#:import {
  (io)
  (prim)
}
(export (#:values main))
(types)

(define (repeat-write [n : Int] [b : Bytes] [p : OutputPort]) : Void
  (if (<= n 0)
      (void)
      (begin
        (write-all-bytes b p)
        (repeat-write (- n 1) b p))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (repeat-write 64 #"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" stdout)
    (repeat-write 64 #"err-line-0123456789abcdef0123456789abcdef0123456789abcdef0123456\\n" stderr)
    0))
`;
    const floodCompiled = await compileWithJs(floodSrc);
    assert.equal(floodCompiled.ok, true, floodCompiled.error);

    const streamedChunks = [];
    const floodRun = await runWasi(floodCompiled.wasm, {
      maxStdoutBytes: 512,
      maxStderrBytes: 256,
      onStdout(chunk, meta) {
        streamedChunks.push({ chunkLen: chunk.length, ...meta });
      },
    });
    assert.equal(floodRun.exitCode, 0);
    assert.equal(floodRun.stdout.length, 512);
    assert.equal(floodRun.stdoutTruncated, true);
    assert.equal(floodRun.stdoutTotalBytes, 4096);
    assert.equal(floodRun.stderr.length, 256);
    assert.equal(floodRun.stderrTruncated, true);
    assert.equal(floodRun.stderrTotalBytes, 4160);
    assert.ok(streamedChunks.some((entry) => entry.truncated === true));

    // 2. Large stdin (>64 KiB)
    const echoSrc = `#:module (echo-big)
#:import {
  (bytes)
  (io)
  (prim)
}
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int
  (begin
    (write-all-bytes (read-all-bytes i) o)
    0))
`;
    const echoCompiled = await compileWithJs(echoSrc);
    assert.equal(echoCompiled.ok, true, echoCompiled.error);
    const bigInput = 'X'.repeat(80 * 1024);
    const bigRun = await runWasi(echoCompiled.wasm, { stdin: bigInput });
    assert.equal(bigRun.exitCode, 0);
    assert.equal(new TextDecoder().decode(bigRun.stdout), bigInput);

    // 3. Panic trap + captured partial stdout/stderr
    const panicSrc = `#:module (panic-mod)
#:import {
  (io)
  (panic)
  (prim)
}
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int
  (begin
    (write-line #"partial-out" o)
    (panic/int #"intentional boom")))
`;
    const panicCompiled = await compileWithJs(panicSrc);
    assert.equal(panicCompiled.ok, true, panicCompiled.error);
    await assert.rejects(
      () => runWasi(panicCompiled.wasm),
      (err) => {
        assert.equal(err.name, 'WasiTrapError');
        assert.match(err.message, /intentional boom/);
        assert.equal(new TextDecoder().decode(err.stdout), 'partial-out\n');
        return true;
      },
    );

    // 4. All 5 WASI FS stubs return EBADF (8) / ENOSYS (52) without WebAssembly.LinkError
    const fsProbeWasm = buildWasiFsStubProbeWasm();
    assert.ok(WebAssembly.validate(fsProbeWasm), 'WASI FS probe wasm must validate');
    const fsProbeRes = await runWasi(fsProbeWasm);
    assert.equal(fsProbeRes.exitCode, 0);
  });

  it('streams output, preserves partialOutput on timeout/cancel, and respawns cleanly', async () => {
    const runtime = createWorkerRuntime({
      compilerModule,
      stdlibBytes,
      createWorker: createNodeWorkerAdapter,
    });

    const helloSrc = `#:module (hello)
#:import { (io) (prim) }
(export (#:values main))
(types)
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int
  (begin
    (write-line #"Hello from Yaspl in WebAssembly!" o)
    0))
`;

    try {
      await runtime.ready();

      const compiledOnly = await runtime.compile(helloSrc, { timeoutMs: 5000 });
      assert.equal(compiledOnly.ok, true);
      assert.equal(compiledOnly.moduleName, '(hello)');

      const ok1 = await runtime.run(helloSrc, { timeoutMs: 5000 });
      assert.equal(ok1.ok, true);
      assert.equal(ok1.exitCode, 0);
      assert.equal(ok1.stdout, 'Hello from Yaspl in WebAssembly!\n');
      assert.equal(ok1.stdoutBytes, undefined);
      assert.equal(ok1.stdoutStoredBytes, 33);

      const printThenSpinSrc = `#:module (spin-after-print)
#:import { (io) (prim) }
(export (#:values main))
(types)
(define (loop-forever [n : Int]) : Int (loop-forever (+ n 1)))
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int
  (begin
    (write-line #"before-spin" o)
    (loop-forever 0)))
`;

      let streamedStdout = '';
      await assert.rejects(
        () =>
          runtime.run(printThenSpinSrc, {
            timeoutMs: 2000,
            onOutput(partial) {
              streamedStdout = partial.stdout;
            },
          }),
        (err) => {
          assert.ok(err instanceof CancelledError);
          assert.equal(err.timedOut, true);
          assert.equal(err.partialOutput?.stdout, 'before-spin\n');
          return true;
        },
      );
      assert.equal(streamedStdout, 'before-spin\n');

      // Respawned worker runs immediately with cached compilerModule & stdlibBytes
      const okAfterTimeout = await runtime.run(helloSrc, { timeoutMs: 5000 });
      assert.equal(okAfterTimeout.ok, true);
      assert.equal(okAfterTimeout.exitCode, 0);

      // Manual Stop cancellation terminates cleanly once streamed output arrives
      let resolveStreamed;
      const streamedReady = new Promise((resolve) => {
        resolveStreamed = resolve;
      });
      const pendingSpin = runtime.run(printThenSpinSrc, {
        timeoutMs: 0,
        onOutput(partial) {
          if (partial.stdout === 'before-spin\n') {
            resolveStreamed();
          }
        },
      });
      pendingSpin.catch(() => {});

      let safetyTimer = null;
      try {
        const timeoutPromise = new Promise((_, reject) => {
          safetyTimer = setTimeout(
            () => reject(new Error('Timed out waiting for streamed before-spin output')),
            10000,
          );
        });
        await Promise.race([
          streamedReady,
          pendingSpin.then(
            () => {
              throw new Error('Spinning program exited unexpectedly before cancel');
            },
            (err) => {
              throw err;
            },
          ),
          timeoutPromise,
        ]);
      } finally {
        if (safetyTimer !== null) {
          clearTimeout(safetyTimer);
        }
      }

      await runtime.cancel('Cancelled by user');
      await assert.rejects(
        () => pendingSpin,
        (err) =>
          err instanceof CancelledError &&
          err.timedOut === false &&
          err.reason === 'Cancelled by user' &&
          err.partialOutput?.stdout === 'before-spin\n',
      );

      const okAfterCancel = await runtime.run(helloSrc, { timeoutMs: 5000 });
      assert.equal(okAfterCancel.ok, true);
      assert.equal(okAfterCancel.exitCode, 0);
    } finally {
      await runtime.dispose();
    }
  });

  it('rejects pending ready() promises cleanly on cancel() and dispose() during init', async () => {
    let terminatedCount = 0;
    function createHangingInitWorker() {
      return {
        postMessage() {},
        async terminate() {
          terminatedCount++;
        },
        subscribe() {
          return () => {};
        },
      };
    }

    const runtime1 = createWorkerRuntime({
      compilerModule,
      stdlibBytes,
      createWorker: createHangingInitWorker,
    });
    const readyPending1 = runtime1.ready();
    await runtime1.cancel('Aborted during init');
    await assert.rejects(
      () => readyPending1,
      (err) => err instanceof CancelledError && err.reason === 'Aborted during init',
    );
    await runtime1.dispose();

    const runtime2 = createWorkerRuntime({
      compilerModule,
      stdlibBytes,
      createWorker: createHangingInitWorker,
    });
    const readyPending2 = runtime2.ready();
    await runtime2.dispose();
    await assert.rejects(
      () => readyPending2,
      (err) => err instanceof CancelledError && err.reason === 'Disposed',
    );
    assert.ok(terminatedCount >= 3);
  });
});
