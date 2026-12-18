import assert from 'node:assert/strict';
import { execFileSync, spawn, spawnSync } from 'node:child_process';
import fs from 'node:fs';
import net from 'node:net';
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

const serverBin = resolveRunfile('tools/live-runtime/live-runtime-server');
const staticSiteTar = resolveRunfile('tools/live-runtime/static-site.tar');
const compilerWasmPath = resolveRunfile('tools/live-runtime/compiler.wasm');
const stdlibBinPath = resolveRunfile('tools/live-runtime/stdlib.bin');
const appJsPath = resolveRunfile('tools/live-runtime/web/app.js');
const indexHtmlPath = resolveRunfile('tools/live-runtime/web/index.html');
const protocolJsPath = resolveRunfile('tools/live-runtime/web/protocol.js');
const stylesCssPath = resolveRunfile('tools/live-runtime/web/styles.css');
const wasiJsPath = resolveRunfile('tools/live-runtime/web/wasi.js');
const workerJsPath = resolveRunfile('tools/live-runtime/web/worker.js');

const { CancelledError, EXAMPLES, createWorkerRuntime, decodeResponse, encodeRequest, runWasi } =
  await import(pathToFileURL(appJsPath).href);

const compilerWasmBytes = new Uint8Array(fs.readFileSync(compilerWasmPath));
const stdlibBytes = new Uint8Array(fs.readFileSync(stdlibBinPath));
const compilerModule = await WebAssembly.compile(compilerWasmBytes);

const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'server-and-wasi-test-'));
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
const workerShimUrl = pathToFileURL(workerShimPath);

let serverProc = null;
let serverUrl = null;
let serverPort = 0;

function getFreePort() {
  return new Promise((resolve, reject) => {
    const srv = net.createServer();
    srv.unref();
    srv.on('error', reject);
    srv.listen(0, '127.0.0.1', () => {
      const addr = srv.address();
      srv.close((err) => {
        if (err) reject(err);
        else resolve(addr.port);
      });
    });
  });
}

async function waitForServer(url, proc, timeoutMs = 10000) {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    if (proc.exitCode !== null) {
      throw new Error(`live-runtime-server exited prematurely with code ${proc.exitCode}`);
    }
    try {
      const res = await fetch(`${url}/`);
      if (res.status === 200) {
        return;
      }
    } catch {
      // Retry until ready
    }
    await new Promise((r) => setTimeout(r, 40));
  }
  throw new Error(`Timed out waiting for live-runtime-server at ${url}`);
}

function sendRawTcp(port, payload) {
  return new Promise((resolve, reject) => {
    const socket = net.createConnection({ host: '127.0.0.1', port }, () => {
      socket.write(payload);
      socket.destroy();
      resolve();
    });
    socket.on('error', reject);
  });
}

function buildWasiFsStubProbeWasm() {
  // Minimal Wasm module calling all 5 WASI FS stubs and writing their i32 return codes
  // into memory offsets [0, 4, 8, 12, 16] before returning via proc_exit(0) if no trap.
  // Actually simplest: pack all 5 status bytes into stdout via fd_write at [64..69], or return
  // exit code when any fails! Here we verify exact return codes (EBADF=8, ENOSYS=52):
  //   exitCode === 0 iff all 5 return codes equal [8, 8, 52, 52, 52], else exitCode === 100 + idx.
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

  // Types:
  // 0: (i32) -> ()           [proc_exit]
  // 1: (i32, i32) -> i32     [fd_prestat_get]
  // 2: (i32, i32, i32) -> i32 [fd_prestat_dir_name, path_unlink_file, path_create_directory]
  // 3: (i32, i32, i32, i32, i32, i64, i64, i32, i32) -> i32 [path_open]
  // 4: () -> ()              [_start]
  const types = [
    ...uleb(5),
    ...fnType([I32], []),
    ...fnType([I32, I32], [I32]),
    ...fnType([I32, I32, I32], [I32]),
    ...fnType([I32, I32, I32, I32, I32, I64, I64, I32, I32], [I32]),
    ...fnType([], []),
  ];

  // Imports (indices 0..5):
  const imports = [
    ...uleb(6),
    ...str('wasi_snapshot_preview1'), ...str('proc_exit'), 0x00, ...uleb(0),
    ...str('wasi_snapshot_preview1'), ...str('fd_prestat_get'), 0x00, ...uleb(1),
    ...str('wasi_snapshot_preview1'), ...str('fd_prestat_dir_name'), 0x00, ...uleb(2),
    ...str('wasi_snapshot_preview1'), ...str('path_open'), 0x00, ...uleb(3),
    ...str('wasi_snapshot_preview1'), ...str('path_unlink_file'), 0x00, ...uleb(2),
    ...str('wasi_snapshot_preview1'), ...str('path_create_directory'), 0x00, ...uleb(2),
  ];

  // Defined function 6: _start (type 4)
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
      0x41, ...uleb(expected), // i32.const expected
      0x47,                   // i32.ne
      0x04, 0x40,             // if
        0x41, ...uleb(failCode),
        0x10, 0x00,           // call proc_exit
      0x0b,                   // end
    ];
  }

  const startBody = [
    ...uleb(0), // 0 locals
    // 1) fd_prestat_get(3, 0) === 8
    ...checkCall([0x41, 3, 0x41, 0, 0x10, 1], 8, 101),
    // 2) fd_prestat_dir_name(3, 0, 16) === 8
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 16, 0x10, 2], 8, 102),
    // 3) path_open(3, 0, 0, 1, 0, 0, 0, 0, 16) === 52
    ...checkCall(
      [0x41, 3, 0x41, 0, 0x41, 0, 0x41, 1, 0x41, 0, 0x42, 0, 0x42, 0, 0x41, 0, 0x41, 16, 0x10, 3],
      52,
      103,
    ),
    // 4) path_unlink_file(3, 0, 1) === 52
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 1, 0x10, 4], 52, 104),
    // 5) path_create_directory(3, 0, 1) === 52
    ...checkCall([0x41, 3, 0x41, 0, 0x41, 1, 0x10, 5], 52, 105),
    // proc_exit(0)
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

async function compileWithJs(source, extraLibs = []) {
  const reqBytes = encodeRequest(stdlibBytes, source, extraLibs);
  const res = await runWasi(compilerModule, {
    stdin: reqBytes,
    args: ['compiler'],
    maxStdoutBytes: 32 * 1024 * 1024,
  });
  assert.equal(res.exitCode, 0, new TextDecoder().decode(res.stderr));
  return decodeResponse(res.stdout);
}

before(async () => {
  serverPort = await getFreePort();
  serverUrl = `http://127.0.0.1:${serverPort}`;
  serverProc = spawn(serverBin, ['127.0.0.1', String(serverPort)], {
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  await waitForServer(serverUrl, serverProc);
});

after(() => {
  if (serverProc && serverProc.exitCode === null) {
    serverProc.kill('SIGKILL');
  }
  fs.rmSync(tmpDir, { recursive: true, force: true });
});

describe('live-runtime server, static-site bundle, WASI sandbox, and Web Worker runtime', () => {
  it('serves all 8 static assets with Cache-Control, strips queries, handles 404/malformed traffic', async () => {
    const routes = [
      { path: '/', contentType: /text\/html/, cacheControl: 'no-cache', file: indexHtmlPath },
      { path: '/index.html', contentType: /text\/html/, cacheControl: 'no-cache', file: indexHtmlPath },
      { path: '/styles.css', contentType: /text\/css/, cacheControl: 'public, max-age=3600', file: stylesCssPath },
      { path: '/wasi.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: wasiJsPath },
      { path: '/protocol.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: protocolJsPath },
      { path: '/worker.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: workerJsPath },
      { path: '/app.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: appJsPath },
      { path: '/compiler.wasm', contentType: /application\/wasm/, cacheControl: 'public, max-age=3600', file: compilerWasmPath },
      { path: '/stdlib.bin', contentType: /application\/octet-stream/, cacheControl: 'public, max-age=3600', file: stdlibBinPath },
    ];

    for (const r of routes) {
      const resp = await fetch(`${serverUrl}${r.path}`);
      assert.equal(resp.status, 200, `Expected 200 on ${r.path}`);
      assert.match(resp.headers.get('content-type') || '', r.contentType);
      assert.equal(resp.headers.get('cache-control'), r.cacheControl);
      const body = new Uint8Array(await resp.arrayBuffer());
      const expected = new Uint8Array(fs.readFileSync(r.file));
      assert.deepEqual(body, expected, `Byte mismatch for ${r.path}`);
    }

    // Query string stripping
    const rootQuery = await fetch(`${serverUrl}/?example=hello&v=1`);
    assert.equal(rootQuery.status, 200);
    assert.deepEqual(
      new Uint8Array(await rootQuery.arrayBuffer()),
      new Uint8Array(fs.readFileSync(indexHtmlPath)),
    );
    const jsQuery = await fetch(`${serverUrl}/app.js?cachebust=42`);
    assert.equal(jsQuery.status, 200);
    assert.deepEqual(
      new Uint8Array(await jsQuery.arrayBuffer()),
      new Uint8Array(fs.readFileSync(appJsPath)),
    );

    // Unknown paths & old stdlib.json route return 404
    assert.equal((await fetch(`${serverUrl}/missing`)).status, 404);
    assert.equal((await fetch(`${serverUrl}/stdlib.json`)).status, 404);

    // Malformed HTTP & abrupt disconnect resilience followed by normal request
    await sendRawTcp(serverPort, 'NOT_HTTP\r\n\r\n');
    await sendRawTcp(serverPort, 'GET / HTTP/1.1\r\n');
    const health = await fetch(`${serverUrl}/`);
    assert.equal(health.status, 200);

    // Invalid CLI args exit non-zero quickly
    for (const badArgs of [[], ['999.0.0.1', '8080'], ['127.0.0.1', '99999']]) {
      const res = spawnSync(serverBin, badArgs, { encoding: 'utf8', timeout: 5000 });
      assert.notEqual(res.status, 0, `Expected non-zero exit for args: ${badArgs.join(' ')}`);
    }
  });

  it('produces identical flat static-site.tar archive with relative asset URLs', async () => {
    const tarList = execFileSync('tar', ['-tf', staticSiteTar], { encoding: 'utf8' })
      .trim()
      .split('\n')
      .map((line) => line.trim().replace(/^\.\//, ''))
      .filter((line) => line.length > 0 && !line.endsWith('/'))
      .sort();

    const expectedFiles = [
      'app.js',
      'compiler.wasm',
      'index.html',
      'protocol.js',
      'stdlib.bin',
      'styles.css',
      'wasi.js',
      'worker.js',
    ];
    assert.deepEqual(tarList, expectedFiles);

    const extractDir = path.join(tmpDir, 'tar-out');
    fs.mkdirSync(extractDir, { recursive: true });
    execFileSync('tar', ['-xf', staticSiteTar, '-C', extractDir]);

    const fileMap = new Map([
      ['app.js', appJsPath],
      ['compiler.wasm', compilerWasmPath],
      ['index.html', indexHtmlPath],
      ['protocol.js', protocolJsPath],
      ['stdlib.bin', stdlibBinPath],
      ['styles.css', stylesCssPath],
      ['wasi.js', wasiJsPath],
      ['worker.js', workerJsPath],
    ]);

    for (const [name, srcPath] of fileMap.entries()) {
      const tarBytes = fs.readFileSync(path.join(extractDir, name));
      const srcBytes = fs.readFileSync(srcPath);
      assert.deepEqual(tarBytes, srcBytes, `static-site.tar content mismatch for ${name}`);
    }

    const htmlText = fs.readFileSync(indexHtmlPath, 'utf8');
    const appText = fs.readFileSync(appJsPath, 'utf8');
    assert.ok(!/["']\/(styles\.css|app\.js)/.test(htmlText), 'index.html must use relative URLs');
    assert.ok(
      !/["']\/(compiler\.wasm|stdlib\.bin|worker\.js)/.test(appText),
      'app.js must use relative URLs',
    );
  });

  it('compiles and runs all 6 built-in EXAMPLES cleanly via browser WASI runner', async () => {
    const decoder = new TextDecoder();
    const expectedOutputs = {
      hello: (out) => assert.equal(out, 'Hello from Yaspl in WebAssembly!\n'),
      'math-demo': (out) => assert.equal(out, '10! = 3628800\nfib(15) = 610\n'),
      echo: (out) =>
        assert.equal(out, 'Read 26 bytes across 3 segments:\nHello, Yaspl WASI!\nLine 2\n'),
      'word-freq': (out) => {
        assert.match(out, /^Unique words: 5\n/);
        assert.match(out, /^yaspl: 3$/m);
        assert.match(out, /^dict: 1$/m);
        assert.match(out, /^set: 1$/m);
        assert.match(out, /^stdlib: 1$/m);
        assert.match(out, /^wasm: 1$/m);
      },
      'regexp-demo': (out) => {
        assert.match(out, /^yaspl2 -> match$/m);
        assert.match(out, /^yaspl99 -> match$/m);
        assert.match(out, /^yaspl -> no match$/m);
        assert.match(out, /^abc -> no match$/m);
      },
      'expr-eval': (out) => assert.equal(out, '(+ 6 (* 7 5)) = 41\n'),
    };

    assert.equal(EXAMPLES.length, 6);
    for (const ex of EXAMPLES) {
      const compiled = await compileWithJs(ex.source);
      assert.equal(compiled.ok, true, `${ex.id} failed compile: ${compiled.error}`);
      assert.ok(compiled.ir.includes('\n'), `${ex.id} IR must be multi-line`);
      assert.ok(!compiled.ir.includes('NYI'), `${ex.id} IR must have no NYI placeholders`);

      const runRes = await runWasi(compiled.wasm, { stdin: ex.defaultStdin || '' });
      assert.equal(runRes.exitCode, 0, `${ex.id} exited with ${runRes.exitCode}`);
      const stdout = decoder.decode(runRes.stdout);
      expectedOutputs[ex.id](stdout);
    }
  });

  it('enforces stdout/stderr capture limits, handles large stdin, traps, and WASI FS stubs', async () => {
    // 1. Bounded stdout & stderr truncation without hanging write-all-bytes
    const floodSrc = `#:module (flood)
#:import {
  (bytes)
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
    const floodRun = await runWasi(floodCompiled.wasm, {
      maxStdoutBytes: 512,
      maxStderrBytes: 256,
    });
    assert.equal(floodRun.exitCode, 0);
    assert.equal(floodRun.stdout.length, 512);
    assert.equal(floodRun.stdoutTruncated, true);
    assert.equal(floodRun.stdoutTotalBytes, 4096);
    assert.equal(floodRun.stderr.length, 256);
    assert.equal(floodRun.stderrTruncated, true);
    assert.equal(floodRun.stderrTotalBytes, 4160);

    // 2. Large stdin (>64 KiB)
    const echoEx = EXAMPLES.find((e) => e.id === 'echo');
    const echoCompiled = await compileWithJs(echoEx.source);
    assert.equal(echoCompiled.ok, true, echoCompiled.error);
    const bigInput = 'X'.repeat(80 * 1024);
    const bigRun = await runWasi(echoCompiled.wasm, { stdin: bigInput });
    assert.equal(bigRun.exitCode, 0);
    const bigOut = new TextDecoder().decode(bigRun.stdout);
    assert.ok(bigOut.startsWith('Read 81920 bytes across 1 segments:\n'));
    assert.equal(bigOut.length, 'Read 81920 bytes across 1 segments:\n'.length + 80 * 1024);

    // 3. Panic trap + captured stderr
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

  it('runs in worker.js via worker_threads with timeout, cancellation, and instant respawn', async () => {
    const runtime = createWorkerRuntime({
      compilerModule,
      stdlibBytes,
      createWorker: createNodeWorkerAdapter,
    });

    try {
      await runtime.ready();
      const helloEx = EXAMPLES.find((e) => e.id === 'hello');
      const ok1 = await runtime.run(helloEx.source, { timeoutMs: 5000 });
      assert.equal(ok1.ok, true);
      assert.equal(ok1.exitCode, 0);
      assert.equal(ok1.stdout, 'Hello from Yaspl in WebAssembly!\n');

      const spinSrc = `#:module (spin)
#:import { (prim) }
(export (#:values main))
(types)
(define (loop-forever [n : Int]) : Int (loop-forever (+ n 1)))
(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int
  (loop-forever 0))
`;

      // Timeout terminates worker cleanly
      await assert.rejects(
        () => runtime.run(spinSrc, { timeoutMs: 150 }),
        (err) => err instanceof CancelledError && err.timedOut === true,
      );

      // Respawned worker works immediately with cached compilerModule & stdlibBytes
      const okAfterTimeout = await runtime.run(helloEx.source, { timeoutMs: 5000 });
      assert.equal(okAfterTimeout.ok, true);
      assert.equal(okAfterTimeout.exitCode, 0);
      assert.equal(okAfterTimeout.stdout, 'Hello from Yaspl in WebAssembly!\n');

      // Manual Stop cancellation terminates worker cleanly
      const pendingSpin = runtime.run(spinSrc, { timeoutMs: 0 });
      await new Promise((r) => setTimeout(r, 80));
      await runtime.cancel('Cancelled by user');
      await assert.rejects(
        () => pendingSpin,
        (err) => err instanceof CancelledError && err.timedOut === false && err.reason === 'Cancelled by user',
      );

      // Respawned worker runs cleanly again
      const okAfterCancel = await runtime.run(helloEx.source, { timeoutMs: 5000 });
      assert.equal(okAfterCancel.ok, true);
      assert.equal(okAfterCancel.exitCode, 0);
    } finally {
      await runtime.dispose();
    }
  });
});
