import assert from 'node:assert/strict';
import http from 'node:http';
import {
  decodeCompilerResponse,
  encodeCompilerRequest,
  httpGet,
  loadWasiModule,
  parseStdlibJson,
  startServer,
} from './protocol.mjs';
import { tests as tier1Tests } from './tiers/tier1_features.mjs';
import { tests as tier2Tests } from './tiers/tier2_boundaries.mjs';
import { tests as tier3Tests } from './tiers/tier3_combinations.mjs';
import { tests as tier4Tests } from './tiers/tier4_workflows.mjs';

const TIERS = {
  1: tier1Tests,
  2: tier2Tests,
  3: tier3Tests,
  4: tier4Tests,
};

function parseArgs(argv) {
  const opts = {
    selfTest: false,
    server: null,
    tier: null,
  };
  for (let i = 2; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === '--self-test') {
      opts.selfTest = true;
    } else if (arg === '--server') {
      opts.server = argv[++i];
    } else if (arg === '--tier') {
      opts.tier = Number(argv[++i]);
    } else {
      throw new Error(`Unknown argument: ${arg}`);
    }
  }
  return opts;
}

/**
 * Runs a compiled WebAssembly.Module using wasiMod.runWasi from /wasi.js.
 */
async function executeWithBrowserWasi(wasiMod, wasmModuleOrBytes, { stdin = '', args = ['program.wasm'] } = {}) {
  if (typeof wasiMod.runWasi !== 'function') {
    throw new Error(
      `Expected runWasi export in /wasi.js module, got: [${Object.keys(wasiMod).join(', ')}]`
    );
  }
  const stdinBytes = stdin instanceof Uint8Array ? stdin : new TextEncoder().encode(stdin);
  const res = await wasiMod.runWasi(wasmModuleOrBytes, { stdin: stdinBytes, args });
  const stdoutBytes = res.stdout;
  const stderrBytes = res.stderr;
  return {
    exitCode: Number(res.exitCode ?? 0),
    stdoutBytes,
    stdout: new TextDecoder().decode(stdoutBytes),
    stderr: new TextDecoder().decode(stderrBytes),
  };
}

function buildMockResponseFrame({ ok, moduleName, imports, exports: exp, ir, error, wasm }) {
  const enc = new TextEncoder();
  const fields = [
    enc.encode(moduleName),
    enc.encode(imports),
    enc.encode(exp),
    enc.encode(ir),
    enc.encode(error),
    wasm instanceof Uint8Array ? wasm : new Uint8Array(0),
  ];
  let total = 1 + fields.length * 4;
  for (const f of fields) total += f.length;

  const out = new Uint8Array(total);
  const view = new DataView(out.buffer);
  out[0] = ok ? 1 : 0;
  let offset = 1;
  for (const f of fields) {
    view.setUint32(offset, f.length, false);
    offset += 4;
    out.set(f, offset);
    offset += f.length;
  }
  return out;
}

async function runSelfTest() {
  console.log('Running E2E harness self-test...');

  // 1. Protocol framing round-trips & error handling
  {
    const libs = [
      { name: 'prim.yaspl', source: '#:module (prim)\n' },
      { path: 'io.yaspl', source: '#:module (io)\n; unicode λ 🚀\n' },
    ];
    const userSrc = '#:module (user)\n(define (main) : Int 0)\n';
    const req = encodeCompilerRequest(libs, userSrc);
    assert.ok(req instanceof Uint8Array);
    const view = new DataView(req.buffer, req.byteOffset, req.byteLength);
    assert.equal(view.getUint32(0, false), 2);

    const wasmPayload = new Uint8Array([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]);
    const okFrame = buildMockResponseFrame({
      ok: true,
      moduleName: '(user)',
      imports: '(prim)\n(io)',
      exports: 'main',
      ir: '(module user)',
      error: '',
      wasm: wasmPayload,
    });
    const decodedOk = decodeCompilerResponse(okFrame);
    assert.equal(decodedOk.ok, true);
    assert.equal(decodedOk.moduleName, '(user)');
    assert.equal(decodedOk.imports, '(prim)\n(io)');
    assert.equal(decodedOk.exports, 'main');
    assert.equal(decodedOk.ir, '(module user)');
    assert.equal(decodedOk.error, '');
    assert.deepEqual(decodedOk.wasm, wasmPayload);

    const errFrame = buildMockResponseFrame({
      ok: false,
      moduleName: '',
      imports: '',
      exports: '',
      ir: '',
      error: 'Syntax error: unexpected EOF λ',
      wasm: new Uint8Array(0),
    });
    const decodedErr = decodeCompilerResponse(errFrame);
    assert.equal(decodedErr.ok, false);
    assert.equal(decodedErr.error, 'Syntax error: unexpected EOF λ');
    assert.equal(decodedErr.wasm.length, 0);

    // Truncated frame rejection
    assert.throws(() => decodeCompilerResponse(new Uint8Array(0)), /Truncated/);
    assert.throws(() => decodeCompilerResponse(okFrame.subarray(0, okFrame.length - 1)), /Truncated/);

    // Trailing garbage rejection
    const withGarbage = new Uint8Array(okFrame.length + 2);
    withGarbage.set(okFrame, 0);
    withGarbage[okFrame.length] = 0xde;
    withGarbage[okFrame.length + 1] = 0xad;
    assert.throws(() => decodeCompilerResponse(withGarbage), /Trailing garbage/);
  }

  // 2. parseStdlibJson array and object formats
  {
    const arr = parseStdlibJson(JSON.stringify([
      { name: 'prim.yaspl', source: 'prim-src' },
      { name: 'io.yaspl', source: 'io-src' },
    ]));
    assert.deepEqual(arr, [
      { name: 'prim.yaspl', source: 'prim-src' },
      { name: 'io.yaspl', source: 'io-src' },
    ]);

    const obj = parseStdlibJson(JSON.stringify({
      'prim.yaspl': 'prim-src',
      'io.yaspl': 'io-src',
    }));
    assert.deepEqual(obj, [
      { name: 'prim.yaspl', source: 'prim-src' },
      { name: 'io.yaspl', source: 'io-src' },
    ]);

    assert.throws(() => parseStdlibJson('42'), /Invalid stdlib\.json/);
  }

  // 3. In-process mock HTTP server + httpGet + loadWasiModule (ESM) + clean teardown
  {
    const esmWasi = `
      export async function runWasi() {
        return { exitCode: 0, stdout: new Uint8Array(0), stderr: new Uint8Array(0) };
      }
    `;

    const loadedEsm = await loadWasiModule(esmWasi);
    assert.equal(typeof loadedEsm.runWasi, 'function');

    // startServer with nonexistent binary must reject cleanly without unhandled error event
    await assert.rejects(
      () => startServer('/nonexistent/binary'),
      /Failed to spawn server|ENOENT/
    );

    const mockRoutes = {
      '/': { status: 200, ct: 'text/html; charset=utf-8', body: '<html></html>' },
      '/styles.css': { status: 200, ct: 'text/css; charset=utf-8', body: 'body { display: grid; }' },
      '/wasi.js': { status: 200, ct: 'application/javascript; charset=utf-8', body: esmWasi },
      '/protocol.js': { status: 200, ct: 'application/javascript; charset=utf-8', body: 'export {};' },
      '/app.js': { status: 200, ct: 'application/javascript; charset=utf-8', body: 'console.log("app");' },
      '/compiler.wasm': { status: 200, ct: 'application/wasm', body: Buffer.from([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]) },
      '/stdlib.json': { status: 200, ct: 'application/json; charset=utf-8', body: JSON.stringify([{ name: 'prim.yaspl', source: '#:module (prim)' }]) },
    };

    const server = http.createServer((req, res) => {
      const entry = mockRoutes[req.url];
      if (!entry) {
        res.writeHead(404, { 'Content-Type': 'text/plain' });
        res.end('Not Found');
        return;
      }
      res.writeHead(entry.status, { 'Content-Type': entry.ct });
      res.end(entry.body);
    });

    await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
    try {
      const { port } = server.address();
      for (const [route, expected] of Object.entries(mockRoutes)) {
        const res = await httpGet(port, route);
        assert.equal(res.statusCode, expected.status);
        assert.equal(res.headers['content-type'], expected.ct);
        assert.ok(res.body.length > 0);
      }
      const notFound = await httpGet(port, '/unknown');
      assert.equal(notFound.statusCode, 404);
      assert.equal(notFound.headers['content-type'], 'text/plain');
    } finally {
      await new Promise((resolve, reject) => server.close((err) => (err ? reject(err) : resolve())));
    }
  }

  // 4. Structural validation of all 4 tier modules
  {
    assert.ok(tier1Tests.length >= 30, `Tier 1 must have >= 30 tests, got ${tier1Tests.length}`);
    assert.ok(tier2Tests.length >= 30, `Tier 2 must have >= 30 tests, got ${tier2Tests.length}`);
    assert.ok(tier3Tests.length >= 6, `Tier 3 must have >= 6 tests, got ${tier3Tests.length}`);
    assert.ok(tier4Tests.length >= 6, `Tier 4 must have >= 6 tests, got ${tier4Tests.length}`);

    for (const [tierNum, list] of [
      [1, tier1Tests],
      [2, tier2Tests],
    ]) {
      const counts = new Map();
      for (const t of list) {
        assert.ok(t.feature >= 1 && t.feature <= 6, `Tier ${tierNum} test ${t.id} has invalid feature ${t.feature}`);
        counts.set(t.feature, (counts.get(t.feature) ?? 0) + 1);
      }
      for (let f = 1; f <= 6; f++) {
        assert.ok((counts.get(f) ?? 0) >= 5, `Tier ${tierNum} Feature ${f} must have >= 5 tests, got ${counts.get(f) ?? 0}`);
      }
    }

    const seenIds = new Set();
    for (const t of [...tier1Tests, ...tier2Tests, ...tier3Tests, ...tier4Tests]) {
      assert.equal(typeof t.id, 'string');
      assert.ok(!seenIds.has(t.id), `Duplicate test id: ${t.id}`);
      seenIds.add(t.id);
      assert.equal(typeof t.name, 'string');
      assert.equal(typeof t.run, 'function');
    }
  }

  console.log('E2E harness self-test PASSED.');
}

async function runTier(serverBin, tierNum) {
  const tests = TIERS[tierNum];
  if (!tests) {
    throw new Error(`Invalid --tier ${tierNum}; expected 1, 2, 3, or 4`);
  }
  if (!serverBin) {
    throw new Error('Missing required --server <path> for tier execution');
  }

  const server = await startServer(serverBin);
  const cleanup = async () => {
    await server.stop();
  };
  process.once('SIGINT', async () => {
    await cleanup();
    process.exit(130);
  });
  process.once('SIGTERM', async () => {
    await cleanup();
    process.exit(143);
  });

  try {
    // Initial asset load
    const [htmlRes, cssRes, wasiRes, appRes, wasmRes, stdlibRes] = await Promise.all([
      httpGet(server.port, '/'),
      httpGet(server.port, '/styles.css'),
      httpGet(server.port, '/wasi.js'),
      httpGet(server.port, '/app.js'),
      httpGet(server.port, '/compiler.wasm'),
      httpGet(server.port, '/stdlib.json'),
    ]);

    assert.equal(htmlRes.statusCode, 200, 'Initial GET / failed');
    assert.equal(cssRes.statusCode, 200, 'Initial GET /styles.css failed');
    assert.equal(wasiRes.statusCode, 200, 'Initial GET /wasi.js failed');
    assert.equal(appRes.statusCode, 200, 'Initial GET /app.js failed');
    assert.equal(wasmRes.statusCode, 200, 'Initial GET /compiler.wasm failed');
    assert.equal(stdlibRes.statusCode, 200, 'Initial GET /stdlib.json failed');

    const wasiJs = wasiRes.body.toString('utf8');
    const wasiMod = await loadWasiModule(wasiJs);
    const compilerModule = await WebAssembly.compile(wasmRes.body);
    const stdlib = parseStdlibJson(stdlibRes.body.toString('utf8'));

    const compileModuleWithLibs = async (libs, userSource) => {
      const reqBytes = encodeCompilerRequest(libs, userSource);
      const res = await executeWithBrowserWasi(wasiMod, compilerModule, {
        stdin: reqBytes,
        args: ['compiler.wasm'],
      });
      assert.equal(res.exitCode, 0, `compiler.wasm exited with ${res.exitCode}; stderr: ${res.stderr}`);
      return decodeCompilerResponse(res.stdoutBytes);
    };

    const ctx = {
      port: server.port,
      httpGet: (reqPath) => httpGet(server.port, reqPath),
      assets: {
        indexHtml: htmlRes.body.toString('utf8'),
        stylesCss: cssRes.body.toString('utf8'),
        wasiJs,
        appJs: appRes.body.toString('utf8'),
      },
      stdlib,
      wasiMod,
      compileModule: (userSource) => compileModuleWithLibs(stdlib, userSource),
      compileModuleWithLibs,
      runUserWasm: (wasmBytes, opts = {}) => executeWithBrowserWasi(wasiMod, wasmBytes, opts),
    };

    let passed = 0;
    let failed = 0;
    for (const t of tests) {
      try {
        await t.run(ctx);
        passed += 1;
        console.log(`PASS [${t.id}] ${t.name}`);
      } catch (err) {
        failed += 1;
        console.error(`FAIL [${t.id}] ${t.name}`);
        console.error(err);
      }
    }

    console.log(`Tier ${tierNum} summary: ${passed} passed, ${failed} failed (total ${tests.length})`);
    if (failed > 0) {
      process.exitCode = 1;
    }
  } finally {
    await cleanup();
  }
}

async function main() {
  const opts = parseArgs(process.argv);
  if (opts.selfTest) {
    await runSelfTest();
    return;
  }
  await runTier(opts.server, opts.tier);
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
