import assert from 'node:assert/strict';
import { execFileSync, spawn, spawnSync } from 'node:child_process';
import fs from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { after, before, describe, it } from 'node:test';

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
const examplesJsPath = resolveRunfile('tools/live-runtime/web/examples.js');
const indexHtmlPath = resolveRunfile('tools/live-runtime/web/index.html');
const protocolJsPath = resolveRunfile('tools/live-runtime/web/protocol.js');
const runtimeJsPath = resolveRunfile('tools/live-runtime/web/runtime.js');
const stylesCssPath = resolveRunfile('tools/live-runtime/web/styles.css');
const wasiJsPath = resolveRunfile('tools/live-runtime/web/wasi.js');
const workerJsPath = resolveRunfile('tools/live-runtime/web/worker.js');

let tmpDir = null;
let staticDir = null;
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

before(async () => {
  tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'live-runtime-server-test-'));
  staticDir = path.join(tmpDir, 'static');
  fs.mkdirSync(staticDir, { recursive: true });
  execFileSync('tar', ['-xf', staticSiteTar, '-C', staticDir]);

  serverPort = await getFreePort();
  serverUrl = `http://127.0.0.1:${serverPort}`;
  serverProc = spawn(serverBin, ['127.0.0.1', String(serverPort), staticDir], {
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  await waitForServer(serverUrl, serverProc);
});

after(() => {
  if (serverProc && serverProc.exitCode === null) {
    serverProc.kill('SIGKILL');
  }
  if (tmpDir) {
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
});

describe('live-runtime HTTP server', () => {
  it('serves all 11 routes byte-for-byte with proper headers, query stripping, 404s, and TCP resilience', async () => {
    const routes = [
      { path: '/', contentType: /text\/html/, cacheControl: 'no-cache', file: indexHtmlPath },
      { path: '/index.html', contentType: /text\/html/, cacheControl: 'no-cache', file: indexHtmlPath },
      { path: '/styles.css', contentType: /text\/css/, cacheControl: 'public, max-age=3600', file: stylesCssPath },
      { path: '/protocol.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: protocolJsPath },
      { path: '/wasi.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: wasiJsPath },
      { path: '/worker.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: workerJsPath },
      { path: '/runtime.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: runtimeJsPath },
      { path: '/examples.js', contentType: /application\/javascript/, cacheControl: 'public, max-age=3600', file: examplesJsPath },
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

    for (const notFoundPath of ['/missing', '/../etc/passwd', '/stdlib.json']) {
      assert.equal((await fetch(`${serverUrl}${notFoundPath}`)).status, 404);
    }

    await sendRawTcp(serverPort, 'NOT_HTTP\r\n\r\n');
    await sendRawTcp(serverPort, 'GET / HTTP/1.1\r\n');
    const health = await fetch(`${serverUrl}/`);
    assert.equal(health.status, 200);
  });

  it('rejects invalid CLI arguments and missing static directories cleanly', () => {
    for (const badArgs of [
      [],
      ['127.0.0.1', '8080'],
      ['999.0.0.1', '8080', staticDir],
      ['127.0.0.1', '99999', staticDir],
      ['127.0.0.1', '8080', path.join(tmpDir, 'nonexistent-static-dir')],
    ]) {
      const res = spawnSync(serverBin, badArgs, { encoding: 'utf8', timeout: 5000 });
      assert.notEqual(res.status, 0, `Expected non-zero exit for args: ${badArgs.join(' ')}`);
    }
  });
});
