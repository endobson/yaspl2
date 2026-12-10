import assert from 'node:assert/strict';
import fs from 'node:fs';
import http from 'node:http';
import net from 'node:net';
import path from 'node:path';
import { spawn } from 'node:child_process';

const [, , serverBin, compilerWasmPath, workspaceRoot] = process.argv;

if (!serverBin || !compilerWasmPath || !workspaceRoot) {
  throw new Error(
    'Usage: server-test.mjs <live-runtime-server> <compiler-wasm.wasm> <workspace-root>',
  );
}

function getFreePort() {
  return new Promise((resolve, reject) => {
    const srv = net.createServer();
    srv.unref();
    srv.on('error', reject);
    srv.listen(0, '127.0.0.1', () => {
      const addr = srv.address();
      const port = typeof addr === 'object' && addr ? addr.port : 0;
      srv.close((err) => {
        if (err) reject(err);
        else resolve(port);
      });
    });
  });
}

function httpGet(port, reqPath) {
  return new Promise((resolve, reject) => {
    const req = http.request(
      {
        hostname: '127.0.0.1',
        port,
        path: reqPath,
        method: 'GET',
        agent: false,
        headers: { Connection: 'close' },
      },
      (res) => {
        const chunks = [];
        res.on('data', (chunk) => chunks.push(chunk));
        res.on('end', () => {
          resolve({
            statusCode: res.statusCode ?? 0,
            headers: res.headers,
            body: Buffer.concat(chunks),
          });
        });
      },
    );
    req.setTimeout(5000, () => {
      req.destroy(new Error(`HTTP GET timeout for ${reqPath}`));
    });
    req.on('error', reject);
    req.end();
  });
}

function sleep(ms) {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

async function startServerWithArgs(args, cwd) {
  const port = await getFreePort();
  const child = spawn(serverBin, ['127.0.0.1', String(port), ...args], {
    cwd,
    stdio: ['ignore', 'pipe', 'pipe'],
  });

  let stdout = '';
  let stderr = '';
  child.stdout?.on('data', (d) => { stdout += d.toString('utf8'); });
  child.stderr?.on('data', (d) => { stderr += d.toString('utf8'); });

  let exited = false;
  let exitInfo = null;
  let spawnErr = null;
  let resolveExit;
  const exitPromise = new Promise((resolve) => {
    resolveExit = resolve;
  });
  child.on('error', (err) => {
    spawnErr = err;
    exited = true;
    resolveExit({ code: null, signal: null, error: err });
  });
  child.on('exit', (code, signal) => {
    exited = true;
    exitInfo = { code, signal };
    resolveExit(exitInfo);
  });

  const stop = async () => {
    if (exited) return;
    child.kill('SIGTERM');
    const timer = setTimeout(() => {
      if (!exited) child.kill('SIGKILL');
    }, 2000);
    try {
      await exitPromise;
    } finally {
      clearTimeout(timer);
    }
  };

  const deadline = Date.now() + 10000;
  let lastErr = null;
  while (Date.now() < deadline) {
    if (spawnErr) {
      throw new Error(`Failed to spawn server: ${spawnErr.message}`, { cause: spawnErr });
    }
    if (exited) {
      throw new Error(
        `Server exited prematurely (code=${exitInfo?.code}, signal=${exitInfo?.signal})\nstdout: ${stdout}\nstderr: ${stderr}`,
      );
    }
    try {
      const res = await httpGet(port, '/');
      if (res.statusCode > 0) {
        return { port, stop };
      }
    } catch (err) {
      lastErr = err;
    }
    await sleep(25);
  }

  await stop();
  throw new Error(`Timed out waiting for server: ${lastErr?.message ?? 'unknown error'}`);
}

const expectedFiles = {
  '/': {
    contentType: 'text/html; charset=utf-8',
    bytes: fs.readFileSync(path.join(workspaceRoot, 'tools/live-runtime/web/index.html')),
  },
  '/styles.css': {
    contentType: 'text/css; charset=utf-8',
    bytes: fs.readFileSync(path.join(workspaceRoot, 'tools/live-runtime/web/styles.css')),
  },
  '/wasi.js': {
    contentType: 'application/javascript; charset=utf-8',
    bytes: fs.readFileSync(path.join(workspaceRoot, 'tools/live-runtime/web/wasi.js')),
  },
  '/protocol.js': {
    contentType: 'application/javascript; charset=utf-8',
    bytes: fs.readFileSync(path.join(workspaceRoot, 'tools/live-runtime/web/protocol.js')),
  },
  '/app.js': {
    contentType: 'application/javascript; charset=utf-8',
    bytes: fs.readFileSync(path.join(workspaceRoot, 'tools/live-runtime/web/app.js')),
  },
};

const expectedCompilerWasm = fs.readFileSync(compilerWasmPath);

async function verifyServerRoutes(port, modeLabel) {
  for (const [reqPath, expected] of Object.entries(expectedFiles)) {
    const res = await httpGet(port, reqPath);
    assert.equal(res.statusCode, 200, `[${modeLabel}] GET ${reqPath} status`);
    assert.equal(
      res.headers['content-type'],
      expected.contentType,
      `[${modeLabel}] GET ${reqPath} content-type`,
    );
    assert.ok(
      res.body.equals(expected.bytes),
      `[${modeLabel}] GET ${reqPath} body mismatch`,
    );
  }

  // /compiler.wasm
  const wasmRes = await httpGet(port, '/compiler.wasm');
  assert.equal(wasmRes.statusCode, 200, `[${modeLabel}] GET /compiler.wasm status`);
  assert.equal(
    wasmRes.headers['content-type'],
    'application/wasm',
    `[${modeLabel}] GET /compiler.wasm content-type`,
  );
  assert.ok(
    WebAssembly.validate(wasmRes.body),
    `[${modeLabel}] GET /compiler.wasm must be valid WebAssembly`,
  );
  assert.ok(
    wasmRes.body.equals(expectedCompilerWasm),
    `[${modeLabel}] GET /compiler.wasm body mismatch`,
  );

  // /stdlib.json
  const stdlibRes = await httpGet(port, '/stdlib.json');
  assert.equal(stdlibRes.statusCode, 200, `[${modeLabel}] GET /stdlib.json status`);
  assert.equal(
    stdlibRes.headers['content-type'],
    'application/json; charset=utf-8',
    `[${modeLabel}] GET /stdlib.json content-type`,
  );
  const stdlibData = JSON.parse(stdlibRes.body.toString('utf8'));
  assert.ok(Array.isArray(stdlibData), `[${modeLabel}] /stdlib.json must be an array`);
  assert.ok(stdlibData.length >= 12, `[${modeLabel}] /stdlib.json must have >= 12 entries`);
  for (const entry of stdlibData) {
    assert.equal(typeof entry.name, 'string', `[${modeLabel}] entry.name must be string`);
    assert.ok(entry.name.endsWith('.yaspl'), `[${modeLabel}] entry.name must end with .yaspl`);
    assert.equal(typeof entry.source, 'string', `[${modeLabel}] entry.source must be string`);
    const diskSource = fs.readFileSync(path.join(workspaceRoot, entry.name), 'utf8');
    assert.equal(entry.source, diskSource, `[${modeLabel}] source mismatch for ${entry.name}`);
  }

  // 404
  const notFoundRes = await httpGet(port, '/does-not-exist');
  assert.equal(notFoundRes.statusCode, 404, `[${modeLabel}] GET /does-not-exist status`);
  assert.equal(
    notFoundRes.headers['content-type'],
    'text/plain',
    `[${modeLabel}] GET /does-not-exist content-type`,
  );
}

function sendRawTcp(port, payload) {
  return new Promise((resolve, reject) => {
    const sock = net.createConnection({ host: '127.0.0.1', port }, () => {
      if (payload.length > 0) {
        sock.write(payload, () => {
          sock.end();
        });
      } else {
        sock.end();
      }
    });
    const chunks = [];
    sock.on('data', (chunk) => chunks.push(chunk));
    sock.on('end', () => resolve(Buffer.concat(chunks).toString('utf8')));
    sock.on('error', reject);
    sock.setTimeout(5000, () => {
      sock.destroy(new Error('Raw TCP timeout'));
    });
  });
}

async function verifyAdversarialHttp(port, modeLabel) {
  // 1. Query strings -> 404
  for (const p of ['/?foo=bar', '/app.js?v=1']) {
    const res = await httpGet(port, p);
    assert.equal(res.statusCode, 404, `[${modeLabel}] GET ${p} expected 404`);
  }

  // 2. Path traversal -> 404
  for (const p of ['/../../etc/passwd', '/%2e%2e/etc/passwd']) {
    const res = await httpGet(port, p);
    assert.equal(res.statusCode, 404, `[${modeLabel}] GET ${p} expected 404`);
  }

  // 3. Empty TCP connection close & bare CRLF
  await sendRawTcp(port, '');
  await sendRawTcp(port, '\r\n');

  // 4. Non-GET, HTTP/1.0, malformed request line, malformed header, empty header name, mid-header EOF
  for (const rawReq of [
    'HEAD / HTTP/1.1\r\nHost: localhost\r\n\r\n',
    'POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 0\r\n\r\n',
    'GET / HTTP/1.0\r\nHost: localhost\r\n\r\n',
    'GARBAGE\r\n\r\n',
    'GET / HTTP/1.1\r\nBadHeaderNoColon\r\n\r\n',
    'GET / HTTP/1.1\r\n: val\r\n\r\n',
    'GET / HTTP/1.1\r\nHost: localhost\r\n',
  ]) {
    const rawResp = await sendRawTcp(port, rawReq);
    assert.ok(
      rawResp.startsWith('HTTP/1.1 400 '),
      `[${modeLabel}] expected 400 Bad Request for ${JSON.stringify(rawReq)}, got: ${JSON.stringify(rawResp)}`,
    );
  }

  // 5. Large HTTP headers (> 512 bytes and > 4096 bytes) & large request line (> 512 bytes) (BUG-2 regression)
  const respHeader600 = await sendRawTcp(
    port,
    `GET / HTTP/1.1\r\nHost: localhost\r\nX-Long: ${'A'.repeat(600)}\r\n\r\n`,
  );
  assert.ok(
    respHeader600.startsWith('HTTP/1.1 200 '),
    `[${modeLabel}] expected 200 OK for 600-byte header, got: ${respHeader600.slice(0, 80)}`,
  );

  const respHeader5000 = await sendRawTcp(
    port,
    `GET / HTTP/1.1\r\nHost: localhost\r\nX-Long: ${'B'.repeat(5000)}\r\n\r\n`,
  );
  assert.ok(
    respHeader5000.startsWith('HTTP/1.1 200 '),
    `[${modeLabel}] expected 200 OK for 5000-byte header, got: ${respHeader5000.slice(0, 80)}`,
  );

  const respReqLine600 = await sendRawTcp(
    port,
    `GET /${'a'.repeat(600)} HTTP/1.1\r\nHost: localhost\r\n\r\n`,
  );
  assert.ok(
    respReqLine600.startsWith('HTTP/1.1 404 '),
    `[${modeLabel}] expected 404 Not Found for 600-byte request line, got: ${respReqLine600.slice(0, 80)}`,
  );

  // 6. Slow 1-byte-at-a-time TCP writes
  const slowResp = await new Promise((resolve, reject) => {
    const reqBytes = Buffer.from('GET / HTTP/1.1\r\nHost: localhost\r\n\r\n', 'utf8');
    const sock = net.createConnection({ host: '127.0.0.1', port }, async () => {
      try {
        for (let i = 0; i < reqBytes.length; i++) {
          sock.write(reqBytes.subarray(i, i + 1));
          await sleep(1);
        }
        sock.end();
      } catch (err) {
        reject(err);
      }
    });
    const chunks = [];
    sock.on('data', (chunk) => chunks.push(chunk));
    sock.on('end', () => resolve(Buffer.concat(chunks).toString('utf8')));
    sock.on('error', reject);
    sock.setTimeout(5000, () => {
      sock.destroy(new Error('Slow TCP timeout'));
    });
  });
  assert.ok(
    slowResp.startsWith('HTTP/1.1 200 '),
    `[${modeLabel}] expected 200 OK for 1-byte-at-a-time TCP write, got: ${slowResp.slice(0, 80)}`,
  );

  // 7. Early client disconnect during large /compiler.wasm transfer (SIGPIPE / EPIPE regression)
  for (const mode of ['immediate', 'on-first-chunk']) {
    await new Promise((resolve, reject) => {
      const sock = net.createConnection({ host: '127.0.0.1', port }, () => {
        sock.write('GET /compiler.wasm HTTP/1.1\r\nHost: localhost\r\n\r\n', () => {
          if (mode === 'immediate') {
            sock.destroy();
            resolve();
          }
        });
      });
      if (mode === 'on-first-chunk') {
        sock.once('data', () => {
          sock.destroy();
          resolve();
        });
      }
      sock.on('error', (err) => {
        if (err && (err.code === 'ECONNRESET' || err.code === 'EPIPE')) {
          resolve();
        } else {
          reject(err);
        }
      });
      sock.on('close', () => resolve());
      sock.setTimeout(5000, () => {
        sock.destroy(new Error(`Early disconnect (${mode}) timeout`));
      });
    });
    await sleep(20);
  }

  // 8. TCP RST (ECONNRESET) during HTTP request read (SIGILL / crash regression)
  for (const rstMode of ['immediate', 'after-partial-header', 'after-complete-header-line']) {
    await new Promise((resolve, reject) => {
      const sock = net.createConnection({ host: '127.0.0.1', port }, () => {
        if (rstMode === 'immediate') {
          sock.resetAndDestroy();
          resolve();
        } else if (rstMode === 'after-partial-header') {
          sock.write('GET / HTTP/1.1\r\nHost: local', () => {
            sock.resetAndDestroy();
            resolve();
          });
        } else {
          sock.write('GET / HTTP/1.1\r\nHost: localhost\r\n', () => {
            sock.resetAndDestroy();
            resolve();
          });
        }
      });
      sock.on('error', (err) => {
        if (err && (err.code === 'ECONNRESET' || err.code === 'EPIPE')) {
          resolve();
        } else {
          reject(err);
        }
      });
      sock.on('close', () => resolve());
      sock.setTimeout(5000, () => {
        sock.destroy(new Error(`TCP RST (${rstMode}) timeout`));
      });
    });
    await sleep(20);
  }

  // Verify server is still alive and serving 200 OK after all adversarial inputs
  const aliveRes = await httpGet(port, '/');
  assert.equal(aliveRes.statusCode, 200, `[${modeLabel}] server must remain alive after adversarial requests`);
}

// Test 1: Embedded mode (<ip> <port>)
{
  const srv = await startServerWithArgs([], workspaceRoot);
  try {
    await verifyServerRoutes(srv.port, 'embedded');
    await verifyAdversarialHttp(srv.port, 'embedded');
  } finally {
    await srv.stop();
  }
}

async function runExpectingFailure(args, cwd) {
  return new Promise((resolve, reject) => {
    const child = spawn(serverBin, args, {
      cwd,
      stdio: ['ignore', 'pipe', 'pipe'],
    });

    let stdout = '';
    let stderr = '';
    child.stdout?.on('data', (d) => { stdout += d.toString('utf8'); });
    child.stderr?.on('data', (d) => { stderr += d.toString('utf8'); });

    let settled = false;
    const timer = setTimeout(() => {
      if (settled) return;
      settled = true;
      child.kill('SIGKILL');
      reject(new Error(`Server did not exit for invalid args: ${args.join(' ')}`));
    }, 5000);

    child.on('error', (err) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      reject(err);
    });

    child.on('exit', (code, signal) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      resolve({ code, signal, stdout, stderr });
    });
  });
}

// Test 2: Invalid CLI arguments (arg counts, invalid IPv4, invalid ports)
{
  for (const args of [
    [],
    ['127.0.0.1'],
    ['127.0.0.1', '8080', 'extra'],
    ['127.0.0.1', '8080', 'compiler.wasm', 'stdlib.list'],
    ['999.999.999.999', '8080'],
    ['256.0.0.1', '8080'],
    ['127.0.0.1.1', '8080'],
    ['127..0.1', '8080'],
    ['127.0.0.1', '-1'],
    ['127.0.0.1', '65536'],
    ['127.0.0.1', '99999'],
    ['127.0.0.1', 'abc'],
  ]) {
    const res = await runExpectingFailure(args, workspaceRoot);
    assert.equal(res.code, 1, `Expected exit code 1 for args [${args.join(', ')}], got ${res.code}`);
    assert.ok(res.stderr.trim().length > 0, `Expected non-empty stderr for args [${args.join(', ')}]`);
  }
}

console.log('server-test: ALL PASSED (embedded mode, adversarial HTTP, invalid CLI checks)');
