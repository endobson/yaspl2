import http from 'node:http';
import net from 'node:net';
import { spawn } from 'node:child_process';

export {
  decodeResponse as decodeCompilerResponse,
  encodeRequest as encodeCompilerRequest,
} from '../web/protocol.js';

/**
 * Normalizes /stdlib.json (array of {name, source} or object {[name]: source})
 * into Array<{name: string, source: string}>.
 *
 * @param {string} jsonText
 * @returns {Array<{name: string, source: string}>}
 */
export function parseStdlibJson(jsonText) {
  if (typeof jsonText !== 'string') {
    throw new TypeError('parseStdlibJson expects a JSON string');
  }
  const parsed = JSON.parse(jsonText);

  if (Array.isArray(parsed)) {
    return parsed.map((entry, idx) => {
      if (!entry || typeof entry !== 'object') {
        throw new Error(`Invalid stdlib entry at index ${idx}: expected object`);
      }
      const name = entry.name !== undefined ? entry.name : entry.path;
      if (typeof name !== 'string' || typeof entry.source !== 'string') {
        throw new Error(`Invalid stdlib entry at index ${idx}: expected string name and source`);
      }
      return { name, source: entry.source };
    });
  }

  if (parsed && typeof parsed === 'object') {
    return Object.entries(parsed).map(([name, source]) => {
      if (typeof source !== 'string') {
        throw new Error(`Invalid stdlib entry for "${name}": expected string source`);
      }
      return { name, source };
    });
  }

  throw new Error('Invalid stdlib.json: expected JSON array or object');
}

/**
 * Performs an HTTP/1.1 GET request against 127.0.0.1:<port><path>.
 *
 * @param {number} port
 * @param {string} reqPath
 * @returns {Promise<{ statusCode: number, headers: Record<string, string | string[] | undefined>, body: Buffer }>}
 */
export function httpGet(port, reqPath) {
  return new Promise((resolve, reject) => {
    const req = http.request(
      {
        hostname: '127.0.0.1',
        port,
        path: reqPath,
        method: 'GET',
        agent: false,
        headers: {
          Connection: 'close',
        },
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
      }
    );
    req.setTimeout(5000, () => {
      req.destroy(new Error(`HTTP GET timeout for ${reqPath}`));
    });
    req.on('error', reject);
    req.end();
  });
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

function sleep(ms) {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

/**
 * Spawns live-runtime-server on a free ephemeral port on 127.0.0.1,
 * waits until GET / responds, and returns { port, stop() }.
 *
 * @param {string} serverBin
 * @returns {Promise<{ port: number, stop: () => Promise<void> }>}
 */
export async function startServer(serverBin) {
  const port = await getFreePort();
  const child = spawn(serverBin, ['127.0.0.1', String(port)], {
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
    if (exited) {
      return;
    }
    child.kill('SIGTERM');
    const timer = setTimeout(() => {
      if (!exited) {
        child.kill('SIGKILL');
      }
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
      throw new Error(`Failed to spawn server "${serverBin}": ${spawnErr.message}`, { cause: spawnErr });
    }
    if (exited) {
      throw new Error(
        `Server exited prematurely (code=${exitInfo?.code}, signal=${exitInfo?.signal})\nstdout: ${stdout}\nstderr: ${stderr}`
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
    if (spawnErr) {
      throw new Error(`Failed to spawn server "${serverBin}": ${spawnErr.message}`, { cause: spawnErr });
    }
    await sleep(25);
  }

  await stop();
  throw new Error(`Timed out waiting for server on 127.0.0.1:${port}: ${lastErr?.message ?? 'unknown error'}`);
}

/**
 * Loads /wasi.js as an ESM module without DOM globals.
 *
 * @param {string} wasiJsSource
 * @returns {Promise<Record<string, any>>}
 */
export async function loadWasiModule(wasiJsSource) {
  if (typeof wasiJsSource !== 'string' || wasiJsSource.length === 0) {
    throw new Error('loadWasiModule expects non-empty JS source');
  }

  const b64 = Buffer.from(wasiJsSource, 'utf8').toString('base64');
  const dataUrl = `data:text/javascript;base64,${b64}`;
  return await import(dataUrl);
}
