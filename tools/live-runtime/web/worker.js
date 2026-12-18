import { decodeResponse, encodeRequest } from './protocol.js';
import { DEFAULT_MAX_OUTPUT_BYTES, runWasi } from './wasi.js';

const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

const MAX_COMPILER_STDOUT_BYTES = 32 * 1024 * 1024;

function normalizeBinary(bytes) {
  if (bytes == null) {
    return new Uint8Array(0);
  }
  if (bytes instanceof Uint8Array) {
    return bytes;
  }
  if (bytes instanceof ArrayBuffer) {
    return new Uint8Array(bytes);
  }
  if (ArrayBuffer.isView(bytes)) {
    return new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  }
  throw new TypeError('Expected binary buffer for stdlibBytes');
}

export function createWorkerHandler(postMessage) {
  let compilerModule = null;
  let stdlibBytes = new Uint8Array(0);

  async function compileSource(source, extraLibs = []) {
    if (!compilerModule) {
      throw new Error('Worker not initialized before compile/run');
    }
    const reqBytes = encodeRequest(stdlibBytes, source, extraLibs);
    const t0 = performance.now();
    const res = await runWasi(compilerModule, {
      stdin: reqBytes,
      args: ['compiler'],
      maxStdoutBytes: MAX_COMPILER_STDOUT_BYTES,
      maxStderrBytes: DEFAULT_MAX_OUTPUT_BYTES,
    });
    const compileMs = performance.now() - t0;
    if (res.exitCode !== 0) {
      const stderrText = textDecoder.decode(res.stderr).trim();
      throw new Error(
        `Compiler exited with code ${res.exitCode}${stderrText ? `: ${stderrText}` : ''}`,
      );
    }
    if (res.stdoutTruncated) {
      throw new Error('Compiler output exceeded maximum response buffer');
    }
    const response = decodeResponse(res.stdout);
    return {
      ...response,
      compileMs,
    };
  }

  return async function handleMessage(msg) {
    if (!msg || typeof msg !== 'object') {
      return;
    }

    if (msg.type === 'init') {
      try {
        compilerModule =
          msg.compilerModule instanceof WebAssembly.Module
            ? msg.compilerModule
            : await WebAssembly.compile(normalizeBinary(msg.compilerModule));
        stdlibBytes = normalizeBinary(msg.stdlibBytes);
        postMessage({ type: 'ready' });
      } catch (err) {
        postMessage({ type: 'error', id: null, message: err?.message || String(err) });
      }
      return;
    }

    if (msg.type === 'compile') {
      const { id, source, extraLibs = [] } = msg;
      try {
        const result = await compileSource(source, extraLibs);
        postMessage({ type: 'compileResult', id, result });
      } catch (err) {
        postMessage({ type: 'error', id, message: err?.message || String(err) });
      }
      return;
    }

    if (msg.type === 'run') {
      const {
        id,
        source,
        stdin = '',
        extraLibs = [],
        maxStdoutBytes = DEFAULT_MAX_OUTPUT_BYTES,
        maxStderrBytes = DEFAULT_MAX_OUTPUT_BYTES,
      } = msg;
      try {
        const compiled = await compileSource(source, extraLibs);
        if (!compiled.ok) {
          postMessage({
            type: 'runResult',
            id,
            result: {
              ...compiled,
              compiled: false,
              exitCode: null,
              stdout: '',
              stderr: '',
              stdoutBytes: new Uint8Array(0),
              stderrBytes: new Uint8Array(0),
              stdoutTruncated: false,
              stderrTruncated: false,
              stdoutTotalBytes: 0,
              stderrTotalBytes: 0,
              runMs: 0,
              trapError: null,
            },
          });
          return;
        }

        const stdinBytes =
          stdin == null
            ? new Uint8Array(0)
            : stdin instanceof Uint8Array
              ? stdin
              : textEncoder.encode(String(stdin));
        const t0 = performance.now();
        try {
          const runRes = await runWasi(compiled.wasm, {
            stdin: stdinBytes,
            args: ['prog'],
            maxStdoutBytes,
            maxStderrBytes,
          });
          const runMs = performance.now() - t0;
          postMessage({
            type: 'runResult',
            id,
            result: {
              ...compiled,
              compiled: true,
              exitCode: runRes.exitCode,
              stdout: textDecoder.decode(runRes.stdout),
              stderr: textDecoder.decode(runRes.stderr),
              stdoutBytes: runRes.stdout,
              stderrBytes: runRes.stderr,
              stdoutTruncated: runRes.stdoutTruncated,
              stderrTruncated: runRes.stderrTruncated,
              stdoutTotalBytes: runRes.stdoutTotalBytes,
              stderrTotalBytes: runRes.stderrTotalBytes,
              runMs,
              trapError: null,
            },
          });
        } catch (err) {
          const runMs = performance.now() - t0;
          const stdoutBytes =
            err.stdout instanceof Uint8Array ? err.stdout : new Uint8Array(0);
          const stderrBytes =
            err.stderr instanceof Uint8Array ? err.stderr : new Uint8Array(0);
          const trapMsg =
            err.message || (err.trapError && err.trapError.message) || String(err);
          postMessage({
            type: 'runResult',
            id,
            result: {
              ...compiled,
              compiled: true,
              exitCode: null,
              stdout: textDecoder.decode(stdoutBytes),
              stderr: textDecoder.decode(stderrBytes),
              stdoutBytes,
              stderrBytes,
              stdoutTruncated: Boolean(err.stdoutTruncated),
              stderrTruncated: Boolean(err.stderrTruncated),
              stdoutTotalBytes: err.stdoutTotalBytes || stdoutBytes.length,
              stderrTotalBytes: err.stderrTotalBytes || stderrBytes.length,
              runMs,
              trapError: trapMsg,
            },
          });
        }
      } catch (err) {
        postMessage({ type: 'error', id, message: err?.message || String(err) });
      }
    }
  };
}

if (
  typeof self !== 'undefined' &&
  typeof self.postMessage === 'function' &&
  typeof self.addEventListener === 'function' &&
  typeof window === 'undefined' &&
  typeof process === 'undefined'
) {
  const handler = createWorkerHandler((msg) => self.postMessage(msg));
  self.addEventListener('message', (event) => {
    void handler(event.data);
  });
}
