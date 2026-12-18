import { decodeResponse, encodeRequest } from './protocol.js';
import { DEFAULT_MAX_OUTPUT_BYTES, runWasi } from './wasi.js';

const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

const MAX_COMPILER_STDOUT_BYTES = 32 * 1024 * 1024;
const IMMEDIATE_STREAM_CHUNKS = 8;
const STREAM_FLUSH_INTERVAL_MS = 16;
const STREAM_FLUSH_BYTES = 16 * 1024;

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

function createStreamEmitter(stream, id, postMessage) {
  const decoder = new TextDecoder('utf-8');
  let pendingText = '';
  let lastFlushMs = 0;
  let flushCount = 0;
  let latestMeta = { storedBytes: 0, totalBytes: 0, truncated: false };
  let sentTruncated = false;

  function flush(force = false) {
    const truncatedNewlyReported = latestMeta.truncated && !sentTruncated;
    if (!force && pendingText.length === 0 && !truncatedNewlyReported) {
      return;
    }
    if (pendingText.length > 0 || truncatedNewlyReported) {
      postMessage({
        type: 'output',
        id,
        stream,
        text: pendingText,
        storedBytes: latestMeta.storedBytes,
        totalBytes: latestMeta.totalBytes,
        truncated: latestMeta.truncated,
      });
      pendingText = '';
      lastFlushMs = performance.now();
      flushCount++;
      if (latestMeta.truncated) {
        sentTruncated = true;
      }
    }
  }

  return {
    onChunk(chunk, meta) {
      latestMeta = meta;
      if (chunk && chunk.length > 0) {
        pendingText += decoder.decode(chunk, { stream: true });
      }
      const now = performance.now();
      const truncatedNewlyReported = meta.truncated && !sentTruncated;
      if (
        flushCount < IMMEDIATE_STREAM_CHUNKS ||
        truncatedNewlyReported ||
        pendingText.length >= STREAM_FLUSH_BYTES ||
        now - lastFlushMs >= STREAM_FLUSH_INTERVAL_MS
      ) {
        flush(true);
      }
    },
    finish() {
      const tail = decoder.decode();
      if (tail) {
        pendingText += tail;
      }
      flush(false);
    },
  };
}

export function createWorkerHandler(postMessage) {
  let compilerModule = null;
  let stdlibBytes = new Uint8Array(0);

  async function compileSource(source) {
    if (!compilerModule) {
      throw new Error('Worker not initialized before compile/run');
    }
    const reqBytes = encodeRequest(stdlibBytes, source);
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
      const { id, source } = msg;
      try {
        const result = await compileSource(source);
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
        maxStdoutBytes = DEFAULT_MAX_OUTPUT_BYTES,
        maxStderrBytes = DEFAULT_MAX_OUTPUT_BYTES,
      } = msg;
      try {
        const compiled = await compileSource(source);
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
              stdoutStoredBytes: 0,
              stderrStoredBytes: 0,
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
        const stdoutEmitter = createStreamEmitter('stdout', id, postMessage);
        const stderrEmitter = createStreamEmitter('stderr', id, postMessage);
        const t0 = performance.now();
        try {
          const runRes = await runWasi(compiled.wasm, {
            stdin: stdinBytes,
            args: ['prog'],
            onStdout: stdoutEmitter.onChunk,
            onStderr: stderrEmitter.onChunk,
            maxStdoutBytes,
            maxStderrBytes,
          });
          stdoutEmitter.finish();
          stderrEmitter.finish();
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
              stdoutStoredBytes: runRes.stdout.length,
              stderrStoredBytes: runRes.stderr.length,
              stdoutTruncated: runRes.stdoutTruncated,
              stderrTruncated: runRes.stderrTruncated,
              stdoutTotalBytes: runRes.stdoutTotalBytes,
              stderrTotalBytes: runRes.stderrTotalBytes,
              runMs,
              trapError: null,
            },
          });
        } catch (err) {
          stdoutEmitter.finish();
          stderrEmitter.finish();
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
              stdoutStoredBytes: stdoutBytes.length,
              stderrStoredBytes: stderrBytes.length,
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
