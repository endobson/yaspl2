const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

const WASI_ESUCCESS = 0;
const WASI_EBADF = 8;
const WASI_EFAULT = 21;

export class WasiExit extends Error {
  constructor(code) {
    const exitCode = code >>> 0;
    super(`WASI process exited with code ${exitCode}`);
    this.name = 'WasiExit';
    this.code = exitCode;
  }
}

function normalizeBytes(input) {
  if (input instanceof Uint8Array) {
    return input;
  }
  if (input instanceof ArrayBuffer) {
    return new Uint8Array(input);
  }
  if (ArrayBuffer.isView(input)) {
    return new Uint8Array(input.buffer, input.byteOffset, input.byteLength);
  }
  if (typeof input === 'string') {
    return textEncoder.encode(input);
  }
  return new Uint8Array(0);
}

function concatChunks(chunks) {
  let total = 0;
  for (const chunk of chunks) {
    total += chunk.length;
  }
  const result = new Uint8Array(total);
  let offset = 0;
  for (const chunk of chunks) {
    result.set(chunk, offset);
    offset += chunk.length;
  }
  return result;
}

export async function runWasi(
  wasmModuleOrBytes,
  { stdin = new Uint8Array(0), args = ['prog'], onStdout, onStderr } = {},
) {
  const stdinBytes = normalizeBytes(stdin);
  let stdinOffset = 0;

  const encodedArgs = args.map((arg) => textEncoder.encode(String(arg)));
  let totalArgBufSize = 0;
  for (const argBytes of encodedArgs) {
    totalArgBufSize += argBytes.length + 1;
  }

  const stdoutChunks = [];
  const stderrChunks = [];
  const closedFds = new Set();
  let memory = null;

  const wasiSnapshotPreview1 = {
    fd_write(fd, iovsPtr, iovsLen, nwrittenPtr) {
      if ((fd !== 1 && fd !== 2) || closedFds.has(fd)) {
        return WASI_EBADF;
      }
      // Re-create views on every call because memory.grow detaches old buffers.
      const view = new DataView(memory.buffer);
      const mem = new Uint8Array(memory.buffer);
      const count = iovsLen >>> 0;
      const base = iovsPtr >>> 0;
      const nwritten = nwrittenPtr >>> 0;
      if (nwritten + 4 > mem.length || base + count * 8 > mem.length) {
        return WASI_EFAULT;
      }

      const chunks = [];
      let totalWritten = 0;

      for (let i = 0; i < count; i++) {
        const iovOffset = base + i * 8;
        const ptr = view.getUint32(iovOffset, true);
        const len = view.getUint32(iovOffset + 4, true);
        if (ptr > mem.length || ptr + len > mem.length) {
          return WASI_EFAULT;
        }
        if (len > 0) {
          chunks.push(mem.slice(ptr, ptr + len));
          totalWritten += len;
        }
      }

      for (const chunk of chunks) {
        if (fd === 1) {
          stdoutChunks.push(chunk);
          if (onStdout) {
            onStdout(chunk);
          }
        } else {
          stderrChunks.push(chunk);
          if (onStderr) {
            onStderr(chunk);
          }
        }
      }

      view.setUint32(nwritten, totalWritten >>> 0, true);
      return WASI_ESUCCESS;
    },

    fd_read(fd, iovsPtr, iovsLen, nreadPtr) {
      if (fd !== 0 || closedFds.has(fd)) {
        return WASI_EBADF;
      }
      const view = new DataView(memory.buffer);
      const mem = new Uint8Array(memory.buffer);
      const count = iovsLen >>> 0;
      const base = iovsPtr >>> 0;
      const nread = nreadPtr >>> 0;
      if (nread + 4 > mem.length || base + count * 8 > mem.length) {
        return WASI_EFAULT;
      }

      const iovs = [];
      for (let i = 0; i < count; i++) {
        const iovOffset = base + i * 8;
        const ptr = view.getUint32(iovOffset, true);
        const len = view.getUint32(iovOffset + 4, true);
        if (ptr > mem.length || ptr + len > mem.length) {
          return WASI_EFAULT;
        }
        iovs.push({ ptr, len });
      }

      let totalRead = 0;
      for (const { ptr, len } of iovs) {
        if (stdinOffset >= stdinBytes.length) {
          break;
        }
        const remaining = stdinBytes.length - stdinOffset;
        const toCopy = Math.min(len, remaining);
        if (toCopy > 0) {
          mem.set(stdinBytes.subarray(stdinOffset, stdinOffset + toCopy), ptr);
          stdinOffset += toCopy;
          totalRead += toCopy;
        }
      }

      view.setUint32(nread, totalRead >>> 0, true);
      return WASI_ESUCCESS;
    },

    proc_exit(code) {
      throw new WasiExit(code);
    },

    args_sizes_get(argcPtr, argvBufSizePtr) {
      const view = new DataView(memory.buffer);
      const mem = new Uint8Array(memory.buffer);
      const argc = argcPtr >>> 0;
      const argvBufSize = argvBufSizePtr >>> 0;
      if (argc + 4 > mem.length || argvBufSize + 4 > mem.length) {
        return WASI_EFAULT;
      }
      view.setUint32(argc, encodedArgs.length >>> 0, true);
      view.setUint32(argvBufSize, totalArgBufSize >>> 0, true);
      return WASI_ESUCCESS;
    },

    args_get(argvPtr, argvBufPtr) {
      const view = new DataView(memory.buffer);
      const mem = new Uint8Array(memory.buffer);
      const argvBase = argvPtr >>> 0;
      let bufOffset = argvBufPtr >>> 0;
      if (
        argvBase + encodedArgs.length * 4 > mem.length ||
        bufOffset + totalArgBufSize > mem.length
      ) {
        return WASI_EFAULT;
      }

      for (let i = 0; i < encodedArgs.length; i++) {
        view.setUint32(argvBase + i * 4, bufOffset >>> 0, true);
        const argBytes = encodedArgs[i];
        mem.set(argBytes, bufOffset);
        mem[bufOffset + argBytes.length] = 0;
        bufOffset += argBytes.length + 1;
      }

      return WASI_ESUCCESS;
    },

    fd_close(fd) {
      if ((fd !== 0 && fd !== 1 && fd !== 2) || closedFds.has(fd)) {
        return WASI_EBADF;
      }
      closedFds.add(fd);
      return WASI_ESUCCESS;
    },
  };

  const wasmModule =
    wasmModuleOrBytes instanceof WebAssembly.Module
      ? wasmModuleOrBytes
      : await WebAssembly.compile(wasmModuleOrBytes);

  const instance = await WebAssembly.instantiate(wasmModule, {
    wasi_snapshot_preview1: wasiSnapshotPreview1,
  });

  memory = instance.exports.memory;
  if (!memory) {
    throw new Error('Wasm module does not export memory');
  }
  if (typeof instance.exports._start !== 'function') {
    throw new Error('Wasm module does not export _start');
  }

  let exitCode = 0;
  try {
    instance.exports._start();
  } catch (err) {
    if (err instanceof WasiExit) {
      exitCode = err.code;
    } else {
      const stdout = concatChunks(stdoutChunks);
      const stderr = concatChunks(stderrChunks);
      const stderrText = textDecoder.decode(stderr).trim();
      const baseMsg = err && err.message ? err.message : String(err);
      const fullMsg = stderrText ? `${baseMsg}\n${stderrText}` : baseMsg;
      const trap = new Error(fullMsg, { cause: err });
      trap.name = 'WasiTrapError';
      trap.stdout = stdout;
      trap.stderr = stderr;
      trap.trapError = err;
      throw trap;
    }
  }

  return {
    exitCode,
    stdout: concatChunks(stdoutChunks),
    stderr: concatChunks(stderrChunks),
  };
}
