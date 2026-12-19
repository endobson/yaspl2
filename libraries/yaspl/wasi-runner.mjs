#!/usr/bin/env node
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { WASI } from 'node:wasi';

export function retryViaRoot(memory, pathBytes, avoidStart, avoidEnd, callFn) {
  const mem = new Uint8Array(memory.buffer);
  let scratch = Math.max(32, avoidEnd);
  if (scratch + pathBytes.length > mem.length) {
    if (32 + pathBytes.length <= avoidStart) {
      scratch = 32;
    } else {
      return null;
    }
  }
  const saved = mem.slice(scratch, scratch + pathBytes.length);
  try {
    mem.set(pathBytes, scratch);
    return callFn(scratch, pathBytes.length);
  } finally {
    mem.set(saved, scratch);
  }
}

export function createWrappedWasi(baseWasi, getMemory) {
  let cwdFd = -1;
  let rootFd = -1;

  const canResolveHostTarget = (relPath, checkParent, useLstat) => {
    try {
      const target = path.resolve(relPath);
      if (checkParent) {
        return fs.existsSync(path.dirname(target));
      }
      if (useLstat) {
        fs.lstatSync(target);
        return true;
      }
      return fs.existsSync(target);
    } catch {
      return false;
    }
  };
  const shouldRetryViaRoot = (err, relPath, checkParent, useLstat) =>
    err === 76 || (err === 44 && canResolveHostTarget(relPath, checkParent, useLstat));
  const toRootRelBytes = (relPath) => {
    const absRel = path.posix.relative('/', path.resolve(relPath)) || '.';
    return Buffer.from(absRel, 'utf8');
  };

  // Fallback for Bazel runfiles: relative data files are symlinks whose targets
  // live outside `.`, which Node's uvwasi rejects under the `.` preopen even
  // though they resolve cleanly under the `/` preopen.
  return {
    ...baseWasi,
    fd_prestat_dir_name(fd, pathPtr, pathLen) {
      const ptr = pathPtr >>> 0;
      const len = pathLen >>> 0;
      const err = baseWasi.fd_prestat_dir_name(fd, ptr, len);
      const memory = getMemory();
      if (err === 0 && memory) {
        const name = Buffer.from(memory.buffer, ptr, len).toString('utf8').replace(/\0+$/, '');
        if (name === '.' || name === './') cwdFd = fd;
        if (name === '/') rootFd = fd;
      }
      return err;
    },
    path_open(dirfd, dirflags, pathPtr, pathLen, oflags, rightsBase, rightsInheriting, fdflags, openedFdPtr) {
      const ptr = pathPtr >>> 0;
      const len = pathLen >>> 0;
      const fdOut = openedFdPtr >>> 0;
      const err = baseWasi.path_open(
        dirfd, dirflags, ptr, len, oflags, rightsBase, rightsInheriting, fdflags, fdOut);
      const memory = getMemory();
      if (len > 0 && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, ptr, len).toString('utf8');
        if (shouldRetryViaRoot(err, relPath, (oflags & 1) !== 0, (dirflags & 1) === 0)) {
          const retry = retryViaRoot(
            memory,
            toRootRelBytes(relPath),
            fdOut,
            fdOut + 4,
            (scratchPtr, scratchLen) => baseWasi.path_open(
              rootFd, dirflags, scratchPtr, scratchLen, oflags, rightsBase, rightsInheriting, fdflags, fdOut));
          if (retry !== null) return retry;
        }
      }
      return err;
    },
    path_unlink_file(dirfd, pathPtr, pathLen) {
      const ptr = pathPtr >>> 0;
      const len = pathLen >>> 0;
      const err = baseWasi.path_unlink_file(dirfd, ptr, len);
      const memory = getMemory();
      if (len > 0 && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, ptr, len).toString('utf8');
        if (shouldRetryViaRoot(err, relPath, false, true)) {
          const retry = retryViaRoot(
            memory,
            toRootRelBytes(relPath),
            0,
            0,
            (scratchPtr, scratchLen) => baseWasi.path_unlink_file(rootFd, scratchPtr, scratchLen));
          if (retry !== null) return retry;
        }
      }
      return err;
    },
    path_create_directory(dirfd, pathPtr, pathLen) {
      const ptr = pathPtr >>> 0;
      const len = pathLen >>> 0;
      const err = baseWasi.path_create_directory(dirfd, ptr, len);
      const memory = getMemory();
      if (len > 0 && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, ptr, len).toString('utf8');
        if (shouldRetryViaRoot(err, relPath, true, false)) {
          const retry = retryViaRoot(
            memory,
            toRootRelBytes(relPath),
            0,
            0,
            (scratchPtr, scratchLen) => baseWasi.path_create_directory(rootFd, scratchPtr, scratchLen));
          if (retry !== null) return retry;
        }
      }
      return err;
    },
  };
}

async function main() {
  const wasmPath = process.argv[2];
  if (!wasmPath) {
    console.error('Usage: wasi-runner.mjs <file.wasm> [args...]');
    process.exitCode = 1;
    return;
  }

  const bytes = fs.readFileSync(wasmPath);

  const wasi = new WASI({
    version: 'preview1',
    args: [path.basename(wasmPath), ...process.argv.slice(3)],
    env: {},
    preopens: { '.': '.', '/': '/' },
    returnOnExit: true,
  });

  const imports = wasi.getImportObject();
  const baseWasi = imports.wasi_snapshot_preview1;
  let memory = null;
  const wrappedWasi = createWrappedWasi(baseWasi, () => memory);

  const wasmModule = await WebAssembly.compile(bytes);
  const instance = await WebAssembly.instantiate(wasmModule, {
    ...imports,
    wasi_snapshot_preview1: wrappedWasi,
  });
  memory = instance.exports.memory;
  process.exitCode = wasi.start(instance);
}

function isMainModule() {
  if (!process.argv[1]) return false;
  try {
    return fs.realpathSync(process.argv[1]) === fs.realpathSync(fileURLToPath(import.meta.url));
  } catch {
    return false;
  }
}

if (isMainModule()) {
  main().catch((err) => {
    console.error(err);
    process.exitCode = 1;
  });
}
