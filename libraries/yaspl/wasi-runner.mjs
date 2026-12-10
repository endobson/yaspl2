#!/usr/bin/env node
import fs from 'node:fs';
import path from 'node:path';
import { WASI } from 'node:wasi';

function retryViaRoot(memory, pathBytes, avoidEnd, callFn) {
  const mem = new Uint8Array(memory.buffer);
  const scratch = Math.max(32, avoidEnd);
  if (scratch + pathBytes.length > mem.length) {
    return null;
  }
  const saved = mem.slice(scratch, scratch + pathBytes.length);
  try {
    mem.set(pathBytes, scratch);
    return callFn(scratch, pathBytes.length);
  } finally {
    mem.set(saved, scratch);
  }
}

async function main() {
  const wasmPath = process.argv[2];
  if (!wasmPath) {
    console.error('Usage: wasi-runner.mjs <file.wasm> [args...]');
    process.exitCode = 1;
    return;
  }

  const bytes = fs.readFileSync(wasmPath);
  if (!WebAssembly.validate(bytes)) {
    console.error(`WebAssembly.validate() failed for ${wasmPath}`);
    process.exitCode = 1;
    return;
  }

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
  let cwdFd = -1;
  let rootFd = -1;

  const isEscapeErr = (err) => err === 44 || err === 76; // ENOENT or ENOTCAPABLE
  const toRootRelBytes = (relPath) => {
    const absRel = path.posix.relative('/', path.resolve(relPath)) || '.';
    return Buffer.from(absRel, 'utf8');
  };

  // Fallback for Bazel runfiles: relative data files are symlinks whose targets
  // live outside `.`, which Node's uvwasi rejects under the `.` preopen even
  // though they resolve cleanly under the `/` preopen.
  const wrappedWasi = {
    ...baseWasi,
    fd_prestat_dir_name(fd, pathPtr, pathLen) {
      const err = baseWasi.fd_prestat_dir_name(fd, pathPtr, pathLen);
      if (err === 0 && memory) {
        const name = Buffer.from(memory.buffer, pathPtr, pathLen).toString('utf8');
        if (name === '.') cwdFd = fd;
        if (name === '/') rootFd = fd;
      }
      return err;
    },
    path_open(dirfd, dirflags, pathPtr, pathLen, oflags, rightsBase, rightsInheriting, fdflags, openedFdPtr) {
      const err = baseWasi.path_open(
        dirfd, dirflags, pathPtr, pathLen, oflags, rightsBase, rightsInheriting, fdflags, openedFdPtr);
      if (pathLen > 0 && isEscapeErr(err) && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, pathPtr, pathLen).toString('utf8');
        const retry = retryViaRoot(
          memory,
          toRootRelBytes(relPath),
          openedFdPtr + 4,
          (ptr, len) => baseWasi.path_open(
            rootFd, dirflags, ptr, len, oflags, rightsBase, rightsInheriting, fdflags, openedFdPtr));
        if (retry !== null) return retry;
      }
      return err;
    },
    path_unlink_file(dirfd, pathPtr, pathLen) {
      const err = baseWasi.path_unlink_file(dirfd, pathPtr, pathLen);
      if (pathLen > 0 && isEscapeErr(err) && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, pathPtr, pathLen).toString('utf8');
        const retry = retryViaRoot(
          memory,
          toRootRelBytes(relPath),
          0,
          (ptr, len) => baseWasi.path_unlink_file(rootFd, ptr, len));
        if (retry !== null) return retry;
      }
      return err;
    },
    path_create_directory(dirfd, pathPtr, pathLen) {
      const err = baseWasi.path_create_directory(dirfd, pathPtr, pathLen);
      if (pathLen > 0 && isEscapeErr(err) && dirfd === cwdFd && rootFd >= 0 && memory) {
        const relPath = Buffer.from(memory.buffer, pathPtr, pathLen).toString('utf8');
        const retry = retryViaRoot(
          memory,
          toRootRelBytes(relPath),
          0,
          (ptr, len) => baseWasi.path_create_directory(rootFd, ptr, len));
        if (retry !== null) return retry;
      }
      return err;
    },
  };

  const wasmModule = await WebAssembly.compile(bytes);
  const instance = await WebAssembly.instantiate(wasmModule, {
    ...imports,
    wasi_snapshot_preview1: wrappedWasi,
  });
  memory = instance.exports.memory;
  process.exitCode = wasi.start(instance);
}

main().catch((err) => {
  console.error(err);
  process.exitCode = 1;
});
