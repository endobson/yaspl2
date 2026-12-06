#!/usr/bin/env node
import fs from 'node:fs';
import path from 'node:path';
import { WASI } from 'node:wasi';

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
    returnOnExit: true,
  });

  const wasmModule = await WebAssembly.compile(bytes);
  const instance = await WebAssembly.instantiate(wasmModule, wasi.getImportObject());
  process.exitCode = wasi.start(instance);
}

main().catch((err) => {
  console.error(err);
  process.exitCode = 1;
});
