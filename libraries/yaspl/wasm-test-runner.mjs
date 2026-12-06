#!/usr/bin/env node
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { WASI } from 'node:wasi';

function parseArgs(argv) {
  const opts = {
    wasm: null,
    config: null,
    expectedExit: 0,
    expectedStdout: null,
    expectedStderr: null,
    stdin: '',
    args: [],
  };

  for (let i = 2; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === '--wasm') {
      opts.wasm = argv[++i];
    } else if (arg === '--config') {
      opts.config = argv[++i];
    } else if (arg === '--expected-exit') {
      opts.expectedExit = Number(argv[++i]);
    } else if (arg === '--expected-stdout') {
      opts.expectedStdout = argv[++i];
    } else if (arg === '--expected-stderr') {
      opts.expectedStderr = argv[++i];
    } else if (arg === '--stdin') {
      opts.stdin = argv[++i];
    } else if (arg === '--arg') {
      opts.args.push(argv[++i]);
    } else {
      throw new Error(`Unknown argument: ${arg}`);
    }
  }

  if (opts.config !== null) {
    const cfg = JSON.parse(fs.readFileSync(opts.config, 'utf8'));
    if (cfg.expected_exit_code !== undefined) {
      opts.expectedExit = cfg.expected_exit_code;
    }
    if (cfg.check_stdout) {
      opts.expectedStdout = cfg.expected_stdout ?? '';
    }
    if (cfg.check_stderr) {
      opts.expectedStderr = cfg.expected_stderr ?? '';
    }
    if (cfg.stdin !== undefined) {
      opts.stdin = cfg.stdin;
    }
    if (Array.isArray(cfg.wasm_args)) {
      opts.args = [...cfg.wasm_args, ...opts.args];
    }
  }

  if (!opts.wasm) {
    throw new Error('Missing required --wasm <path> argument');
  }

  return opts;
}

async function main() {
  const opts = parseArgs(process.argv);

  if (!fs.existsSync(opts.wasm)) {
    console.error(`Missing wasm file: ${opts.wasm}`);
    process.exit(1);
  }

  const bytes = fs.readFileSync(opts.wasm);
  if (!WebAssembly.validate(bytes)) {
    console.error(`WebAssembly.validate() failed for ${opts.wasm}`);
    process.exit(1);
  }

  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'yaspl2-wasm-test-'));
  let stdinFd = null;
  let stdoutFd = null;
  let stderrFd = null;
  let exitWith = 0;

  try {
    const stdinPath = path.join(tmpDir, 'stdin.bin');
    const stdoutPath = path.join(tmpDir, 'stdout.bin');
    const stderrPath = path.join(tmpDir, 'stderr.bin');

    fs.writeFileSync(stdinPath, Buffer.from(opts.stdin, 'utf8'));
    stdinFd = fs.openSync(stdinPath, 'r');
    stdoutFd = fs.openSync(stdoutPath, 'w');
    stderrFd = fs.openSync(stderrPath, 'w');

    const wasi = new WASI({
      version: 'preview1',
      args: [path.basename(opts.wasm), ...opts.args],
      env: {},
      returnOnExit: true,
      stdin: stdinFd,
      stdout: stdoutFd,
      stderr: stderrFd,
    });

    const wasmModule = await WebAssembly.compile(bytes);
    const instance = await WebAssembly.instantiate(wasmModule, wasi.getImportObject());
    const exitCode = wasi.start(instance);

    fs.closeSync(stdinFd);
    stdinFd = null;
    fs.closeSync(stdoutFd);
    stdoutFd = null;
    fs.closeSync(stderrFd);
    stderrFd = null;

    const actualStdout = fs.readFileSync(stdoutPath, 'utf8');
    const actualStderr = fs.readFileSync(stderrPath, 'utf8');

    let ok = true;
    if (exitCode !== opts.expectedExit) {
      console.error(`Expected exit code ${opts.expectedExit}, got ${exitCode}`);
      ok = false;
    }

    if (opts.expectedStdout !== null) {
      if (actualStdout !== opts.expectedStdout) {
        console.error(
          `Stdout mismatch.\nExpected: ${JSON.stringify(opts.expectedStdout)}\nActual:   ${JSON.stringify(actualStdout)}`
        );
        ok = false;
      }
    } else if (actualStdout.length > 0) {
      process.stdout.write(actualStdout);
    }

    if (opts.expectedStderr !== null) {
      if (actualStderr !== opts.expectedStderr) {
        console.error(
          `Stderr mismatch.\nExpected: ${JSON.stringify(opts.expectedStderr)}\nActual:   ${JSON.stringify(actualStderr)}`
        );
        ok = false;
      }
    } else if (actualStderr.length > 0) {
      process.stderr.write(actualStderr);
    }

    if (!ok) {
      if (opts.expectedStdout !== null && actualStdout.length > 0) {
        console.error(`Captured stdout:\n${actualStdout}`);
      }
      if (opts.expectedStderr !== null && actualStderr.length > 0) {
        console.error(`Captured stderr:\n${actualStderr}`);
      }
      exitWith = 1;
    }
  } finally {
    if (stdinFd !== null) {
      try { fs.closeSync(stdinFd); } catch {}
    }
    if (stdoutFd !== null) {
      try { fs.closeSync(stdoutFd); } catch {}
    }
    if (stderrFd !== null) {
      try { fs.closeSync(stderrFd); } catch {}
    }
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }

  if (exitWith !== 0) {
    process.exit(exitWith);
  }
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
