import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { after, before, describe, it } from 'node:test';
import { pathToFileURL } from 'node:url';

function resolveRunfile(relPath) {
  const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
  if (!runfilesDir) {
    throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
  }
  const workspace = process.env.TEST_WORKSPACE || '_main';
  return path.join(runfilesDir, workspace, relPath);
}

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

const { EXAMPLES } = await import(pathToFileURL(examplesJsPath).href);
const appMod = await import(pathToFileURL(appJsPath).href);
const { decodeResponse, encodeRequest } = await import(pathToFileURL(protocolJsPath).href);
const { runWasi } = await import(pathToFileURL(wasiJsPath).href);

const compilerWasmBytes = new Uint8Array(fs.readFileSync(compilerWasmPath));
const stdlibBytes = new Uint8Array(fs.readFileSync(stdlibBinPath));
const compilerModule = await WebAssembly.compile(compilerWasmBytes);

let tmpDir = null;

before(() => {
  tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'static-site-examples-test-'));
});

after(() => {
  if (tmpDir) {
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
});

async function compileWithJs(source) {
  const reqBytes = encodeRequest(stdlibBytes, source);
  const res = await runWasi(compilerModule, {
    stdin: reqBytes,
    args: ['compiler'],
    maxStdoutBytes: 32 * 1024 * 1024,
  });
  assert.equal(res.exitCode, 0, new TextDecoder().decode(res.stderr));
  return decodeResponse(res.stdout);
}

describe('live-runtime static-site bundle and built-in examples', () => {
  it('produces identical flat static-site.tar archive with all 10 files and relative asset URLs', () => {
    assert.equal(typeof appMod.initApp, 'function');

    const tarList = execFileSync('tar', ['-tf', staticSiteTar], { encoding: 'utf8' })
      .trim()
      .split('\n')
      .map((line) => line.trim().replace(/^\.\//, ''))
      .filter((line) => line.length > 0 && !line.endsWith('/'))
      .sort();

    const fileMap = new Map([
      ['app.js', appJsPath],
      ['compiler.wasm', compilerWasmPath],
      ['examples.js', examplesJsPath],
      ['index.html', indexHtmlPath],
      ['protocol.js', protocolJsPath],
      ['runtime.js', runtimeJsPath],
      ['stdlib.bin', stdlibBinPath],
      ['styles.css', stylesCssPath],
      ['wasi.js', wasiJsPath],
      ['worker.js', workerJsPath],
    ]);

    assert.deepEqual(tarList, Array.from(fileMap.keys()).sort());

    const extractDir = path.join(tmpDir, 'tar-out');
    fs.mkdirSync(extractDir, { recursive: true });
    execFileSync('tar', ['-xf', staticSiteTar, '-C', extractDir]);

    for (const [name, srcPath] of fileMap.entries()) {
      const tarBytes = fs.readFileSync(path.join(extractDir, name));
      const srcBytes = fs.readFileSync(srcPath);
      assert.deepEqual(tarBytes, srcBytes, `static-site.tar content mismatch for ${name}`);
    }

    const htmlText = fs.readFileSync(indexHtmlPath, 'utf8');
    const appText = fs.readFileSync(appJsPath, 'utf8');
    const runtimeText = fs.readFileSync(runtimeJsPath, 'utf8');
    assert.ok(!/["']\/(styles\.css|app\.js)/.test(htmlText), 'index.html must use relative URLs');
    assert.match(htmlText, /href=["']\.\/styles\.css["']/);
    assert.match(htmlText, /src=["']\.\/app\.js["']/);
    assert.ok(
      !/["']\/(compiler\.wasm|stdlib\.bin|examples\.js|runtime\.js|worker\.js)/.test(appText),
      'app.js must use relative URLs',
    );
    assert.match(appText, /\.\/compiler\.wasm/);
    assert.match(appText, /\.\/stdlib\.bin/);
    assert.ok(!/["']\/worker\.js/.test(runtimeText), 'runtime.js must use relative URLs');
  });

  it('compiles and runs all 6 built-in EXAMPLES cleanly via browser WASI runner', async () => {
    const decoder = new TextDecoder();
    const expectedOutputs = {
      hello: (out) => assert.equal(out, 'Hello from Yaspl in WebAssembly!\n'),
      'math-demo': (out) => assert.equal(out, '10! = 3628800\nfib(15) = 610\n'),
      echo: (out) =>
        assert.equal(out, 'Read 26 bytes across 3 segments:\nHello, Yaspl WASI!\nLine 2\n'),
      'word-freq': (out) => {
        assert.match(out, /^Unique words: 5\n/);
        assert.match(out, /^yaspl: 3$/m);
        assert.match(out, /^dict: 1$/m);
        assert.match(out, /^set: 1$/m);
        assert.match(out, /^stdlib: 1$/m);
        assert.match(out, /^wasm: 1$/m);
      },
      'regexp-demo': (out) => {
        assert.match(out, /^yaspl2 -> match$/m);
        assert.match(out, /^yaspl99 -> match$/m);
        assert.match(out, /^yaspl -> no match$/m);
        assert.match(out, /^abc -> no match$/m);
      },
      'expr-eval': (out) => assert.equal(out, '(+ 6 (* 7 5)) = 41\n'),
    };

    assert.equal(EXAMPLES.length, 6);
    for (const ex of EXAMPLES) {
      const compiled = await compileWithJs(ex.source);
      assert.equal(compiled.ok, true, `${ex.id} failed compile: ${compiled.error}`);
      assert.ok(compiled.ir.includes('\n'), `${ex.id} IR must be multi-line`);
      assert.ok(!compiled.ir.includes('NYI'), `${ex.id} IR must have no NYI placeholders`);

      const runRes = await runWasi(compiled.wasm, { stdin: ex.defaultStdin || '' });
      assert.equal(runRes.exitCode, 0, `${ex.id} exited with ${runRes.exitCode}`);
      const stdout = decoder.decode(runRes.stdout);
      expectedOutputs[ex.id](stdout);
    }
  });
});
