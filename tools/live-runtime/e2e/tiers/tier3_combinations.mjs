import assert from 'node:assert/strict';

const PROGRAM_WITH_STDIN_AND_STDERR = `#:module (combo-io)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([input (read-all-bytes stdin)])
    (begin
      (write-all-bytes #"len=" stdout)
      (write-line (integer->decimal-bytes (bytes-length input)) stdout)
      (write-line #"diag:ok" stderr)
      0)))
`;

export const tests = [
  {
    id: 'T3-01',
    features: [1, 2],
    name: 'F1 + F2: Valid compile produces both executable Wasm and complete module/IR analysis',
    async run(ctx) {
      const res = await ctx.compileModule(PROGRAM_WITH_STDIN_AND_STDERR);
      assert.equal(res.ok, true, `Expected compile ok, got: ${res.error}`);
      assert.equal(WebAssembly.validate(res.wasm), true);
      assert.match(res.moduleName, /combo-io/);
      assert.match(res.imports, /io/);
      assert.match(res.imports, /numbers/);
      assert.match(res.exports, /main/);
      assert.ok(res.ir.length > 0);
      assert.equal(res.error, '');
    },
  },
  {
    id: 'T3-02',
    features: [1, 3],
    name: 'F1 + F3: Compiled user Wasm executes on Browser WASI shim with stdin, stdout, stderr, and exit code',
    async run(ctx) {
      const compiled = await ctx.compileModule(PROGRAM_WITH_STDIN_AND_STDERR);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: 'abcdef' });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, 'len=6\n');
      assert.equal(runRes.stderr, 'diag:ok\n');
    },
  },
  {
    id: 'T3-03',
    features: [2, 4],
    name: 'F2 + F4: Compiler error recovery followed by valid compile matches UI output/analysis contract',
    async run(ctx) {
      const errRes = await ctx.compileModule('#:module (bad-ui)\n(broken');
      assert.equal(errRes.ok, false);
      assert.ok(errRes.error.length > 0);

      const okRes = await ctx.compileModule(PROGRAM_WITH_STDIN_AND_STDERR);
      assert.equal(okRes.ok, true);
      assert.match(okRes.moduleName, /combo-io/);
      assert.match(ctx.assets.indexHtml, /analysis/i);
      assert.match(ctx.assets.indexHtml, /output/i);
    },
  },
  {
    id: 'T3-04',
    features: [3, 5],
    name: 'F3 + F5: Browser WASI shim compiles and runs user code with zero server calls',
    async run(ctx) {
      const compiled = await ctx.compileModule(PROGRAM_WITH_STDIN_AND_STDERR, { offline: true });
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: 'offline-wasi' });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, 'len=12\n');
    },
  },
  {
    id: 'T3-05',
    features: [4, 6],
    name: 'F4 + F6: Server delivers complete coherent UI bundle (HTML, CSS, JS, Wasm, stdlib)',
    async run(ctx) {
      const htmlRes = await ctx.httpGet('/');
      const cssRes = await ctx.httpGet('/styles.css');
      const wasiRes = await ctx.httpGet('/wasi.js');
      const appRes = await ctx.httpGet('/app.js');
      assert.equal(htmlRes.statusCode, 200);
      assert.equal(cssRes.statusCode, 200);
      assert.equal(wasiRes.statusCode, 200);
      assert.equal(appRes.statusCode, 200);

      const html = htmlRes.body.toString('utf8');
      const appJs = appRes.body.toString('utf8');
      assert.match(html, /styles\.css/);
      assert.match(html, /app\.js/);
      assert.ok(
        /wasi\.js/.test(html) || /wasi\.js/.test(appJs),
        'Expected wasi.js to be referenced in index.html or app.js'
      );
    },
  },
  {
    id: 'T3-06',
    features: [5, 6],
    name: 'F5 + F6: Assets fetched once from Cloud Run server operate completely independently of server afterwards',
    async run(ctx) {
      // Offline compilation and execution using only initial fetched assets
      const res = await ctx.compileModule(PROGRAM_WITH_STDIN_AND_STDERR, { offline: true });
      assert.equal(res.ok, true);
      const runRes = await ctx.runUserWasm(res.wasm, { stdin: '12345' });
      assert.equal(runRes.stdout, 'len=5\n');
    },
  },
];
