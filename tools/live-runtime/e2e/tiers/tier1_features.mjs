import assert from 'node:assert/strict';

const VALID_HELLO = `#:module (hello-world)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"hello world" stdout)
    0))
`;

const VALID_ARITHMETIC = `#:module (arith-demo)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (fact [n : Int]) : Int
  (if (<= n 1)
      1
      (* n (fact (- n 1)))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line (integer->decimal-bytes (fact 5)) stdout)
    0))
`;

const VALID_ADT = `#:module (adt-demo)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types
  (define-type Tree
    (leaf [v : Int])
    (branch [left : Tree] [right : Tree])))

(define (sum-tree [t : Tree]) : Int
  (case t
    [(leaf v) v]
    [(branch l r) (+ (sum-tree l) (sum-tree r))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([t (branch (leaf 10) (branch (leaf 20) (leaf 12)))])
    (begin
      (write-line (integer->decimal-bytes (sum-tree t)) stdout)
      0)))
`;

const VALID_LIST_MAYBE = `#:module (list-maybe-demo)
#:import {
  (data lifted-primitives)
  (io)
  (list)
  (maybe)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (sum-list [xs : (List LiftedInt)]) : Int
  (case xs
    [(empty) 0]
    [(cons (lifted-int h) t) (+ h (sum-list t))]))

(define (first-or-zero [xs : (List LiftedInt)]) : (Maybe LiftedInt)
  (case xs
    [(empty) (nothing)]
    [(cons h _t) (just h)]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([xs (cons (lifted-int 4) (cons (lifted-int 8) (cons (lifted-int 15) (ann (List LiftedInt) (empty)))))])
    (let ([first-val (case (first-or-zero xs)
                       [(just (lifted-int v)) v]
                       [(nothing) 0])])
      (begin
        (write-line (integer->decimal-bytes (+ (sum-list xs) first-val)) stdout)
        0))))
`;

const VALID_ECHO = `#:module (echo-app)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-all-bytes (read-all-bytes stdin) stdout)
    0))
`;

const VALID_STDERR_AND_EXIT = `#:module (err-exit-demo)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"out-line" stdout)
    (write-line #"err-line" stderr)
    7))
`;

export const tests = [
  // Feature 1: Client-side Wasm Compiler (5 tests)
  {
    id: 'T1-F1-01',
    feature: 1,
    name: 'Compile minimal hello-world module to valid WebAssembly',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_HELLO);
      assert.equal(res.ok, true, `Expected compile ok, got error: ${res.error}`);
      assert.ok(res.wasm instanceof Uint8Array && res.wasm.length > 8, 'Expected non-empty wasm bytes');
      assert.equal(WebAssembly.validate(res.wasm), true, 'Compiled wasm must pass WebAssembly.validate');
    },
  },
  {
    id: 'T1-F1-02',
    feature: 1,
    name: 'Compile recursive arithmetic module using (numbers) stdlib',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_ARITHMETIC);
      assert.equal(res.ok, true, `Expected compile ok, got error: ${res.error}`);
      assert.equal(WebAssembly.validate(res.wasm), true);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '120\n');
    },
  },
  {
    id: 'T1-F1-03',
    feature: 1,
    name: 'Compile module with user-defined algebraic data type',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_ADT);
      assert.equal(res.ok, true, `Expected compile ok, got error: ${res.error}`);
      assert.equal(WebAssembly.validate(res.wasm), true);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '42\n');
    },
  },
  {
    id: 'T1-F1-04',
    feature: 1,
    name: 'Compile polymorphic List and Maybe with LiftedInt',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_LIST_MAYBE);
      assert.equal(res.ok, true, `Expected compile ok, got error: ${res.error}`);
      assert.equal(WebAssembly.validate(res.wasm), true);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '31\n');
    },
  },
  {
    id: 'T1-F1-05',
    feature: 1,
    name: 'Compile multiple distinct modules sequentially with same compiler.wasm',
    async run(ctx) {
      const r1 = await ctx.compileModule(VALID_HELLO);
      const r2 = await ctx.compileModule(VALID_ARITHMETIC);
      assert.equal(r1.ok, true);
      assert.equal(r2.ok, true);
      assert.notDeepEqual(r1.wasm, r2.wasm, 'Different modules should produce distinct wasm binaries');
    },
  },

  // Feature 2: Compiler Diagnostics & Analysis (5 tests)
  {
    id: 'T1-F2-01',
    feature: 2,
    name: 'Analysis includes moduleName, imports, exports, and IR on valid module',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_HELLO);
      assert.equal(res.ok, true);
      assert.match(res.moduleName, /hello-world/);
      assert.match(res.imports, /io/);
      assert.match(res.imports, /prim/);
      assert.match(res.exports, /main/);
      assert.ok(res.ir.trim().length > 0, 'Expected non-empty IR summary');
      assert.equal(res.error, '');
    },
  },
  {
    id: 'T1-F2-02',
    feature: 2,
    name: 'Parser error returns ok=false, non-empty error, and empty wasm',
    async run(ctx) {
      const res = await ctx.compileModule('#:module (broken\n(define (main');
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0, 'Expected non-empty parser error message');
      assert.equal(res.wasm.length, 0, 'Expected empty wasm on compile error');
    },
  },
  {
    id: 'T1-F2-03',
    feature: 2,
    name: 'Type error returns ok=false with diagnostic message',
    async run(ctx) {
      const badTypes = `#:module (bad-types)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  #"not-an-int")
`;
      const res = await ctx.compileModule(badTypes);
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0, 'Expected non-empty type error diagnostic');
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T1-F2-04',
    feature: 2,
    name: 'Unknown module import returns ok=false with diagnostic message',
    async run(ctx) {
      const badImport = `#:module (bad-import)
#:import {
  (nonexistent-stdlib-mod)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  0)
`;
      const res = await ctx.compileModule(badImport);
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0, 'Expected import resolution error message');
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T1-F2-05',
    feature: 2,
    name: 'Invalid module structure (undefined export) produces diagnostic',
    async run(ctx) {
      const invalidModule = `#:module (invalid-export)
#:import {
  (prim)
}
(export
  (#:values nonexistent-fn))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  0)
`;
      const res = await ctx.compileModule(invalidModule);
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0, 'Expected diagnostic for undefined export');
      assert.equal(res.wasm.length, 0);
    },
  },

  // Feature 3: Browser WASI preview1 Shim (5 tests)
  {
    id: 'T1-F3-01',
    feature: 3,
    name: 'Browser WASI shim captures stdout from fd_write',
    async run(ctx) {
      const compiled = await ctx.compileModule(VALID_HELLO);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, 'hello world\n');
    },
  },
  {
    id: 'T1-F3-02',
    feature: 3,
    name: 'Browser WASI shim feeds stdin via fd_read and echoes to stdout',
    async run(ctx) {
      const compiled = await ctx.compileModule(VALID_ECHO);
      assert.equal(compiled.ok, true);
      const input = 'yaspl2 live runtime stdin test\nline 2\n';
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: input });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, input);
    },
  },
  {
    id: 'T1-F3-03',
    feature: 3,
    name: 'Browser WASI shim captures stderr separately from stdout and preserves exitCode',
    async run(ctx) {
      const compiled = await ctx.compileModule(VALID_STDERR_AND_EXIT);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 7);
      assert.equal(runRes.stdout, 'out-line\n');
      assert.equal(runRes.stderr, 'err-line\n');
    },
  },
  {
    id: 'T1-F3-04',
    feature: 3,
    name: 'Browser WASI shim runs compiler.wasm directly without Node WASI',
    async run(ctx) {
      assert.ok(ctx.wasiMod && typeof ctx.wasiMod === 'object', 'Expected loaded /wasi.js module');
      const res = await ctx.compileModule(VALID_HELLO);
      assert.equal(res.ok, true);
      assert.match(res.moduleName, /hello-world/);
    },
  },
  {
    id: 'T1-F3-05',
    feature: 3,
    name: 'Browser WASI shim handles multiple independent runs with isolated buffers',
    async run(ctx) {
      const compiled = await ctx.compileModule(VALID_ECHO);
      assert.equal(compiled.ok, true);
      const run1 = await ctx.runUserWasm(compiled.wasm, { stdin: 'first-run' });
      const run2 = await ctx.runUserWasm(compiled.wasm, { stdin: 'second-run' });
      assert.equal(run1.stdout, 'first-run');
      assert.equal(run2.stdout, 'second-run');
    },
  },

  // Feature 4: Multi-Column Web UI (5 tests)
  {
    id: 'T1-F4-01',
    feature: 4,
    name: 'index.html references styles.css, app.js, and loads wasi.js',
    async run(ctx) {
      const html = ctx.assets.indexHtml;
      const appJs = ctx.assets.appJs;
      assert.match(html, /styles\.css/);
      assert.match(html, /app\.js/);
      assert.ok(
        /wasi\.js/.test(html) || /wasi\.js/.test(appJs),
        'Expected wasi.js to be referenced in index.html or app.js'
      );
    },
  },
  {
    id: 'T1-F4-02',
    feature: 4,
    name: 'index.html contains left-hand input/editor controls and right-hand output/analysis containers',
    async run(ctx) {
      const html = ctx.assets.indexHtml;
      assert.match(html, /<textarea/i, 'Expected source editor textarea');
      assert.match(html, /<button/i, 'Expected Run/Compile button');
      assert.match(html, /output/i, 'Expected output panel/tab');
      assert.match(html, /analysis/i, 'Expected analysis panel/tab');
    },
  },
  {
    id: 'T1-F4-03',
    feature: 4,
    name: 'styles.css defines multi-column layout styling',
    async run(ctx) {
      const css = ctx.assets.stylesCss;
      assert.ok(css.trim().length > 50, 'Expected non-trivial CSS');
      assert.match(css, /(grid|flex)/i, 'Expected grid or flex multi-column layout in styles.css');
    },
  },
  {
    id: 'T1-F4-04',
    feature: 4,
    name: 'app.js loads compiler.wasm and stdlib.json and includes example modules',
    async run(ctx) {
      const appJs = ctx.assets.appJs;
      assert.match(appJs, /compiler\.wasm/);
      assert.match(appJs, /stdlib\.json/);
      assert.match(appJs, /#:module/);
    },
  },
  {
    id: 'T1-F4-05',
    feature: 4,
    name: 'index.html includes stdin input and example selector elements',
    async run(ctx) {
      const html = ctx.assets.indexHtml;
      assert.match(html, /stdin/i, 'Expected stdin input control');
      assert.match(html, /<select/i, 'Expected example selector');
    },
  },

  // Feature 5: Zero Post-Load Server Calls (5 tests)
  {
    id: 'T1-F5-01',
    feature: 5,
    name: 'Client-side compilation succeeds after server is stopped',
    async run(ctx) {
      // ctx.compileModule uses only pre-fetched compiler.wasm + stdlib + wasi.js
      const res = await ctx.compileModule(VALID_HELLO, { offline: true });
      assert.equal(res.ok, true);
      assert.equal(WebAssembly.validate(res.wasm), true);
    },
  },
  {
    id: 'T1-F5-02',
    feature: 5,
    name: 'Client-side user Wasm execution succeeds without any server interaction',
    async run(ctx) {
      const compiled = await ctx.compileModule(VALID_ARITHMETIC, { offline: true });
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '120\n');
    },
  },
  {
    id: 'T1-F5-03',
    feature: 5,
    name: 'app.js contains no POST/compile/eval/run server API calls',
    async run(ctx) {
      const appJs = ctx.assets.appJs;
      assert.doesNotMatch(appJs, /method\s*:\s*['"]POST['"]/i);
      assert.doesNotMatch(appJs, /\/api\/compile/i);
      assert.doesNotMatch(appJs, /\/api\/run/i);
      assert.doesNotMatch(appJs, /XMLHttpRequest/i);
    },
  },
  {
    id: 'T1-F5-04',
    feature: 5,
    name: 'Diagnostics and IR analysis work offline using pre-fetched compiler.wasm',
    async run(ctx) {
      const res = await ctx.compileModule(VALID_ADT, { offline: true });
      assert.equal(res.ok, true);
      assert.match(res.moduleName, /adt-demo/);
      assert.ok(res.ir.length > 0);
    },
  },
  {
    id: 'T1-F5-05',
    feature: 5,
    name: 'wasi.js contains no network or fetch calls',
    async run(ctx) {
      const wasiJs = ctx.assets.wasiJs;
      assert.doesNotMatch(wasiJs, /\bfetch\s*\(/);
      assert.doesNotMatch(wasiJs, /XMLHttpRequest/);
      assert.doesNotMatch(wasiJs, /WebSocket/);
    },
  },

  // Feature 6: Cloud Run HTTP Server (5 tests)
  {
    id: 'T1-F6-01',
    feature: 6,
    name: 'GET / returns 200 text/html with index.html payload',
    async run(ctx) {
      const res = await ctx.httpGet('/');
      assert.equal(res.statusCode, 200);
      assert.match(String(res.headers['content-type'] ?? ''), /text\/html/i);
      assert.ok(res.body.length > 0);
    },
  },
  {
    id: 'T1-F6-02',
    feature: 6,
    name: 'GET /styles.css returns 200 text/css',
    async run(ctx) {
      const res = await ctx.httpGet('/styles.css');
      assert.equal(res.statusCode, 200);
      assert.match(String(res.headers['content-type'] ?? ''), /text\/css/i);
      assert.ok(res.body.length > 0);
    },
  },
  {
    id: 'T1-F6-03',
    feature: 6,
    name: 'GET /wasi.js, /protocol.js, and /app.js return 200 application/javascript',
    async run(ctx) {
      for (const route of ['/wasi.js', '/protocol.js', '/app.js']) {
        const res = await ctx.httpGet(route);
        assert.equal(res.statusCode, 200, `Expected 200 for ${route}`);
        assert.match(String(res.headers['content-type'] ?? ''), /javascript/i, `Expected JS content-type for ${route}`);
        assert.ok(res.body.length > 0);
      }
    },
  },
  {
    id: 'T1-F6-04',
    feature: 6,
    name: 'GET /compiler.wasm returns 200 application/wasm with valid Wasm magic bytes',
    async run(ctx) {
      const res = await ctx.httpGet('/compiler.wasm');
      assert.equal(res.statusCode, 200);
      assert.match(String(res.headers['content-type'] ?? ''), /application\/wasm/i);
      assert.ok(res.body.length > 8);
      assert.deepEqual([...res.body.subarray(0, 4)], [0x00, 0x61, 0x73, 0x6d]);
      assert.equal(WebAssembly.validate(res.body), true);
    },
  },
  {
    id: 'T1-F6-05',
    feature: 6,
    name: 'GET /stdlib.json returns 200 application/json and unknown routes return 404',
    async run(ctx) {
      const stdlibRes = await ctx.httpGet('/stdlib.json');
      assert.equal(stdlibRes.statusCode, 200);
      assert.match(String(stdlibRes.headers['content-type'] ?? ''), /application\/json/i);
      assert.ok(ctx.stdlib.length > 0, 'Expected non-empty stdlib');

      const notFoundRes = await ctx.httpGet('/does-not-exist');
      assert.equal(notFoundRes.statusCode, 404);
    },
  },
];
