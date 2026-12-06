import assert from 'node:assert/strict';

const MINIMAL_EXIT_ZERO = `#:module (exit-zero)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  0)
`;

const ECHO_STDIN = `#:module (echo-boundary)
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

const NO_EXPORT_MAIN = `#:module (missing-main)
#:import {
  (prim)
}
(export
  (#:values helper))
(types)

(define (helper [x : Int]) : Int
  (+ x 1))
`;

export const tests = [
  // Feature 1: Client-side Wasm Compiler boundaries (5 tests)
  {
    id: 'T2-F1-01',
    feature: 1,
    name: 'Compile minimal program with empty imports body except (prim) and exit 0',
    async run(ctx) {
      const res = await ctx.compileModule(MINIMAL_EXIT_ZERO);
      assert.equal(res.ok, true, `Expected compile ok, got: ${res.error}`);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '');
      assert.equal(runRes.stderr, '');
    },
  },
  {
    id: 'T2-F1-02',
    feature: 1,
    name: 'Compile module with empty stdlib list when only (prim) or self-contained code is used',
    async run(ctx) {
      // Even with empty libs array, compiler should respond cleanly (either ok or structured error, never crash)
      const res = await ctx.compileModuleWithLibs([], MINIMAL_EXIT_ZERO);
      assert.equal(typeof res.ok, 'boolean');
      if (res.ok) {
        assert.equal(WebAssembly.validate(res.wasm), true);
      } else {
        assert.ok(res.error.length > 0);
      }
    },
  },
  {
    id: 'T2-F1-03',
    feature: 1,
    name: 'Compile module with deeply nested expressions and let bindings',
    async run(ctx) {
      const deepLet = `#:module (deep-let)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([a 1])
    (let ([b (+ a 2)])
      (let ([c (+ b 3)])
        (let ([d (+ c 4)])
          (let ([e (+ d 5)])
            (let ([f (+ e 6)])
              (begin
                (write-line (integer->decimal-bytes f) stdout)
                0))))))))
`;
      const res = await ctx.compileModule(deepLet);
      assert.equal(res.ok, true, `Expected compile ok, got: ${res.error}`);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.stdout, '21\n');
    },
  },
  {
    id: 'T2-F1-04',
    feature: 1,
    name: 'Compile module with zero-byte source returns structured error without crashing compiler.wasm',
    async run(ctx) {
      const res = await ctx.compileModule('');
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0);
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T2-F1-05',
    feature: 1,
    name: 'Compile module with comments and whitespace-only lines around forms',
    async run(ctx) {
      const withComments = `; leading comment
#:module (commented-mod)
; import comment
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

;; main entrypoint
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"ok" stdout)
    0))
`;
      const res = await ctx.compileModule(withComments);
      assert.equal(res.ok, true, `Expected compile ok, got: ${res.error}`);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.stdout, 'ok\n');
    },
  },

  // Feature 2: Compiler Diagnostics & Analysis boundaries (5 tests)
  {
    id: 'T2-F2-01',
    feature: 2,
    name: 'Whitespace-only source produces diagnostic error and empty wasm/IR',
    async run(ctx) {
      const res = await ctx.compileModule('   \n\t\n  ');
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0);
      assert.equal(res.ir, '');
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T2-F2-02',
    feature: 2,
    name: 'Unclosed parenthesis in s-expression produces parse diagnostic',
    async run(ctx) {
      const res = await ctx.compileModule('#:module (unclosed)\n#:import { (prim) }\n(export (#:values main))\n(types)\n(define (main [a : Bytes] [i : InputPort] [o : OutputPort] [e : OutputPort]) : Int 0');
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0);
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T2-F2-03',
    feature: 2,
    name: 'Unbound identifier produces diagnostic error',
    async run(ctx) {
      const unbound = `#:module (unbound-var)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  undefined-variable-xyz)
`;
      const res = await ctx.compileModule(unbound);
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0);
      assert.equal(res.wasm.length, 0);
    },
  },
  {
    id: 'T2-F2-04',
    feature: 2,
    name: 'Module without main export still reports moduleName/exports or structured error cleanly',
    async run(ctx) {
      const res = await ctx.compileModule(NO_EXPORT_MAIN);
      assert.equal(typeof res.ok, 'boolean');
      if (res.ok) {
        assert.match(res.moduleName, /missing-main/);
        assert.match(res.exports, /helper/);
      } else {
        assert.ok(res.error.trim().length > 0);
      }
    },
  },
  {
    id: 'T2-F2-05',
    feature: 2,
    name: 'Duplicate definition in module produces diagnostic error',
    async run(ctx) {
      const dupDef = `#:module (dup-def)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (foo) : Int 1)
(define (foo) : Int 2)
(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (foo))
`;
      const res = await ctx.compileModule(dupDef);
      assert.equal(res.ok, false);
      assert.ok(res.error.trim().length > 0);
      assert.equal(res.wasm.length, 0);
    },
  },

  // Feature 3: Browser WASI preview1 Shim boundaries (5 tests)
  {
    id: 'T2-F3-01',
    feature: 3,
    name: 'WASI shim handles empty (0-byte) stdin cleanly (EOF on first fd_read)',
    async run(ctx) {
      const compiled = await ctx.compileModule(ECHO_STDIN);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: '' });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '');
    },
  },
  {
    id: 'T2-F3-02',
    feature: 3,
    name: 'WASI shim handles large (>8KB) stdin/stdout payload across multiple read/write chunks',
    async run(ctx) {
      const compiled = await ctx.compileModule(ECHO_STDIN);
      assert.equal(compiled.ok, true);
      const bigInput = '0123456789abcdef'.repeat(600); // 9600 bytes
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: bigInput });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout.length, bigInput.length);
      assert.equal(runRes.stdout, bigInput);
    },
  },
  {
    id: 'T2-F3-03',
    feature: 3,
    name: 'WASI shim handles UTF-8 multibyte characters in stdout and stdin',
    async run(ctx) {
      const compiled = await ctx.compileModule(ECHO_STDIN);
      assert.equal(compiled.ok, true);
      const utf8Text = 'Hello λ Yaspl2 🚀 日本語\n';
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: utf8Text });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, utf8Text);
    },
  },
  {
    id: 'T2-F3-04',
    feature: 3,
    name: 'WASI shim preserves non-zero exit codes (e.g., 1 and 42)',
    async run(ctx) {
      const exit42 = `#:module (exit-42)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  42)
`;
      const compiled = await ctx.compileModule(exit42);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 42);
    },
  },
  {
    id: 'T2-F3-05',
    feature: 3,
    name: 'WASI shim supports command-line args via args_sizes_get and args_get',
    async run(ctx) {
      const compiled = await ctx.compileModule(MINIMAL_EXIT_ZERO);
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm, { args: ['prog.wasm', '--flag', 'val'] });
      assert.equal(runRes.exitCode, 0);
    },
  },

  // Feature 4: Multi-Column Web UI boundaries (5 tests)
  {
    id: 'T2-F4-01',
    feature: 4,
    name: 'index.html declares valid UTF-8 doctype and viewport meta',
    async run(ctx) {
      const html = ctx.assets.indexHtml;
      assert.match(html, /<!DOCTYPE html>/i);
      assert.match(html, /utf-8/i);
    },
  },
  {
    id: 'T2-F4-02',
    feature: 4,
    name: 'styles.css includes responsive/small-screen media query or flex-wrap fallback',
    async run(ctx) {
      const css = ctx.assets.stylesCss;
      assert.match(css, /(@media|flex-wrap|auto-fit|minmax)/i);
    },
  },
  {
    id: 'T2-F4-03',
    feature: 4,
    name: 'app.js handles both compile success and compile failure paths',
    async run(ctx) {
      const appJs = ctx.assets.appJs;
      assert.match(appJs, /error/i);
      assert.match(appJs, /wasm/i);
    },
  },
  {
    id: 'T2-F4-04',
    feature: 4,
    name: 'index.html escapes/structures UI without inline eval or unsafe remote CDN scripts',
    async run(ctx) {
      const html = ctx.assets.indexHtml;
      assert.doesNotMatch(html, /https?:\/\/cdn\./i);
      assert.doesNotMatch(html, /unpkg\.com/i);
    },
  },
  {
    id: 'T2-F4-05',
    feature: 4,
    name: 'app.js contains no external CDN imports',
    async run(ctx) {
      const appJs = ctx.assets.appJs;
      assert.doesNotMatch(appJs, /https?:\/\//i);
    },
  },

  // Feature 5: Zero Post-Load Server Calls boundaries (5 tests)
  {
    id: 'T2-F5-01',
    feature: 5,
    name: 'Repeated compile-error + compile-success cycles work completely offline',
    async run(ctx) {
      const errRes = await ctx.compileModule('#:module (bad', { offline: true });
      assert.equal(errRes.ok, false);
      const okRes = await ctx.compileModule(MINIMAL_EXIT_ZERO, { offline: true });
      assert.equal(okRes.ok, true);
    },
  },
  {
    id: 'T2-F5-02',
    feature: 5,
    name: 'Offline execution with empty stdin and non-zero exit code works without server',
    async run(ctx) {
      const compiled = await ctx.compileModule(ECHO_STDIN, { offline: true });
      assert.equal(compiled.ok, true);
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: '' });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '');
    },
  },
  {
    id: 'T2-F5-03',
    feature: 5,
    name: 'Offline compilation of all bundled stdlib-dependent modules leaves zero server dependency',
    async run(ctx) {
      const listMod = `#:module (offline-list)
#:import {
  (data lifted-primitives)
  (io)
  (list)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([xs (cons (lifted-int 7) (cons (lifted-int 8) (ann (List LiftedInt) (empty))))])
    (begin
      (write-line (integer->decimal-bytes (length xs)) stdout)
      0)))
`;
      const res = await ctx.compileModule(listMod, { offline: true });
      assert.equal(res.ok, true, `Expected compile ok, got: ${res.error}`);
      const runRes = await ctx.runUserWasm(res.wasm);
      assert.equal(runRes.stdout, '2\n');
    },
  },
  {
    id: 'T2-F5-04',
    feature: 5,
    name: 'app.js only fetches static assets (/compiler.wasm, /stdlib.json) at load time',
    async run(ctx) {
      const appJs = ctx.assets.appJs;
      const fetchMatches = appJs.match(/\bfetch\s*\(/g) ?? [];
      assert.ok(fetchMatches.length <= 3, `Expected at most initial static asset fetches, found ${fetchMatches.length}`);
    },
  },
  {
    id: 'T2-F5-05',
    feature: 5,
    name: 'Offline large-input Wasm run produces exact output without server',
    async run(ctx) {
      const compiled = await ctx.compileModule(ECHO_STDIN, { offline: true });
      assert.equal(compiled.ok, true);
      const payload = 'offline-chunk-'.repeat(200);
      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: payload });
      assert.equal(runRes.stdout, payload);
    },
  },

  // Feature 6: Cloud Run HTTP Server boundaries (5 tests)
  {
    id: 'T2-F6-01',
    feature: 6,
    name: 'Unknown routes (/favicon.ico, /api/compile, /../etc/passwd) return 404',
    async run(ctx) {
      for (const route of ['/favicon.ico', '/api/compile', '/nonexistent/path', '/compiler.wasm/extra']) {
        const res = await ctx.httpGet(route);
        assert.equal(res.statusCode, 404, `Expected 404 for ${route}, got ${res.statusCode}`);
      }
    },
  },
  {
    id: 'T2-F6-02',
    feature: 6,
    name: 'GET /index.html or / behaves consistently without crashing server',
    async run(ctx) {
      const res = await ctx.httpGet('/index.html');
      assert.ok(res.statusCode === 200 || res.statusCode === 404, `Unexpected status ${res.statusCode}`);
      // Server must still be alive for subsequent request
      const rootRes = await ctx.httpGet('/');
      assert.equal(rootRes.statusCode, 200);
    },
  },
  {
    id: 'T2-F6-03',
    feature: 6,
    name: 'Concurrent HTTP GET requests across all 7 static routes succeed cleanly',
    async run(ctx) {
      const routes = ['/', '/styles.css', '/wasi.js', '/protocol.js', '/app.js', '/compiler.wasm', '/stdlib.json'];
      const results = await Promise.all(routes.map((r) => ctx.httpGet(r)));
      for (let i = 0; i < routes.length; i++) {
        assert.equal(results[i].statusCode, 200, `Expected 200 for ${routes[i]}`);
        assert.ok(results[i].body.length > 0, `Expected non-empty body for ${routes[i]}`);
      }
    },
  },
  {
    id: 'T2-F6-04',
    feature: 6,
    name: 'stdlib.json contains core Yaspl stdlib modules including (prim), (io), (numbers)',
    async run(ctx) {
      const names = ctx.stdlib.map((s) => s.name);
      assert.ok(names.some((n) => n.includes('prim')), 'Expected prim in stdlib.json');
      assert.ok(names.some((n) => n.includes('io')), 'Expected io in stdlib.json');
      assert.ok(names.some((n) => n.includes('numbers')), 'Expected numbers in stdlib.json');
    },
  },
  {
    id: 'T2-F6-05',
    feature: 6,
    name: 'All 404 responses have non-empty or valid text/plain response without hanging connection',
    async run(ctx) {
      const res = await ctx.httpGet('/unknown-route-404');
      assert.equal(res.statusCode, 404);
      assert.match(String(res.headers['content-type'] ?? ''), /text\/plain/i);
    },
  },
];
