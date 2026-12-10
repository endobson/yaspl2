import assert from 'node:assert/strict';

export const tests = [
  {
    id: 'T4-01',
    features: [1, 2, 3, 4, 5, 6],
    name: 'Workflow: Cold page load -> compile Hello World -> inspect analysis -> execute -> verify stdout',
    async run(ctx) {
      const root = await ctx.httpGet('/');
      assert.equal(root.statusCode, 200);

      const src = `#:module (hello-workflow)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"Hello from Yaspl2 Live Runtime!" stdout)
    0))
`;
      const compiled = await ctx.compileModule(src, { offline: true });
      assert.equal(compiled.ok, true, `Compile failed: ${compiled.error}`);
      assert.match(compiled.moduleName, /hello-workflow/);
      assert.match(compiled.exports, /main/);
      assert.ok(compiled.ir.length > 0);

      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, 'Hello from Yaspl2 Live Runtime!\n');
      assert.equal(runRes.stderr, '');
    },
  },
  {
    id: 'T4-02',
    features: [1, 2, 3, 5],
    name: 'Workflow: Interactive edit-error-fix-run loop completely offline',
    async run(ctx) {
      // Step 1: User types a broken module with a type mismatch
      const brokenSrc = `#:module (interactive-calc)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (+ 1 #"oops"))
`;
      const step1 = await ctx.compileModule(brokenSrc, { offline: true });
      assert.equal(step1.ok, false);
      assert.ok(step1.error.trim().length > 0);
      assert.equal(step1.wasm.length, 0);

      // Step 2: User fixes the type error and re-runs
      const fixedSrc = `#:module (interactive-calc)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line (integer->decimal-bytes (+ 1 41)) stdout)
    0))
`;
      const step2 = await ctx.compileModule(fixedSrc, { offline: true });
      assert.equal(step2.ok, true, `Expected fixed compile ok, got: ${step2.error}`);

      const runRes = await ctx.runUserWasm(step2.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '42\n');
    },
  },
  {
    id: 'T4-03',
    features: [1, 2, 3, 5],
    name: 'Workflow: Line/byte counter utility reading stdin and reporting stats',
    async run(ctx) {
      const wcLike = `#:module (stdin-counter)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (count-newlines [b : Bytes] [idx : Int] [len : Int] [acc : Int]) : Int
  (if (= idx len)
      acc
      (let ([next-acc (if (= (u8->s64 (bytes-ref b idx)) 10) (+ acc 1) acc)])
        (count-newlines b (+ idx 1) len next-acc))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([data (read-all-bytes stdin)])
    (let ([lines (count-newlines data 0 (bytes-length data) 0)])
      (begin
        (write-all-bytes #"lines=" stdout)
        (write-all-bytes (integer->decimal-bytes lines) stdout)
        (write-all-bytes #",bytes=" stdout)
        (write-line (integer->decimal-bytes (bytes-length data)) stdout)
        0))))
`;
      const compiled = await ctx.compileModule(wcLike, { offline: true });
      assert.equal(compiled.ok, true, `Compile failed: ${compiled.error}`);

      const runRes = await ctx.runUserWasm(compiled.wasm, { stdin: 'alpha\nbeta\ngamma\n' });
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, 'lines=3,bytes=17\n');
    },
  },
  {
    id: 'T4-04',
    features: [1, 2, 3],
    name: 'Workflow: Algebraic data type evaluator with pattern matching and IR inspection',
    async run(ctx) {
      const evaluator = `#:module (expr-eval)
#:import {
  (io)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types
  (define-type Expr
    (num [v : Int])
    (add [l : Expr] [r : Expr])
    (mul [l : Expr] [r : Expr])))

(define (eval [e : Expr]) : Int
  (case e
    [(num v) v]
    [(add l r) (+ (eval l) (eval r))]
    [(mul l r) (* (eval l) (eval r))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([e (mul (add (num 2) (num 3)) (add (num 4) (num 5)))])
    (begin
      (write-line (integer->decimal-bytes (eval e)) stdout)
      0)))
`;
      const compiled = await ctx.compileModule(evaluator);
      assert.equal(compiled.ok, true, `Compile failed: ${compiled.error}`);
      assert.match(compiled.moduleName, /expr-eval/);
      assert.ok(compiled.ir.length > 0);

      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '45\n');
    },
  },
  {
    id: 'T4-05',
    features: [1, 2, 3, 5],
    name: 'Workflow: Polymorphic List + Maybe pipeline with LiftedInt',
    async run(ctx) {
      const listPipeline = `#:module (list-pipeline)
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

(define (double-lifted [x : LiftedInt]) : LiftedInt
  (match-define (lifted-int v) x)
  (lifted-int (* v 2)))

(define (sum-lifted [xs : (List LiftedInt)]) : Int
  (case xs
    [(empty) 0]
    [(cons (lifted-int h) t) (+ h (sum-lifted t))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([xs (map double-lifted (cons (lifted-int 1) (cons (lifted-int 2) (cons (lifted-int 3) (ann (List LiftedInt) (empty))))))])
    (begin
      (write-line (integer->decimal-bytes (sum-lifted xs)) stdout)
      0)))
`;
      const compiled = await ctx.compileModule(listPipeline, { offline: true });
      assert.equal(compiled.ok, true, `Compile failed: ${compiled.error}`);

      const runRes = await ctx.runUserWasm(compiled.wasm);
      assert.equal(runRes.exitCode, 0);
      assert.equal(runRes.stdout, '12\n');
    },
  },
  {
    id: 'T4-06',
    features: [1, 3, 4, 5, 6],
    name: 'Workflow: Non-zero exit code + stderr diagnostic from user program',
    async run(ctx) {
      const cliTool = `#:module (cli-validator)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([data (read-all-bytes stdin)])
    (if (= (bytes-length data) 0)
        (begin
          (write-line #"error: empty input" stderr)
          2)
        (begin
          (write-all-bytes #"ok: " stdout)
          (write-line data stdout)
          0))))
`;
      const compiled = await ctx.compileModule(cliTool, { offline: true });
      assert.equal(compiled.ok, true, `Compile failed: ${compiled.error}`);

      const emptyRun = await ctx.runUserWasm(compiled.wasm, { stdin: '' });
      assert.equal(emptyRun.exitCode, 2);
      assert.equal(emptyRun.stdout, '');
      assert.equal(emptyRun.stderr, 'error: empty input\n');

      const validRun = await ctx.runUserWasm(compiled.wasm, { stdin: 'payload' });
      assert.equal(validRun.exitCode, 0);
      assert.equal(validRun.stdout, 'ok: payload\n');
      assert.equal(validRun.stderr, '');
    },
  },
];
