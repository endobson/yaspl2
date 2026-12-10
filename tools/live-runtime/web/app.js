import { decodeResponse, encodeRequest } from './protocol.js';
import { runWasi } from './wasi.js';

export { decodeResponse, encodeRequest };

const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

export const EXAMPLES = [
  {
    id: 'hello',
    name: 'Hello World',
    defaultStdin: '',
    source: `#:module (hello)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"Hello from Yaspl in WebAssembly!" stdout)
    0))
`,
  },
  {
    id: 'math-demo',
    name: 'Factorial & Fibonacci',
    defaultStdin: '',
    source: `#:module (math-demo)
#:import {
  (bytes)
  (io)
  (list)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (factorial [n : Int]) : Int
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

(define (fib [n : Int]) : Int
  (if (<= n 1)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line (bytes-append (varargs list #"10! = " (integer->decimal-bytes (factorial 10)))) stdout)
    (write-line (bytes-append (varargs list #"fib(15) = " (integer->decimal-bytes (fib 15)))) stdout)
    0))
`,
  },
  {
    id: 'expr-eval',
    name: 'Pattern Matching & Datatypes',
    defaultStdin: '',
    source: `#:module (expr-eval)
#:import {
  (bytes)
  (io)
  (list)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types
  (define-type Expr
    (lit [val : Int])
    (add [left : Expr] [right : Expr])
    (mul [left : Expr] [right : Expr])))

(define (eval [e : Expr]) : Int
  (case e
    [(lit v) v]
    [(add l r) (+ (eval l) (eval r))]
    [(mul l r) (* (eval l) (eval r))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([expr (add (lit 6) (mul (lit 7) (lit 5)))])
    (begin
      (write-line
        (bytes-append (varargs list #"6 + 7 * 5 = " (integer->decimal-bytes (eval expr))))
        stdout)
      0)))
`,
  },
  {
    id: 'list-bytes-demo',
    name: 'List & Bytes',
    defaultStdin: '',
    source: `#:module (list-bytes-demo)
#:import {
  (bytes)
  (data lifted-primitives)
  (io)
  (list)
  (numbers)
  (prim)
  (tuples)
}
(export
  (#:values main))
(types)

(define (sum-lifted [xs : (List LiftedInt)]) : Int
  (case (foldl
          (lambda ([x : LiftedInt] [acc : LiftedInt])
            (case (tuple2 x acc)
              [(tuple2 (lifted-int a) (lifted-int b)) (lifted-int (+ a b))]))
          xs
          (lifted-int 0))
    [(lifted-int total) total]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([nums (varargs list (lifted-int 10) (lifted-int 20) (lifted-int 30) (lifted-int 40))])
    (let ([doubled (map (lambda ([x : LiftedInt])
                          (case x
                            [(lifted-int v) (lifted-int (* v 2))]))
                        nums)])
      (begin
        (write-line
          (bytes-append (varargs list #"count = " (integer->decimal-bytes (length nums))))
          stdout)
        (write-line
          (bytes-append (varargs list #"sum(doubled) = " (integer->decimal-bytes (sum-lifted doubled))))
          stdout)
        0))))
`,
  },
  {
    id: 'echo',
    name: 'Stdin Echo',
    defaultStdin: 'Hello, Yaspl WASI!\nLine 2\n',
    source: `#:module (echo)
#:import {
  (bytes)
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
      (write-all-bytes #"Echo (" stdout)
      (write-all-bytes (integer->decimal-bytes (bytes-length input)) stdout)
      (write-line #" bytes):" stdout)
      (write-all-bytes input stdout)
      0)))
`,
  },
];

export async function compileWithCompiler(compilerModule, libs, userSource) {
  const reqBytes = encodeRequest(libs, userSource);
  const t0 = performance.now();
  const res = await runWasi(compilerModule, {
    stdin: reqBytes,
    args: ['compiler'],
  });
  const compileMs = performance.now() - t0;

  if (res.exitCode !== 0) {
    const stderrText = textDecoder.decode(res.stderr).trim();
    throw new Error(
      `Compiler exited with code ${res.exitCode}${stderrText ? `: ${stderrText}` : ''}`,
    );
  }

  const response = decodeResponse(res.stdout);
  return {
    ...response,
    compileMs,
  };
}

export async function compileAndRun(
  compilerModule,
  libs,
  userSource,
  { stdin = '', args = ['prog'] } = {},
) {
  const compiled = await compileWithCompiler(compilerModule, libs, userSource);
  if (!compiled.ok) {
    return {
      ...compiled,
      compiled: false,
      exitCode: null,
      stdout: '',
      stderr: '',
      stdoutBytes: new Uint8Array(0),
      stderrBytes: new Uint8Array(0),
      runMs: 0,
      trapError: null,
    };
  }

  const stdinBytes =
    stdin == null
      ? new Uint8Array(0)
      : stdin instanceof Uint8Array
        ? stdin
        : textEncoder.encode(String(stdin));
  const t0 = performance.now();
  try {
    const runRes = await runWasi(compiled.wasm, { stdin: stdinBytes, args });
    const runMs = performance.now() - t0;
    return {
      ...compiled,
      compiled: true,
      exitCode: runRes.exitCode,
      stdout: textDecoder.decode(runRes.stdout),
      stderr: textDecoder.decode(runRes.stderr),
      stdoutBytes: runRes.stdout,
      stderrBytes: runRes.stderr,
      runMs,
      trapError: null,
    };
  } catch (err) {
    const runMs = performance.now() - t0;
    const stdoutBytes = err.stdout instanceof Uint8Array ? err.stdout : new Uint8Array(0);
    const stderrBytes = err.stderr instanceof Uint8Array ? err.stderr : new Uint8Array(0);
    const trapMsg =
      err.message ||
      (err.trapError && err.trapError.message) ||
      String(err);
    return {
      ...compiled,
      compiled: true,
      exitCode: null,
      stdout: textDecoder.decode(stdoutBytes),
      stderr: textDecoder.decode(stderrBytes),
      stdoutBytes,
      stderrBytes,
      runMs,
      trapError: trapMsg,
    };
  }
}

async function fetchCompilerModule() {
  const resp = await fetch('/compiler.wasm');
  if (!resp.ok) {
    throw new Error(`HTTP ${resp.status} fetching /compiler.wasm`);
  }
  if (typeof WebAssembly.compileStreaming === 'function') {
    try {
      const streamResp = typeof resp.clone === 'function' ? resp.clone() : resp;
      return await WebAssembly.compileStreaming(streamResp);
    } catch {
      // Fallback for servers or environments without application/wasm streaming support
    }
  }
  const bytes = await resp.arrayBuffer();
  return WebAssembly.compile(bytes);
}

async function fetchStdlib() {
  const resp = await fetch('/stdlib.json');
  if (!resp.ok) {
    throw new Error(`HTTP ${resp.status} fetching /stdlib.json`);
  }
  const data = await resp.json();
  if (Array.isArray(data)) {
    return data;
  }
  if (data && Array.isArray(data.libs)) {
    return data.libs;
  }
  throw new Error('Invalid /stdlib.json format');
}

export async function initApp() {
  const statusBadge = document.getElementById('status-badge');
  const exampleSelect = document.getElementById('example-select');
  const sourceInput = document.getElementById('source-input');
  const stdinInput = document.getElementById('stdin-input');
  const runBtn = document.getElementById('run-btn');
  const compileBtn = document.getElementById('compile-btn');

  const tabOutput = document.getElementById('tab-output');
  const tabAnalysis = document.getElementById('tab-analysis');
  const panelOutput = document.getElementById('panel-output');
  const panelAnalysis = document.getElementById('panel-analysis');

  const exitBadge = document.getElementById('exit-badge');
  const compileErrorSection = document.getElementById('compile-error-section');
  const compileErrorEl = document.getElementById('compile-error');
  const stdoutEl = document.getElementById('stdout-output');
  const stderrSection = document.getElementById('stderr-section');
  const stderrEl = document.getElementById('stderr-output');

  const metaModuleName = document.getElementById('meta-module-name');
  const metaWasmSize = document.getElementById('meta-wasm-size');
  const metaCompileTime = document.getElementById('meta-compile-time');
  const metaRunTime = document.getElementById('meta-run-time');
  const analysisImports = document.getElementById('analysis-imports');
  const analysisExports = document.getElementById('analysis-exports');
  const analysisIr = document.getElementById('analysis-ir');

  let compilerModule = null;
  let stdlibLibs = [];
  let isBusy = false;

  function setStatus(text, kind = 'neutral') {
    statusBadge.textContent = text;
    statusBadge.dataset.status = kind;
  }

  function setActiveTab(tabName) {
    const isOutput = tabName === 'output';
    tabOutput.setAttribute('aria-selected', String(isOutput));
    tabAnalysis.setAttribute('aria-selected', String(!isOutput));
    tabOutput.classList.toggle('active', isOutput);
    tabAnalysis.classList.toggle('active', !isOutput);
    panelOutput.hidden = !isOutput;
    panelAnalysis.hidden = isOutput;
  }

  function clearAnalysis() {
    metaModuleName.textContent = '—';
    metaWasmSize.textContent = '—';
    metaCompileTime.textContent = '—';
    metaRunTime.textContent = '—';
    analysisImports.textContent = '(none)';
    analysisExports.textContent = '(none)';
    analysisIr.textContent = '(no IR generated)';
  }

  function renderAnalysis(result) {
    metaModuleName.textContent = result.moduleName || '(unknown)';
    metaWasmSize.textContent = result.ok
      ? `${result.wasm.length.toLocaleString()} bytes`
      : '0 bytes (not emitted)';
    metaCompileTime.textContent = `${result.compileMs.toFixed(1)} ms`;
    metaRunTime.textContent =
      typeof result.runMs === 'number' && result.compiled
        ? `${result.runMs.toFixed(1)} ms`
        : '—';
    analysisImports.textContent = result.imports || '(none)';
    analysisExports.textContent = result.exports || '(none)';
    analysisIr.textContent = result.ir || '(no IR generated)';
  }

  function renderCompileOnlyResult(result) {
    renderAnalysis(result);
    if (!result.ok) {
      setStatus('Compile Error', 'error');
      exitBadge.textContent = 'Compile Error';
      exitBadge.dataset.status = 'error';
      compileErrorSection.hidden = false;
      compileErrorEl.textContent = result.error;
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
      return;
    }

    setStatus(`Compiled (${result.wasm.length} bytes)`, 'success');
    exitBadge.textContent = 'Compiled (not executed)';
    exitBadge.dataset.status = 'neutral';
    compileErrorSection.hidden = true;
    compileErrorEl.textContent = '';
    stdoutEl.textContent = '';
    stderrSection.hidden = true;
    stderrEl.textContent = '';
    setActiveTab('analysis');
  }

  function renderRunResult(result) {
    renderAnalysis(result);
    if (!result.ok) {
      setStatus('Compile Error', 'error');
      exitBadge.textContent = 'Compile Error';
      exitBadge.dataset.status = 'error';
      compileErrorSection.hidden = false;
      compileErrorEl.textContent = result.error;
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
      return;
    }

    compileErrorSection.hidden = true;
    compileErrorEl.textContent = '';
    stdoutEl.textContent = result.stdout;

    if (result.trapError) {
      setStatus('Runtime Trap', 'error');
      const firstTrapLine = String(result.trapError).split(/\r?\n/)[0].trim();
      exitBadge.textContent = firstTrapLine ? `Trap: ${firstTrapLine}` : 'Runtime Trap';
      exitBadge.dataset.status = 'error';
    } else {
      setStatus(`Exited ${result.exitCode}`, result.exitCode === 0 ? 'success' : 'warn');
      exitBadge.textContent = `Exit ${result.exitCode}`;
      exitBadge.dataset.status = result.exitCode === 0 ? 'success' : 'warn';
    }

    if (result.stderr && result.stderr.length > 0) {
      stderrSection.hidden = false;
      stderrEl.textContent = result.stderr;
    } else {
      stderrSection.hidden = true;
      stderrEl.textContent = '';
    }

    setActiveTab('output');
  }

  function loadExample(exampleId) {
    const ex = EXAMPLES.find((item) => item.id === exampleId) || EXAMPLES[0];
    sourceInput.value = ex.source;
    stdinInput.value = ex.defaultStdin || '';
    exitBadge.textContent = 'Not run yet';
    exitBadge.dataset.status = 'neutral';
    stdoutEl.textContent = '';
    stderrSection.hidden = true;
    stderrEl.textContent = '';
    compileErrorSection.hidden = true;
    compileErrorEl.textContent = '';
    clearAnalysis();
    if (compilerModule) {
      setStatus('Ready (client-side Wasm)', 'ready');
    }
  }

  for (const ex of EXAMPLES) {
    const opt = document.createElement('option');
    opt.value = ex.id;
    opt.textContent = ex.name;
    exampleSelect.appendChild(opt);
  }
  loadExample(EXAMPLES[0].id);

  exampleSelect.addEventListener('change', () => {
    if (isBusy) {
      return;
    }
    loadExample(exampleSelect.value);
  });

  tabOutput.addEventListener('click', () => setActiveTab('output'));
  tabAnalysis.addEventListener('click', () => setActiveTab('analysis'));

  sourceInput.addEventListener('keydown', (event) => {
    if (
      event.key === 'Tab' &&
      !event.shiftKey &&
      !event.ctrlKey &&
      !event.metaKey &&
      !event.altKey
    ) {
      event.preventDefault();
      const start = sourceInput.selectionStart;
      const end = sourceInput.selectionEnd;
      const val = sourceInput.value;
      sourceInput.value = val.slice(0, start) + '  ' + val.slice(end);
      sourceInput.selectionStart = sourceInput.selectionEnd = start + 2;
    } else if ((event.ctrlKey || event.metaKey) && event.key === 'Enter') {
      event.preventDefault();
      handleRun();
    }
  });

  async function handleCompileOnly() {
    if (!compilerModule || isBusy) {
      return;
    }
    isBusy = true;
    runBtn.disabled = true;
    compileBtn.disabled = true;
    exampleSelect.disabled = true;
    setStatus('Compiling...', 'busy');
    try {
      const result = await compileWithCompiler(
        compilerModule,
        stdlibLibs,
        sourceInput.value,
      );
      renderCompileOnlyResult(result);
    } catch (err) {
      clearAnalysis();
      setStatus('Internal Error', 'error');
      exitBadge.textContent = 'Internal Error';
      exitBadge.dataset.status = 'error';
      compileErrorSection.hidden = false;
      compileErrorEl.textContent = err.message || String(err);
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
    } finally {
      isBusy = false;
      runBtn.disabled = false;
      compileBtn.disabled = false;
      exampleSelect.disabled = false;
    }
  }

  async function handleRun() {
    if (!compilerModule || isBusy) {
      return;
    }
    isBusy = true;
    runBtn.disabled = true;
    compileBtn.disabled = true;
    exampleSelect.disabled = true;
    setStatus('Compiling & Running...', 'busy');
    try {
      const result = await compileAndRun(
        compilerModule,
        stdlibLibs,
        sourceInput.value,
        { stdin: stdinInput.value },
      );
      renderRunResult(result);
    } catch (err) {
      clearAnalysis();
      setStatus('Internal Error', 'error');
      exitBadge.textContent = 'Internal Error';
      exitBadge.dataset.status = 'error';
      compileErrorSection.hidden = false;
      compileErrorEl.textContent = err.message || String(err);
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
    } finally {
      isBusy = false;
      runBtn.disabled = false;
      compileBtn.disabled = false;
      exampleSelect.disabled = false;
    }
  }

  runBtn.addEventListener('click', handleRun);
  compileBtn.addEventListener('click', handleCompileOnly);

  runBtn.disabled = true;
  compileBtn.disabled = true;
  setStatus('Loading compiler.wasm...', 'busy');

  try {
    const [mod, libs] = await Promise.all([fetchCompilerModule(), fetchStdlib()]);
    compilerModule = mod;
    stdlibLibs = libs;
    runBtn.disabled = false;
    compileBtn.disabled = false;
    setStatus('Ready (client-side Wasm)', 'ready');
  } catch (err) {
    clearAnalysis();
    setStatus('Load Failed', 'error');
    exitBadge.textContent = 'Load Failed';
    exitBadge.dataset.status = 'error';
    compileErrorSection.hidden = false;
    compileErrorEl.textContent = `Failed to initialize client-side compiler: ${err.message || err}`;
    stdoutEl.textContent = '';
    stderrSection.hidden = true;
    stderrEl.textContent = '';
  }
}

if (typeof document !== 'undefined') {
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', () => {
      initApp();
    });
  } else {
    initApp();
  }
}
