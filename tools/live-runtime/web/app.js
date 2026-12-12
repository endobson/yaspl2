import { decodeResponse, encodeRequest } from './protocol.js';
import { runWasi } from './wasi.js';

export { decodeResponse, encodeRequest, runWasi };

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
    id: 'echo',
    name: 'Stdin Line Counter & Echo',
    defaultStdin: 'Hello, Yaspl WASI!\nLine 2\n',
    source: `#:module (echo)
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

(define (count-newlines [b : Bytes] [i : Int] [len : Int] [acc : Int]) : Int
  (if (>= i len)
      acc
      (count-newlines b (+ i 1) len (+ acc (if (= (u8->s64 (bytes-ref b i)) 10) 1 0)))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define input (read-all-bytes stdin))
  (match-define segments (+ 1 (count-newlines input 0 (bytes-length input) 0)))
  (begin
    (write-line
      (bytes-append
        (varargs list
          #"Read "
          (integer->decimal-bytes (bytes-length input))
          #" bytes across "
          (integer->decimal-bytes segments)
          #" segments:"))
      stdout)
    (write-all-bytes input stdout)
    0))
`,
  },
  {
    id: 'word-freq',
    name: 'Word Frequency (Dict & Set)',
    defaultStdin: 'yaspl wasm yaspl stdlib dict set yaspl',
    source: `#:module (word-freq)
#:import {
  (bytes)
  (data lifted-primitives)
  (dict)
  (io)
  (list)
  (maybe)
  (numbers)
  (prim)
  (set)
  (tuples)
}
(export
  (#:values main))
(types)

(define (add-word [w : Bytes] [counts : (Dict Bytes LiftedInt)]) : (Dict Bytes LiftedInt)
  (if (= (bytes-length w) 0)
      counts
      (case (dict-ref counts w)
        [(nothing) (dict-set counts w (lifted-int 1))]
        [(just (lifted-int n)) (dict-set counts w (lifted-int (+ n 1)))])))

(define (format-entry [k : Bytes] [v : LiftedInt] [acc : (List Bytes)]) : (List Bytes)
  (case v
    [(lifted-int n)
     (cons (bytes-append (varargs list k #": " (integer->decimal-bytes n))) acc)]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define words (bytes-split (read-all-bytes stdin) #" "))
  (match-define counts
    (foldl add-word words (ann (Dict Bytes LiftedInt) (make-dict bytes-cmp))))
  (match-define unique-words
    (foldl
      (lambda ([w : Bytes] [s : (Set Bytes)])
        (if (= (bytes-length w) 0) s (set-add s w)))
      words
      (ann (Set Bytes) (make-set bytes-cmp))))
  (begin
    (write-line
      (bytes-append (varargs list #"Unique words: " (integer->decimal-bytes (set-count unique-words))))
      stdout)
    (for-each
      (lambda ([line : Bytes]) (write-line line stdout))
      (reverse
        (dict-fold counts format-entry (ann (List Bytes) (empty)))))
    0))
`,
  },
  {
    id: 'regexp-demo',
    name: 'Regexp Matcher',
    defaultStdin: 'yaspl2\nyaspl99\nyaspl\nabc',
    source: `#:module (regexp-demo)
#:import {
  (bytes)
  (io)
  (list)
  (prim)
  (regexp)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define pat (varargs seq-regexp* (const-regexp #"yaspl") (rep+-regexp (digit-regexp))))
  (match-define lines (bytes-split (read-all-bytes stdin) #"\\n"))
  (begin
    (for-each
      (lambda ([line : Bytes])
        (if (= (bytes-length line) 0)
            (void)
            (write-line
              (bytes-append
                (varargs list
                  line
                  (if (regexp-match? pat line) #" -> match" #" -> no match")))
              stdout)))
      lines)
    0))
`,
  },
  {
    id: 'expr-eval',
    name: 'ADT Evaluator & Pretty Printer',
    defaultStdin: '',
    source: `#:module (expr-eval)
#:import {
  (bytes)
  (io)
  (join-list)
  (list)
  (maybe)
  (numbers)
  (pretty-printer)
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

(define (expr->doc [e : Expr]) : Doc
  (case e
    [(lit v) (doc-text (integer->decimal-bytes v))]
    [(add l r)
     (doc-append
       (doc-text #"(+ ")
       (doc-append
         (expr->doc l)
         (doc-append (doc-text #" ") (doc-append (expr->doc r) (doc-text #")")))))]
    [(mul l r)
     (doc-append
       (doc-text #"(* ")
       (doc-append
         (expr->doc l)
         (doc-append (doc-text #" ") (doc-append (expr->doc r) (doc-text #")")))))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define expr (add (lit 6) (mul (lit 7) (lit 5))))
  (match-define expr-str
    (case (pretty-print (expr->doc expr))
      [(nothing) #"(expr)"]
      [(just jl) (bytes-append (jl->list jl))]))
  (begin
    (write-line
      (bytes-append
        (varargs list expr-str #" = " (integer->decimal-bytes (eval expr))))
      stdout)
    0))
`,
  },
];

export class CancelledError extends Error {
  constructor(reason = 'Cancelled', { timedOut = false } = {}) {
    super(reason);
    this.name = 'CancelledError';
    this.reason = reason;
    this.timedOut = timedOut;
  }
}

export function createBrowserWorkerAdapter() {
  const worker = new Worker(new URL('./worker.js', import.meta.url), { type: 'module' });
  return {
    postMessage(msg) {
      worker.postMessage(msg);
    },
    async terminate() {
      worker.terminate();
    },
    subscribe(onMessage, onError) {
      const msgHandler = (event) => onMessage(event.data);
      const errHandler = (event) =>
        onError(event?.error || new Error(event?.message || 'Worker error'));
      worker.addEventListener('message', msgHandler);
      worker.addEventListener('error', errHandler);
      return () => {
        worker.removeEventListener('message', msgHandler);
        worker.removeEventListener('error', errHandler);
      };
    },
  };
}

export function createWorkerRuntime({
  compilerModule,
  stdlibBytes,
  createWorker = createBrowserWorkerAdapter,
}) {
  if (!(compilerModule instanceof WebAssembly.Module)) {
    throw new TypeError('compilerModule must be a compiled WebAssembly.Module');
  }
  const cachedStdlib =
    stdlibBytes instanceof Uint8Array
      ? stdlibBytes
      : new Uint8Array(stdlibBytes || 0);

  let nextId = 1;
  let workerGen = 0;
  let workerState = null;
  let activeJob = null;
  let disposed = false;

  function spawnWorker() {
    const gen = ++workerGen;
    const worker = createWorker();
    let readyResolve;
    let readyReject;
    const readyPromise = new Promise((resolve, reject) => {
      readyResolve = resolve;
      readyReject = reject;
    });
    readyPromise.catch(() => {});

    const state = { gen, worker, readyPromise };
    state.unsubscribe = worker.subscribe(
      (msg) => {
        if (state.gen !== workerGen || !msg || typeof msg !== 'object') {
          return;
        }
        if (msg.type === 'ready') {
          readyResolve();
          return;
        }
        if (msg.type === 'error' && msg.id == null) {
          readyReject(new Error(msg.message || 'Worker initialization failed'));
          return;
        }
        if (activeJob && activeJob.gen === state.gen && msg.id === activeJob.id) {
          const job = activeJob;
          activeJob = null;
          if (job.timerId != null) {
            clearTimeout(job.timerId);
          }
          if (msg.type === 'error') {
            job.reject(new Error(msg.message || 'Worker error'));
          } else {
            job.resolve(msg.result);
          }
        }
      },
      (err) => {
        if (state.gen !== workerGen) {
          return;
        }
        readyReject(err);
        if (activeJob && activeJob.gen === state.gen) {
          const job = activeJob;
          activeJob = null;
          if (job.timerId != null) {
            clearTimeout(job.timerId);
          }
          job.reject(err instanceof Error ? err : new Error(String(err)));
        }
      },
    );

    worker.postMessage({
      type: 'init',
      compilerModule,
      stdlibBytes: cachedStdlib,
    });
    workerState = state;
    return state;
  }

  async function ensureWorkerReady() {
    if (disposed) {
      throw new Error('Worker runtime has been disposed');
    }
    if (!workerState) {
      spawnWorker();
    }
    const state = workerState;
    await state.readyPromise;
    return state;
  }

  async function cancel(reason = 'Cancelled', { timedOut = false } = {}) {
    if (disposed) {
      return;
    }
    const prevJob = activeJob;
    activeJob = null;
    if (prevJob && prevJob.timerId != null) {
      clearTimeout(prevJob.timerId);
    }

    const prevWorker = workerState;
    workerGen++;
    workerState = null;
    if (prevWorker) {
      if (prevWorker.unsubscribe) {
        prevWorker.unsubscribe();
      }
      await prevWorker.worker.terminate();
    }

    if (prevJob) {
      prevJob.reject(new CancelledError(reason, { timedOut }));
    }

    if (!disposed) {
      spawnWorker();
    }
  }

  async function sendRequest(payload, { timeoutMs = 0 } = {}) {
    if (activeJob) {
      throw new Error('A compile or run operation is already in progress');
    }
    const state = await ensureWorkerReady();
    if (activeJob) {
      throw new Error('A compile or run operation is already in progress');
    }

    const id = nextId++;
    return new Promise((resolve, reject) => {
      let timerId = null;
      if (timeoutMs > 0) {
        const secs = (timeoutMs / 1000).toFixed(timeoutMs % 1000 === 0 ? 0 : 1);
        timerId = setTimeout(() => {
          void cancel(`Timed out after ${secs}s`, { timedOut: true });
        }, timeoutMs);
      }
      activeJob = {
        id,
        gen: state.gen,
        timerId,
        resolve,
        reject,
      };
      state.worker.postMessage({ id, ...payload });
    });
  }

  async function compile(source, { extraLibs = [], timeoutMs = 0 } = {}) {
    return sendRequest({ type: 'compile', source, extraLibs }, { timeoutMs });
  }

  async function run(
    source,
    { stdin = '', extraLibs = [], timeoutMs = 0, maxStdoutBytes, maxStderrBytes } = {},
  ) {
    return sendRequest(
      { type: 'run', source, stdin, extraLibs, maxStdoutBytes, maxStderrBytes },
      { timeoutMs },
    );
  }

  async function dispose() {
    disposed = true;
    const prevJob = activeJob;
    activeJob = null;
    if (prevJob && prevJob.timerId != null) {
      clearTimeout(prevJob.timerId);
    }
    const prevWorker = workerState;
    workerGen++;
    workerState = null;
    if (prevWorker) {
      if (prevWorker.unsubscribe) {
        prevWorker.unsubscribe();
      }
      await prevWorker.worker.terminate();
    }
    if (prevJob) {
      prevJob.reject(new CancelledError('Disposed'));
    }
  }

  return {
    ready: () => ensureWorkerReady().then(() => undefined),
    compile,
    run,
    cancel,
    dispose,
  };
}

async function fetchCompilerModule() {
  const resp = await fetch('./compiler.wasm');
  if (!resp.ok) {
    throw new Error(`HTTP ${resp.status} fetching ./compiler.wasm`);
  }
  if (typeof WebAssembly.compileStreaming === 'function') {
    try {
      const streamResp = typeof resp.clone === 'function' ? resp.clone() : resp;
      return await WebAssembly.compileStreaming(streamResp);
    } catch {
      // Fallback for servers without application/wasm streaming support
    }
  }
  const bytes = await resp.arrayBuffer();
  return WebAssembly.compile(bytes);
}

async function fetchStdlibBytes() {
  const resp = await fetch('./stdlib.bin');
  if (!resp.ok) {
    throw new Error(`HTTP ${resp.status} fetching ./stdlib.bin`);
  }
  return new Uint8Array(await resp.arrayBuffer());
}

export async function initApp() {
  const statusBadge = document.getElementById('status-badge');
  const exampleSelect = document.getElementById('example-select');
  const timeoutSelect = document.getElementById('timeout-select');
  const sourceInput = document.getElementById('source-input');
  const stdinInput = document.getElementById('stdin-input');
  const runBtn = document.getElementById('run-btn');
  const compileBtn = document.getElementById('compile-btn');
  const stopBtn = document.getElementById('stop-btn');

  const tabOutput = document.getElementById('tab-output');
  const tabAnalysis = document.getElementById('tab-analysis');
  const panelOutput = document.getElementById('panel-output');
  const panelAnalysis = document.getElementById('panel-analysis');

  const exitBadge = document.getElementById('exit-badge');
  const truncationBanner = document.getElementById('truncation-banner');
  const truncationMessage = document.getElementById('truncation-message');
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

  let runtime = null;
  let isBusy = false;

  function setStatus(text, kind = 'neutral') {
    statusBadge.textContent = text;
    statusBadge.dataset.status = kind;
  }

  function setBusy(busy) {
    isBusy = busy;
    runBtn.disabled = busy || !runtime;
    compileBtn.disabled = busy || !runtime;
    exampleSelect.disabled = busy;
    stopBtn.disabled = !busy;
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

  function hideTruncation() {
    truncationBanner.hidden = true;
    truncationMessage.textContent = '';
  }

  function renderTruncation(result) {
    const parts = [];
    if (result.stdoutTruncated) {
      const kept = result.stdoutBytes ? result.stdoutBytes.length : 0;
      parts.push(
        `stdout exceeded ${kept.toLocaleString()} bytes (${(result.stdoutTotalBytes || kept).toLocaleString()} bytes total)`,
      );
    }
    if (result.stderrTruncated) {
      const kept = result.stderrBytes ? result.stderrBytes.length : 0;
      parts.push(
        `stderr exceeded ${kept.toLocaleString()} bytes (${(result.stderrTotalBytes || kept).toLocaleString()} bytes total)`,
      );
    }
    if (parts.length > 0) {
      truncationBanner.hidden = false;
      truncationMessage.textContent = `Capture limit reached: ${parts.join('; ')}.`;
    } else {
      hideTruncation();
    }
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
    hideTruncation();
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
    renderTruncation(result);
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
    hideTruncation();
    clearAnalysis();
    if (runtime) {
      setStatus('Ready (Web Worker Wasm)', 'ready');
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
    if (!isBusy) {
      loadExample(exampleSelect.value);
    }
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
      void handleRun();
    }
  });

  function getTimeoutMs() {
    const parsed = Number.parseInt(timeoutSelect.value, 10);
    return Number.isFinite(parsed) && parsed > 0 ? parsed : 0;
  }

  async function handleCompileOnly() {
    if (!runtime || isBusy) {
      return;
    }
    setBusy(true);
    setStatus('Compiling in Worker...', 'busy');
    try {
      const result = await runtime.compile(sourceInput.value, { timeoutMs: getTimeoutMs() });
      renderCompileOnlyResult(result);
    } catch (err) {
      clearAnalysis();
      hideTruncation();
      if (err instanceof CancelledError) {
        setStatus(err.reason, 'warn');
        exitBadge.textContent = err.reason;
        exitBadge.dataset.status = 'warn';
      } else {
        setStatus('Internal Error', 'error');
        exitBadge.textContent = 'Internal Error';
        exitBadge.dataset.status = 'error';
        compileErrorSection.hidden = false;
        compileErrorEl.textContent = err.message || String(err);
      }
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
    } finally {
      setBusy(false);
    }
  }

  async function handleRun() {
    if (!runtime || isBusy) {
      return;
    }
    setBusy(true);
    setStatus('Compiling & Running in Worker...', 'busy');
    try {
      const result = await runtime.run(sourceInput.value, {
        stdin: stdinInput.value,
        timeoutMs: getTimeoutMs(),
      });
      renderRunResult(result);
    } catch (err) {
      clearAnalysis();
      hideTruncation();
      if (err instanceof CancelledError) {
        setStatus(err.reason, 'warn');
        exitBadge.textContent = err.reason;
        exitBadge.dataset.status = 'warn';
      } else {
        setStatus('Internal Error', 'error');
        exitBadge.textContent = 'Internal Error';
        exitBadge.dataset.status = 'error';
        compileErrorSection.hidden = false;
        compileErrorEl.textContent = err.message || String(err);
      }
      stdoutEl.textContent = '';
      stderrSection.hidden = true;
      stderrEl.textContent = '';
      setActiveTab('output');
    } finally {
      setBusy(false);
    }
  }

  compileBtn.addEventListener('click', () => {
    void handleCompileOnly();
  });
  runBtn.addEventListener('click', () => {
    void handleRun();
  });
  stopBtn.addEventListener('click', () => {
    if (runtime && isBusy) {
      void runtime.cancel('Cancelled by user');
    }
  });

  setBusy(false);
  setStatus('Loading Wasm Compiler & Stdlib...', 'busy');
  try {
    const [compilerModule, stdlibBytes] = await Promise.all([
      fetchCompilerModule(),
      fetchStdlibBytes(),
    ]);
    runtime = createWorkerRuntime({ compilerModule, stdlibBytes });
    await runtime.ready();
    setBusy(false);
    setStatus('Ready (Web Worker Wasm)', 'ready');
  } catch (err) {
    setStatus('Load Failed', 'error');
    compileErrorSection.hidden = false;
    compileErrorEl.textContent = err.message || String(err);
    exitBadge.textContent = 'Load Error';
    exitBadge.dataset.status = 'error';
  }
}

if (typeof window !== 'undefined' && typeof document !== 'undefined') {
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', () => {
      void initApp();
    });
  } else {
    void initApp();
  }
}
