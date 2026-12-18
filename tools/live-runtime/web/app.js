import { EXAMPLES } from './examples.js';
import { CancelledError, createWorkerRuntime } from './runtime.js';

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

  function renderTruncation(output) {
    const parts = [];
    if (output.stdoutTruncated) {
      const kept = output.stdoutStoredBytes ?? 0;
      parts.push(
        `stdout exceeded ${kept.toLocaleString()} bytes (${(output.stdoutTotalBytes || kept).toLocaleString()} bytes total)`,
      );
    }
    if (output.stderrTruncated) {
      const kept = output.stderrStoredBytes ?? 0;
      parts.push(
        `stderr exceeded ${kept.toLocaleString()} bytes (${(output.stderrTotalBytes || kept).toLocaleString()} bytes total)`,
      );
    }
    if (parts.length > 0) {
      truncationBanner.hidden = false;
      truncationMessage.textContent = `Capture limit reached: ${parts.join('; ')}.`;
    } else {
      hideTruncation();
    }
  }

  function renderStreamOutput(output) {
    renderTruncation(output);
    stdoutEl.textContent = output.stdout || '';
    if (output.stderr && output.stderr.length > 0) {
      stderrSection.hidden = false;
      stderrEl.textContent = output.stderr;
    } else {
      stderrSection.hidden = true;
      stderrEl.textContent = '';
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
    if (!result.ok) {
      hideTruncation();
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
    renderStreamOutput(result);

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

    setActiveTab('output');
  }

  function renderError(err) {
    clearAnalysis();
    if (err instanceof CancelledError) {
      setStatus(err.reason, 'warn');
      exitBadge.textContent = err.reason;
      exitBadge.dataset.status = 'warn';
      compileErrorSection.hidden = true;
      compileErrorEl.textContent = '';
      if (err.partialOutput) {
        renderStreamOutput(err.partialOutput);
      } else {
        hideTruncation();
        stdoutEl.textContent = '';
        stderrSection.hidden = true;
        stderrEl.textContent = '';
      }
    } else {
      hideTruncation();
      setStatus('Internal Error', 'error');
      exitBadge.textContent = 'Internal Error';
      exitBadge.dataset.status = 'error';
      compileErrorSection.hidden = false;
      compileErrorEl.textContent = err?.message || String(err);
      stdoutEl.textContent = '';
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
      renderError(err);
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
    compileErrorSection.hidden = true;
    compileErrorEl.textContent = '';
    hideTruncation();
    stdoutEl.textContent = '';
    stderrSection.hidden = true;
    stderrEl.textContent = '';
    exitBadge.textContent = 'Running...';
    exitBadge.dataset.status = 'neutral';
    setActiveTab('output');
    try {
      const result = await runtime.run(sourceInput.value, {
        stdin: stdinInput.value,
        timeoutMs: getTimeoutMs(),
        onOutput: (partial) => renderStreamOutput(partial),
      });
      renderRunResult(result);
    } catch (err) {
      renderError(err);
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
