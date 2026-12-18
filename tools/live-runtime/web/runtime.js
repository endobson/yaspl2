export class CancelledError extends Error {
  constructor(reason = 'Cancelled', { timedOut = false, partialOutput = null } = {}) {
    super(reason);
    this.name = 'CancelledError';
    this.reason = reason;
    this.timedOut = timedOut;
    this.partialOutput = partialOutput;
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

function emptyPartialOutput() {
  return {
    stdout: '',
    stderr: '',
    stdoutStoredBytes: 0,
    stderrStoredBytes: 0,
    stdoutTotalBytes: 0,
    stderrTotalBytes: 0,
    stdoutTruncated: false,
    stderrTruncated: false,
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
    let readySettled = false;
    const readyPromise = new Promise((resolve, reject) => {
      readyResolve = (val) => {
        if (!readySettled) {
          readySettled = true;
          resolve(val);
        }
      };
      readyReject = (err) => {
        if (!readySettled) {
          readySettled = true;
          reject(err);
        }
      };
    });
    readyPromise.catch(() => {});

    const state = { gen, worker, readyPromise, readyReject };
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
          if (msg.type === 'output') {
            const p = activeJob.partialOutput;
            if (msg.stream === 'stdout') {
              p.stdout += msg.text || '';
              p.stdoutStoredBytes = msg.storedBytes ?? p.stdoutStoredBytes;
              p.stdoutTotalBytes = msg.totalBytes ?? p.stdoutTotalBytes;
              p.stdoutTruncated = Boolean(msg.truncated);
            } else if (msg.stream === 'stderr') {
              p.stderr += msg.text || '';
              p.stderrStoredBytes = msg.storedBytes ?? p.stderrStoredBytes;
              p.stderrTotalBytes = msg.totalBytes ?? p.stderrTotalBytes;
              p.stderrTruncated = Boolean(msg.truncated);
            }
            if (activeJob.onOutput) {
              activeJob.onOutput({ ...p });
            }
            return;
          }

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
        const errorObj = err instanceof Error ? err : new Error(String(err));
        readyReject(errorObj);
        if (activeJob && activeJob.gen === state.gen) {
          const job = activeJob;
          activeJob = null;
          if (job.timerId != null) {
            clearTimeout(job.timerId);
          }
          job.reject(errorObj);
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

    const cancelErr = new CancelledError(reason, {
      timedOut,
      partialOutput: prevJob ? { ...prevJob.partialOutput } : null,
    });

    const prevWorker = workerState;
    workerGen++;
    workerState = null;
    if (prevWorker) {
      prevWorker.readyReject(cancelErr);
      if (prevWorker.unsubscribe) {
        prevWorker.unsubscribe();
      }
      await prevWorker.worker.terminate();
    }

    if (prevJob) {
      prevJob.reject(cancelErr);
    }

    if (!disposed && !workerState) {
      spawnWorker();
    }
  }

  async function sendRequest(payload, { timeoutMs = 0, onOutput = null } = {}) {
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
        onOutput,
        partialOutput: emptyPartialOutput(),
        resolve,
        reject,
      };
      state.worker.postMessage({ id, ...payload });
    });
  }

  async function compile(source, { timeoutMs = 0 } = {}) {
    return sendRequest({ type: 'compile', source }, { timeoutMs });
  }

  async function run(
    source,
    { stdin = '', timeoutMs = 0, maxStdoutBytes, maxStderrBytes, onOutput } = {},
  ) {
    return sendRequest(
      { type: 'run', source, stdin, maxStdoutBytes, maxStderrBytes },
      { timeoutMs, onOutput },
    );
  }

  async function dispose() {
    disposed = true;
    const prevJob = activeJob;
    activeJob = null;
    if (prevJob && prevJob.timerId != null) {
      clearTimeout(prevJob.timerId);
    }
    const disposeErr = new CancelledError('Disposed', {
      partialOutput: prevJob ? { ...prevJob.partialOutput } : null,
    });
    const prevWorker = workerState;
    workerGen++;
    workerState = null;
    if (prevWorker) {
      prevWorker.readyReject(disposeErr);
      if (prevWorker.unsubscribe) {
        prevWorker.unsubscribe();
      }
      await prevWorker.worker.terminate();
    }
    if (prevJob) {
      prevJob.reject(disposeErr);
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
