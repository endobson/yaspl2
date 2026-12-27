#!/usr/bin/env python3
"""Run YASPL2 benchmark workloads in fresh subprocesses (native x86-64 and/or Wasm/WASI).

Timing note: native `wall_ms` measures full subprocess launch (fork/exec/exit), whereas
Wasm `wall_ms` measures `wasi.start(instance)` inside Node (excluding Wasm compilation).
"""

import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import time

WORKLOADS = ["dict-ops", "list-sort", "pattern-cmp", "bytes-scan", "compile-snippet"]

NODE_WASI_SCRIPT = r"""
import fs from 'node:fs';
import { WASI } from 'node:wasi';
const [wasmPath, workload, iters] = process.argv.slice(1);
const wasi = new WASI({
  version: 'preview1',
  returnOnExit: true,
  args: [wasmPath, workload, iters],
  env: {},
  preopens: { '.': process.cwd() },
});
const bytes = fs.readFileSync(wasmPath);
const module = await WebAssembly.compile(bytes);
const instance = await WebAssembly.instantiate(module, {
  wasi_snapshot_preview1: wasi.wasiImport,
});
const t0 = process.hrtime.bigint();
let exitCode = 0;
try {
  exitCode = wasi.start(instance) ?? 0;
} catch (e) {
  if (e && typeof e.code === 'number') exitCode = e.code;
  else throw e;
}
const wallMs = Number(process.hrtime.bigint() - t0) / 1e6;
const memBytes = instance.exports.memory ? instance.exports.memory.buffer.byteLength : 0;
console.error(JSON.stringify({ exit_code: exitCode, wall_ms: wallMs, mem_bytes: memBytes }));
process.exit(exitCode);
"""


def parse_checksum_output(stdout, workload):
    out = stdout.strip()
    parts = out.split()
    if len(parts) != 2:
        raise RuntimeError(f"Malformed benchmark output for {workload!r}: {out!r}")
    if parts[0] != workload:
        raise RuntimeError(f"Workload mismatch: expected {workload!r}, got {parts[0]!r}")
    try:
        return int(parts[1])
    except ValueError as exc:
        raise RuntimeError(f"Invalid integer checksum for {workload!r}: {parts[1]!r}") from exc


def run_native_once(binary, workload, iters):
    r_fd, w_fd = os.pipe()
    pid = None
    reaped = False
    r_closed = False
    w_closed = False
    status = 0
    ru = None
    t0 = time.perf_counter_ns()
    try:
        pid = os.fork()
        if pid == 0:
            try:
                os.close(r_fd)
                if w_fd != 1:
                    os.dup2(w_fd, 1)
                    os.close(w_fd)
                os.execv(binary, [binary, workload, str(iters)])
            except BaseException as exc:
                try:
                    os.write(2, f"execv failed for {binary}: {exc}\n".encode("utf-8", errors="replace"))
                finally:
                    os._exit(127)
        os.close(w_fd)
        w_closed = True
        chunks = []
        while True:
            chunk = os.read(r_fd, 4096)
            if not chunk:
                break
            chunks.append(chunk)
        os.close(r_fd)
        r_closed = True
        _, status, ru = os.wait4(pid, 0)
        reaped = True
    finally:
        if not r_closed:
            os.close(r_fd)
        if not w_closed:
            os.close(w_fd)
        if pid is not None and pid > 0 and not reaped:
            os.wait4(pid, 0)
    wall_ms = (time.perf_counter_ns() - t0) / 1e6
    if not os.WIFEXITED(status) or os.WEXITSTATUS(status) != 0:
        raise RuntimeError(f"Native benchmark {workload} failed with status {status}")
    out = b"".join(chunks).decode("utf-8", errors="replace")
    checksum = parse_checksum_output(out, workload)
    maxrss_kib = int(ru.ru_maxrss // 1024) if sys.platform == "darwin" else int(ru.ru_maxrss)
    return {"wall_ms": wall_ms, "peak_rss_kib": maxrss_kib, "checksum": checksum}


def run_wasm_once(wasm_path, workload, iters):
    proc = subprocess.run(
        [
            "node",
            "--disable-warning=ExperimentalWarning",
            "--input-type=module",
            "-e",
            NODE_WASI_SCRIPT,
            wasm_path,
            workload,
            str(iters),
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        raise RuntimeError(
            f"Wasm benchmark {workload} failed (exit {proc.returncode})\n"
            f"stdout: {proc.stdout}\nstderr: {proc.stderr}"
        )
    checksum = parse_checksum_output(proc.stdout, workload)
    stderr_lines = proc.stderr.strip().splitlines()
    if not stderr_lines:
        raise RuntimeError(f"Wasm benchmark {workload} emitted no timing metadata on stderr")
    meta = json.loads(stderr_lines[-1])
    return {"wall_ms": float(meta["wall_ms"]), "mem_bytes": int(meta["mem_bytes"]), "checksum": checksum}


def summarize_samples(samples, mem_key, workload):
    checksums = {s["checksum"] for s in samples}
    if len(checksums) != 1:
        raise RuntimeError(f"Inconsistent checksums for {workload}: {sorted(checksums)}")
    walls = [s["wall_ms"] for s in samples]
    mems = [s[mem_key] for s in samples]
    return {
        "median_wall_ms": round(statistics.median(walls), 3),
        "min_wall_ms": round(min(walls), 3),
        f"median_{mem_key}": int(statistics.median(mems)),
        "checksum": samples[0]["checksum"],
        "runs": len(samples),
    }


def load_json_file(path):
    try:
        return json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        print(f"Error reading JSON file {path}: {exc}", file=sys.stderr)
        sys.exit(2)


def fmt_compare(before_path, after_path):
    b = load_json_file(before_path)
    a = load_json_file(after_path)
    print("## Benchmark Comparison\n")
    if b.get("iters") != a.get("iters"):
        print(f"> WARNING: `iters` mismatch (before={b.get('iters')}, after={a.get('iters')})\n")
    for backend, mem_key, mem_unit in (("native", "peak_rss_kib", "KiB"), ("wasm", "mem_bytes", "B")):
        bm = b.get(backend, {})
        am = a.get(backend, {})
        names = sorted(set(bm.keys()) | set(am.keys()))
        if not names:
            continue
        print(f"### {backend}\n")
        print(f"| Workload | Before (ms) | After (ms) | Δ Wall | Before ({mem_unit}) | After ({mem_unit}) | Δ Mem | Note |")
        print("| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |")
        for w in names:
            rb = bm.get(w)
            ra = am.get(w)
            if rb is None:
                print(f"| `{w}` | n/a | {ra['median_wall_ms']:.3f} | n/a | n/a | {ra[f'median_{mem_key}']} | n/a | added |")
                continue
            if ra is None:
                print(f"| `{w}` | {rb['median_wall_ms']:.3f} | n/a | n/a | {rb[f'median_{mem_key}']} | n/a | n/a | removed |")
                continue
            wb, wa = rb.get("median_wall_ms", 0.0), ra.get("median_wall_ms", 0.0)
            mb, ma = rb.get(f"median_{mem_key}", 0), ra.get(f"median_{mem_key}", 0)
            dw = f"{wa - wb:+.3f} ms"
            dm = f"{ma - mb:+d} {mem_unit}"
            note = ""
            if rb.get("checksum") != ra.get("checksum"):
                note = f"CHECKSUM MISMATCH ({rb.get('checksum')} != {ra.get('checksum')})"
            print(f"| `{w}` | {wb:.3f} | {wa:.3f} | {dw} | {mb} | {ma} | {dm} | {note} |")
        print()


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--native-bin", help="Path to native benchmark-main binary")
    parser.add_argument("--wasm-bin", help="Path to Wasm benchmark-main.wasm binary")
    parser.add_argument("--workloads", nargs="+", default=WORKLOADS, choices=WORKLOADS)
    parser.add_argument("--iters", type=int, default=5)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--out", help="Write results JSON to this path")
    parser.add_argument("--compare", nargs=2, metavar=("BEFORE", "AFTER"),
                        help="Compare two saved benchmark result JSON files as Markdown")
    args = parser.parse_args(argv)

    if args.compare:
        fmt_compare(args.compare[0], args.compare[1])
        return 0
    if not args.native_bin and not args.wasm_bin:
        parser.error("Specify --native-bin, --wasm-bin, or --compare")
    if args.iters < 1:
        parser.error("--iters must be >= 1")
    if args.runs < 1:
        parser.error("--runs must be >= 1")

    result = {"schema_version": 1, "iters": args.iters, "runs": args.runs, "native": {}, "wasm": {}}
    if args.native_bin:
        native_bin = str(Path(args.native_bin).resolve())
        for w in args.workloads:
            samples = [run_native_once(native_bin, w, args.iters) for _ in range(args.runs)]
            result["native"][w] = summarize_samples(samples, "peak_rss_kib", w)
    if args.wasm_bin:
        wasm_bin = str(Path(args.wasm_bin).resolve())
        for w in args.workloads:
            samples = [run_wasm_once(wasm_bin, w, args.iters) for _ in range(args.runs)]
            result["wasm"][w] = summarize_samples(samples, "mem_bytes", w)

    if result["native"] and result["wasm"]:
        for w in args.workloads:
            nc = result["native"][w]["checksum"]
            wc = result["wasm"][w]["checksum"]
            if nc != wc:
                raise RuntimeError(f"Checksum mismatch between native ({nc}) and wasm ({wc}) for {w}")

    if args.out:
        out = Path(args.out)
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(result, indent=2, sort_keys=True) + "\n", encoding="utf-8")

    print(json.dumps(result, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
