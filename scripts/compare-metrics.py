#!/usr/bin/env python3
"""Summarize and diff aggregated YASPL2 compiler pipeline metrics JSON bundles."""

import argparse
import json
from pathlib import Path
import sys

TRACKED_METRICS = [
    ("il_opt.expr_nodes", ("il_opt", "expr_nodes")),
    ("il_opt.make_variants", ("il_opt", "make_variants")),
    ("il_opt.create_closures", ("il_opt", "create_closures")),
    ("il_opt.closure_calls", ("il_opt", "closure_calls")),
    ("x86_64.reg_opt_blocks", ("x86_64", "reg_opt_blocks")),
    ("x86_64.reg_opt_insts", ("x86_64", "reg_opt_insts")),
    ("x86_64.spill_loads", ("x86_64", "spill_loads")),
    ("x86_64.spill_stores", ("x86_64", "spill_stores")),
    ("x86_64.asm_insts", ("x86_64", "asm_insts")),
    ("x86_64.asm_movs", ("x86_64", "asm_movs")),
    ("x86_64.text_bytes", ("x86_64", "text_bytes")),
    ("x86_64.rodata_bytes", ("x86_64", "rodata_bytes")),
    ("wasm.insts", ("wasm", "insts")),
    ("wasm.locals", ("wasm", "locals")),
    ("wasm.code_bytes", ("wasm", "code_bytes")),
]


def get_metric(metrics, path):
    cur = metrics or {}
    for part in path:
        if not isinstance(cur, dict):
            return 0
        cur = cur.get(part, 0)
    return int(cur) if isinstance(cur, (int, float)) and not isinstance(cur, bool) else 0


def fmt_pct(before, after):
    if before == 0:
        return "n/a" if after != 0 else "0.00%"
    return f"{((after - before) * 100.0 / before):+.2f}%"


def load_json_file(path):
    try:
        return json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        print(f"Error reading JSON file {path}: {exc}", file=sys.stderr)
        sys.exit(2)


def cmd_summarize(args):
    data = load_json_file(args.metrics)
    totals = data.get("totals", {})
    print(f"## Compiler Pipeline Metrics ({data.get('num_modules', len(data.get('modules', [])))} modules)\n")
    print("| Metric | Total |")
    print("| --- | ---: |")
    print(f"| num_functions | {get_metric(totals, ('num_functions',))} |")
    print(f"| num_constants | {get_metric(totals, ('num_constants',))} |")
    for label, path in TRACKED_METRICS:
        print(f"| {label} | {get_metric(totals, path)} |")

    mods = data.get("modules", [])
    top_x86 = sorted(mods, key=lambda m: get_metric(m.get("module_metrics"), ("x86_64", "text_bytes")), reverse=True)[:10]
    print("\n### Top 10 Modules by x86-64 `text_bytes`\n")
    print("| Module | Funcs | x86_64 text_bytes | Spills (L+S) | Wasm code_bytes |")
    print("| --- | ---: | ---: | ---: | ---: |")
    for m in top_x86:
        mm = m.get("module_metrics", {})
        sp = get_metric(mm, ("x86_64", "spill_loads")) + get_metric(mm, ("x86_64", "spill_stores"))
        print(
            f"| `{m['module_name']}` | {get_metric(mm, ('num_functions',))} | "
            f"{get_metric(mm, ('x86_64', 'text_bytes'))} | {sp} | "
            f"{get_metric(mm, ('wasm', 'code_bytes'))} |"
        )
    return 0


def index_functions(data):
    out = {}
    for mod in data.get("modules", []):
        mname = mod["module_name"]
        for fn in mod.get("functions", []):
            key = f"{mname}::{fn['name']}"
            out[key] = (fn.get("display_name", fn["name"]), fn.get("metrics", {}))
    return out


def cmd_diff(args):
    before = load_json_file(args.before)
    after = load_json_file(args.after)
    tb = before.get("totals", {})
    ta = after.get("totals", {})

    diff_metrics = [
        ("num_functions", ("num_functions",)),
        ("num_constants", ("num_constants",)),
    ] + TRACKED_METRICS
    summary = []
    for label, path in diff_metrics:
        vb = get_metric(tb, path)
        va = get_metric(ta, path)
        summary.append({
            "metric": label,
            "before": vb,
            "after": va,
            "delta": va - vb,
            "pct": fmt_pct(vb, va),
        })

    fb_map = index_functions(before)
    fa_map = index_functions(after)
    all_keys = sorted(set(fb_map.keys()) | set(fa_map.keys()))
    movers = []
    for key in all_keys:
        in_b = key in fb_map
        in_a = key in fa_map
        disp_b, mb = fb_map.get(key, (key, {}))
        disp_a, ma = fa_map.get(key, (disp_b, {}))
        dt = get_metric(ma, ("x86_64", "text_bytes")) - get_metric(mb, ("x86_64", "text_bytes"))
        dw = get_metric(ma, ("wasm", "code_bytes")) - get_metric(mb, ("wasm", "code_bytes"))
        ds = (
            get_metric(ma, ("x86_64", "spill_loads")) + get_metric(ma, ("x86_64", "spill_stores"))
            - get_metric(mb, ("x86_64", "spill_loads")) - get_metric(mb, ("x86_64", "spill_stores"))
        )
        if not in_b or not in_a or dt != 0 or dw != 0 or ds != 0:
            status = "added" if not in_b else ("removed" if not in_a else "changed")
            movers.append({
                "key": key,
                "display_name": disp_a,
                "status": status,
                "d_text_bytes": dt,
                "d_wasm_code_bytes": dw,
                "d_spills": ds,
                "score": abs(dt) + abs(dw) + abs(ds),
            })
    movers.sort(key=lambda r: (r["score"], abs(r["d_text_bytes"]), abs(r["d_wasm_code_bytes"])), reverse=True)
    top_movers = movers[:args.top]

    if args.format == "json":
        print(json.dumps({"summary": summary, "top_movers": top_movers}, indent=2))
        return 0

    print("## Compiler Metrics Diff\n")
    print("| Metric | Before | After | Delta | % |")
    print("| --- | ---: | ---: | ---: | ---: |")
    for row in summary:
        print(
            f"| {row['metric']} | {row['before']} | {row['after']} | "
            f"{row['delta']:+d} | {row['pct']} |"
        )
    if top_movers:
        print(f"\n### Top {len(top_movers)} Function Movers\n")
        print("| Function | Status | Δ text_bytes | Δ wasm code_bytes | Δ spills |")
        print("| --- | --- | ---: | ---: | ---: |")
        for r in top_movers:
            print(
                f"| `{r['display_name']}` | {r['status']} | {r['d_text_bytes']:+d} | "
                f"{r['d_wasm_code_bytes']:+d} | {r['d_spills']:+d} |"
            )
    elif not movers:
        print("\nNo per-function changes in `text_bytes`, `wasm.code_bytes`, or spills.")
    return 0


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_sum = sub.add_parser("summarize", help="Print Markdown summary table")
    p_sum.add_argument("metrics", help="Aggregated metrics JSON path")
    p_sum.set_defaults(func=cmd_summarize)

    p_diff = sub.add_parser("diff", help="Diff two aggregated metrics JSON files")
    p_diff.add_argument("before", help="Baseline metrics JSON")
    p_diff.add_argument("after", help="Candidate metrics JSON")
    p_diff.add_argument("--top", type=int, default=15, help="Number of top function movers")
    p_diff.add_argument("--format", choices=["markdown", "json"], default="markdown")
    p_diff.set_defaults(func=cmd_diff)

    args = parser.parse_args(argv)
    if args.cmd == "diff" and args.top < 0:
        parser.error("--top must be >= 0")
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
