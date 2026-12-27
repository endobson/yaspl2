#!/usr/bin/env python3
"""Aggregate per-module `.pipeline.json` files into a compact whole-target metrics bundle."""

import argparse
import json
from pathlib import Path
import sys


def add_nested(dst, src):
    for key, val in src.items():
        if isinstance(val, dict):
            target = dst.setdefault(key, {})
            add_nested(target, val)
        elif isinstance(val, int) and not isinstance(val, bool):
            dst[key] = dst.get(key, 0) + val


def strip_module(data):
    return {
        "module_name": data["module_name"],
        "source_path": data.get("source_path", ""),
        "module_metrics": data["module_metrics"],
        "functions": [
            {
                "name": fn["name"],
                "display_name": fn.get("display_name", fn["name"]),
                "metrics": fn["metrics"],
            }
            for fn in data.get("functions", [])
        ],
    }


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", required=True, help="Output aggregated metrics JSON path")
    parser.add_argument("inputs", nargs="*", help="Input .pipeline.json files")
    args = parser.parse_args(argv)

    modules_by_name = {}
    for raw in args.inputs:
        data = json.loads(Path(raw).read_text(encoding="utf-8"))
        compact = strip_module(data)
        modules_by_name[compact["module_name"]] = compact

    modules = [modules_by_name[k] for k in sorted(modules_by_name.keys())]
    totals = {}
    for mod in modules:
        add_nested(totals, mod["module_metrics"])

    bundle = {
        "schema_version": 1,
        "num_modules": len(modules),
        "totals": totals,
        "modules": modules,
    }
    out = Path(args.out)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(bundle, separators=(",", ":"), sort_keys=True) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
