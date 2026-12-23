#!/usr/bin/env python3
"""Render standalone single-version or cross-version HTML pipeline visualizations."""

import argparse
import json
from pathlib import Path
import sys


def expand_pipeline_inputs(paths):
    """Expand file and directory paths into a sorted list of `.pipeline.json` files."""
    files = []
    for raw in paths:
        p = Path(raw)
        if p.is_dir():
            for candidate in sorted(p.rglob("*.pipeline.json")):
                if candidate.name.endswith((".metrics.pipeline.json", ".html.pipeline.json")):
                    continue
                files.append(candidate)
        elif p.is_file():
            files.append(p)
        else:
            raise FileNotFoundError(f"Pipeline JSON path not found: {raw}")
    if not files:
        raise ValueError(f"No .pipeline.json files found in: {paths}")
    return files


def escape_json_for_script(raw_json):
    """Escape sequences that could prematurely terminate or corrupt an inline HTML <script>."""
    return (
        raw_json.replace("</", "\\u003c/")
        .replace("<!--", "\\u003c!--")
        .replace("\u2028", "\\u2028")
        .replace("\u2029", "\\u2029")
    )


def load_module_map(paths):
    """Load `.pipeline.json` files into a dict keyed by `module_name`."""
    mod_map = {}
    for path in expand_pipeline_inputs(paths):
        data = json.loads(path.read_text(encoding="utf-8"))
        name = data.get("module_name") or path.name
        if name in mod_map:
            raise ValueError(f"Duplicate module_name {name!r} found in {path}")
        mod_map[name] = data
    return mod_map


def build_payload(args):
    """Construct the embedded JSON payload for either single or compare mode."""
    if args.single:
        data = json.loads(Path(args.single).read_text(encoding="utf-8"))
        label_a = args.label_a or Path(args.single).name
        return {
            "mode": "single",
            "label_a": label_a,
            "label_b": "",
            "modules": [
                {
                    "module_name": data.get("module_name") or Path(args.single).name,
                    "a": data,
                    "b": None,
                }
            ],
        }
    map_a = load_module_map(args.compare)
    map_b = load_module_map(args.vs)
    all_names = sorted(set(map_a.keys()) | set(map_b.keys()))
    return {
        "mode": "compare",
        "label_a": args.label_a or "Before",
        "label_b": args.label_b or "After",
        "modules": [
            {
                "module_name": name,
                "a": map_a.get(name),
                "b": map_b.get(name),
            }
            for name in all_names
        ],
    }


def render_html(template_path, payload, out_path):
    """Substitute `__PIPELINE_DATA__` in the HTML template with escaped JSON."""
    template = Path(template_path).read_text(encoding="utf-8")
    if "__PIPELINE_DATA__" not in template:
        raise ValueError(f"Template missing __PIPELINE_DATA__ placeholder: {template_path}")
    encoded = json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
    safe = escape_json_for_script(encoded)
    html = template.replace("__PIPELINE_DATA__", safe, 1)
    out = Path(out_path)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(html, encoding="utf-8")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--single", help="Single .pipeline.json input file")
    mode.add_argument("--compare", nargs="+", help="Baseline .pipeline.json file(s) or dir(s)")
    parser.add_argument("--vs", nargs="+", help="Candidate .pipeline.json file(s) or dir(s)")
    parser.add_argument("--label-a", help="Display label for baseline/single snapshot")
    parser.add_argument("--label-b", help="Display label for candidate snapshot")
    parser.add_argument("--template", required=True, help="Path to pipeline-viewer-template.html")
    parser.add_argument("--out", required=True, help="Output HTML file path")
    args = parser.parse_args(argv)
    if args.single and args.vs:
        parser.error("--vs cannot be used with --single")
    if args.compare and not args.vs:
        parser.error("--vs is required when using --compare")
    payload = build_payload(args)
    render_html(args.template, payload, args.out)
    return 0


if __name__ == "__main__":
    sys.exit(main())
