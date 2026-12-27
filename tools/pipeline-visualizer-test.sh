#!/usr/bin/env bash
set -euo pipefail

RENDERER="tools/render-pipeline-html.py"
TEMPLATE="tools/pipeline-viewer-template.html"
PIPELINE_DUMP="tools/pipeline-dump"
TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT

cat > "$TMPDIR/tricky.pipeline.json" <<'EOF'
{
  "schema_version": 1,
  "module_name": "(tricky-mod)",
  "source_path": "tricky.yaspl",
  "source": ";; </script><!-- tricky \u2028 line\u2029",
  "module_metrics": {
    "num_functions": 1,
    "num_constants": 0,
    "il_unopt": {"expr_nodes": 2, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 2, "asm_movs": 1, "text_bytes": 10, "rodata_bytes": 0},
    "wasm": {"insts": 2, "locals": 0, "code_bytes": 5}
  },
  "constants": {"il_unopt": "", "il_opt": ""},
  "functions": [
    {
      "name": "ytricky_f",
      "display_name": "(tricky-mod):f",
      "metrics": {
        "il_unopt": {"expr_nodes": 2, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 2, "asm_movs": 1, "text_bytes": 10},
        "wasm": {"insts": 2, "locals": 0, "code_bytes": 5}
      },
      "stages": {
        "il_unopt": "1",
        "il_opt": "1",
        "reg_unopt": "block 0",
        "reg_opt": "block 0",
        "lowered_orig": "ret",
        "lowered_spilled": "ret",
        "color_trace": "",
        "assignments": "",
        "assigned_opt": "ret",
        "x86_64_asm": "movq $1, %rax\nret",
        "wasm_wat": "(func $ytricky_f\n  i64.const 1\n)"
      },
      "cfg": {"reg_opt": {"entry": 0, "blocks": [{"id": 0, "label": "block: 0", "text": "return 1\n", "succs": []}]}}
    }
  ]
}
EOF

python3 "$RENDERER" --single "$TMPDIR/tricky.pipeline.json" --template "$TEMPLATE" --out "$TMPDIR/single.html" --label-a "v1"

cat > "$TMPDIR/tricky-b.pipeline.json" <<'EOF'
{
  "schema_version": 1,
  "module_name": "(tricky-mod)",
  "source_path": "tricky.yaspl",
  "source": ";; optimized",
  "module_metrics": {
    "num_functions": 1,
    "num_constants": 0,
    "il_unopt": {"expr_nodes": 2, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 1, "asm_movs": 0, "text_bytes": 6, "rodata_bytes": 0},
    "wasm": {"insts": 1, "locals": 0, "code_bytes": 3}
  },
  "constants": {"il_unopt": "", "il_opt": ""},
  "functions": [
    {
      "name": "ytricky_f",
      "display_name": "(tricky-mod):f",
      "metrics": {
        "il_unopt": {"expr_nodes": 2, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 1, "asm_movs": 0, "text_bytes": 6},
        "wasm": {"insts": 1, "locals": 0, "code_bytes": 3}
      },
      "stages": {
        "il_unopt": "1",
        "il_opt": "1",
        "reg_unopt": "block 0",
        "reg_opt": "block 0",
        "lowered_orig": "ret",
        "lowered_spilled": "ret",
        "color_trace": "",
        "assignments": "",
        "assigned_opt": "ret",
        "x86_64_asm": "ret",
        "wasm_wat": "(func $ytricky_f\n  i64.const 1\n)"
      },
      "cfg": {"reg_opt": {"entry": 0, "blocks": [{"id": 0, "label": "block: 0", "text": "return 1\n", "succs": []}]}}
    }
  ]
}
EOF

python3 "$RENDERER" --compare "$TMPDIR/tricky.pipeline.json" --vs "$TMPDIR/tricky-b.pipeline.json" \
  --label-a "base" --label-b "opt" --template "$TEMPLATE" --out "$TMPDIR/compare.html"

python3 - "$TMPDIR/single.html" "$TMPDIR/compare.html" "$TMPDIR" <<'PY'
import json, re, sys
from pathlib import Path

for idx, html_path in enumerate((sys.argv[1], sys.argv[2])):
    html = Path(html_path).read_text(encoding="utf-8")
    m = re.search(r'<script id="pipeline-data" type="application/json">(.*?)</script>', html, re.S)
    assert m, f"Missing embedded JSON script in {html_path}"
    raw = m.group(1)
    assert "</script>" not in raw
    assert "<!--" not in raw
    assert "\u2028" not in raw and "\u2029" not in raw
    parsed = json.loads(raw)
    if idx == 0:
        assert parsed["mode"] == "single"
        assert "</script><!-- tricky \u2028 line\u2029" in parsed["modules"][0]["a"]["source"]
    else:
        assert parsed["mode"] == "compare"
        assert parsed["label_a"] == "base" and parsed["label_b"] == "opt"
        assert parsed["modules"][0]["a"]["module_metrics"]["x86_64"]["text_bytes"] == 10
        assert parsed["modules"][0]["b"]["module_metrics"]["x86_64"]["text_bytes"] == 6
    scripts = re.findall(r'<script(?:\s[^>]*)?>(.*?)</script>', html, re.S)
    js_scripts = [s for s in scripts if s.strip() != raw.strip()]
    assert len(js_scripts) == 1, f"Expected 1 JS script block, got {len(js_scripts)}"
    Path(sys.argv[3], f"check_{idx}.js").write_text(js_scripts[0], encoding="utf-8")
PY

if command -v node >/dev/null 2>&1; then
  node --check "$TMPDIR/check_0.js"
  node --check "$TMPDIR/check_1.js"
  node - "$TMPDIR/check_0.js" <<'JS'
const fs = require("fs");
const vm = require("vm");
const assert = require("assert");

const src = fs.readFileSync(process.argv[2], "utf8");
function extractFn(name) {
  const m = src.match(new RegExp(`function ${name}\\([^)]*\\)\\s*\\{[\\s\\S]*?\\n  \\}`));
  assert(m, `Could not extract ${name}`);
  return m[0];
}
const ctx = {
  state: { cfgZoom: 1.0, selectedBlock: null },
  console,
};
vm.createContext(ctx);
vm.runInContext(
  [
    extractFn("esc"),
    extractFn("num"),
    extractFn("splitLines"),
    extractFn("lineDiff"),
    extractFn("truncateCodePoints"),
    extractFn("renderCfgSvg"),
  ].join("\n"),
  ctx
);

assert.strictEqual(
  ctx.esc('<img src="x" onerror=\'a&b\'>'),
  "&lt;img src=&quot;x&quot; onerror=&#39;a&amp;b&#39;&gt;"
);
assert.strictEqual(ctx.num("42"), 42);
assert.strictEqual(ctx.num("<img onerror=1>"), 0);
assert.strictEqual(ctx.num(NaN), 0);

// Trailing newline must not introduce a phantom empty line.
const diffSimple = ctx.lineDiff("a\nb\n", "a\nc\n");
assert.strictEqual(diffSimple.length, 3);
assert.strictEqual(diffSimple[0].t, "eq");
assert.strictEqual(diffSimple[1].t, "del");
assert.strictEqual(diffSimple[2].t, "add");

// Post-trim threshold: 700-line inputs with 1-line middle edit must still produce exact LCS diff.
const head = Array.from({ length: 350 }, (_, i) => `h${i}`);
const tail = Array.from({ length: 350 }, (_, i) => `t${i}`);
const bigA = [...head, "OLD", ...tail].join("\n") + "\n";
const bigB = [...head, "NEW", ...tail].join("\n") + "\n";
const diffBig = ctx.lineDiff(bigA, bigB);
assert.strictEqual(diffBig.filter((r) => r.t === "eq").length, 700);
assert.strictEqual(diffBig.filter((r) => r.t === "del").length, 1);
assert.strictEqual(diffBig.filter((r) => r.t === "add").length, 1);

// CFG SVG: distinct markers, escaped data-bid, and extra right margin for self-loops.
const svgA = ctx.renderCfgSvg(
  { entry: '0"x', blocks: [{ id: '0"x', label: "b0", text: "x".repeat(50) + "\n", succs: ['0"x'] }] },
  "t",
  "a"
);
const svgB = ctx.renderCfgSvg(
  { entry: 0, blocks: [{ id: 0, label: "b0", text: "ret\n", succs: [0] }] },
  "t",
  "b"
);
assert(svgA.includes('id="arrow-a"') && svgA.includes("url(#arrow-a)"));
assert(svgB.includes('id="arrow-b"') && svgB.includes("url(#arrow-b)"));
assert(svgA.includes('data-bid="0&quot;x"'));
assert(svgA.includes("<title>") && svgA.includes("\u2026"));
const vb = svgA.match(/viewBox="0 0 (\d+) (\d+)"/);
assert(vb && Number(vb[1]) >= 28 + 290 + 60, `Expected right margin >= 60 for self-loop, got ${vb && vb[1]}`);
JS
fi

# Verify renderer rejects --single with --vs, skips auxiliary JSONs, and rejects duplicates.
if python3 "$RENDERER" --single "$TMPDIR/tricky.pipeline.json" --vs "$TMPDIR/tricky-b.pipeline.json" \
  --template "$TEMPLATE" --out "$TMPDIR/bad.html" 2>/dev/null; then
  echo "ERROR: expected --single with --vs to fail" >&2
  exit 1
fi
mkdir -p "$TMPDIR/dir_a" "$TMPDIR/dir_b"
cp "$TMPDIR/tricky.pipeline.json" "$TMPDIR/dir_a/tricky.pipeline.json"
echo '{"module_name":"(skip)","functions":[]}' > "$TMPDIR/dir_a/skip.metrics.pipeline.json"
echo '{"module_name":"(skip2)","functions":[]}' > "$TMPDIR/dir_a/skip.html.pipeline.json"
cp "$TMPDIR/tricky-b.pipeline.json" "$TMPDIR/dir_b/tricky.pipeline.json"
python3 "$RENDERER" --compare "$TMPDIR/dir_a" --vs "$TMPDIR/dir_b" \
  --template "$TEMPLATE" --out "$TMPDIR/dir_cmp.html"
python3 - "$TMPDIR/dir_cmp.html" <<'PY'
import json, re, sys
from pathlib import Path
html = Path(sys.argv[1]).read_text(encoding="utf-8")
raw = re.search(r'<script id="pipeline-data" type="application/json">(.*?)</script>', html, re.S).group(1)
parsed = json.loads(raw)
names = [m["module_name"] for m in parsed["modules"]]
assert names == ["(tricky-mod)"], f"Expected auxiliary JSONs skipped, got {names}"
PY
cp "$TMPDIR/tricky.pipeline.json" "$TMPDIR/dir_a/dup.pipeline.json"
if python3 "$RENDERER" --compare "$TMPDIR/dir_a" --vs "$TMPDIR/dir_b" \
  --template "$TEMPLATE" --out "$TMPDIR/dup.html" 2>/dev/null; then
  echo "ERROR: expected duplicate module_name to fail" >&2
  exit 1
fi

# End-to-end check on real pipeline-dump output.
cat > "$TMPDIR/mini.yaspl" <<'EOF'
#:module (mini)
#:import { (prim) }
(export (#:values id))
(types)
(define (id [x : Int]) : Int x)
EOF
"$PIPELINE_DUMP" "$TMPDIR/mini.pipeline.json" "$TMPDIR/mini.yaspl"
python3 "$RENDERER" --single "$TMPDIR/mini.pipeline.json" --template "$TEMPLATE" --out "$TMPDIR/mini.html"
python3 - "$TMPDIR/mini.html" <<'PY'
import json, re, sys
from pathlib import Path
html = Path(sys.argv[1]).read_text(encoding="utf-8")
raw = re.search(r'<script id="pipeline-data" type="application/json">(.*?)</script>', html, re.S).group(1)
parsed = json.loads(raw)
assert parsed["mode"] == "single"
mod = parsed["modules"][0]["a"]
assert mod["module_name"] == "(mini)"
assert len(mod["functions"]) >= 1
PY
echo "pipeline-visualizer-test passed"
