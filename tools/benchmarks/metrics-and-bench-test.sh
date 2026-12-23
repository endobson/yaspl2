#!/usr/bin/env bash
set -euo pipefail

AGG="tools/aggregate-pipeline-metrics.py"
CMP="scripts/compare-metrics.py"
RUN_BENCH="scripts/run-benchmarks.py"
BENCH_BIN="tools/benchmarks/benchmark-main"
TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT

cat > "$TMPDIR/m1.pipeline.json" <<'EOF'
{
  "schema_version": 1,
  "module_name": "(alpha)",
  "source_path": "alpha.yaspl",
  "source": "unused",
  "module_metrics": {
    "num_functions": 1, "num_constants": 2,
    "il_unopt": {"expr_nodes": 10, "make_variants": 1, "create_closures": 1, "direct_calls": 1, "closure_calls": 1, "join_points": 0},
    "il_opt": {"expr_nodes": 8, "make_variants": 1, "create_closures": 0, "direct_calls": 2, "closure_calls": 0, "join_points": 0},
    "x86_64": {"reg_unopt_blocks": 3, "reg_unopt_insts": 9, "reg_opt_blocks": 2, "reg_opt_insts": 6, "lowered_orig_insts": 10, "lowered_spilled_insts": 12, "spill_loads": 1, "spill_stores": 1, "frame_slots": 1, "assigned_insts": 9, "asm_insts": 10, "asm_movs": 4, "text_bytes": 64, "rodata_bytes": 16},
    "wasm": {"insts": 12, "locals": 2, "code_bytes": 40}
  },
  "constants": {"il_unopt": "", "il_opt": ""},
  "functions": [
    {
      "name": "yalpha_f", "display_name": "(alpha):f",
      "metrics": {
        "il_unopt": {"expr_nodes": 10, "make_variants": 1, "create_closures": 1, "direct_calls": 1, "closure_calls": 1, "join_points": 0},
        "il_opt": {"expr_nodes": 8, "make_variants": 1, "create_closures": 0, "direct_calls": 2, "closure_calls": 0, "join_points": 0},
        "x86_64": {"reg_unopt_blocks": 3, "reg_unopt_insts": 9, "reg_opt_blocks": 2, "reg_opt_insts": 6, "lowered_orig_insts": 10, "lowered_spilled_insts": 12, "spill_loads": 1, "spill_stores": 1, "frame_slots": 1, "assigned_insts": 9, "asm_insts": 10, "asm_movs": 4, "text_bytes": 64},
        "wasm": {"insts": 12, "locals": 2, "code_bytes": 40}
      },
      "stages": {"x86_64_asm": "huge text stripped"},
      "cfg": {"reg_opt": {"entry": 0, "blocks": []}}
    }
  ]
}
EOF

sed -e 's/"text_bytes": 64/"text_bytes": 48/g' \
    -e 's/"code_bytes": 40/"code_bytes": 32/g' \
    -e 's/"spill_loads": 1/"spill_loads": 0/g' \
    "$TMPDIR/m1.pipeline.json" > "$TMPDIR/m2.pipeline.json"

cat > "$TMPDIR/m_extra.pipeline.json" <<'EOF'
{
  "schema_version": 1,
  "module_name": "(beta)",
  "source_path": "beta.yaspl",
  "source": "",
  "module_metrics": {
    "num_functions": 1, "num_constants": 0,
    "il_unopt": {"expr_nodes": 5, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "il_opt": {"expr_nodes": 4, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 2, "reg_opt_blocks": 1, "reg_opt_insts": 2, "lowered_orig_insts": 2, "lowered_spilled_insts": 2, "spill_loads": 2, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 2, "asm_insts": 2, "asm_movs": 1, "text_bytes": 16, "rodata_bytes": 0},
    "wasm": {"insts": 3, "locals": 0, "code_bytes": 10}
  },
  "constants": {"il_unopt": "", "il_opt": ""},
  "functions": [
    {
      "name": "ybeta_spill", "display_name": "(beta):spill",
      "metrics": {
        "il_unopt": {"expr_nodes": 5, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "il_opt": {"expr_nodes": 4, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 2, "reg_opt_blocks": 1, "reg_opt_insts": 2, "lowered_orig_insts": 2, "lowered_spilled_insts": 2, "spill_loads": 2, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 2, "asm_insts": 2, "asm_movs": 1, "text_bytes": 16},
        "wasm": {"insts": 3, "locals": 0, "code_bytes": 10}
      }
    }
  ]
}
EOF

sed -e 's/"spill_loads": 2/"spill_loads": 0/g' "$TMPDIR/m_extra.pipeline.json" > "$TMPDIR/m_extra_after.pipeline.json"
cat > "$TMPDIR/m_added.pipeline.json" <<'EOF'
{
  "schema_version": 1,
  "module_name": "(gamma)",
  "source_path": "gamma.yaspl",
  "source": "",
  "module_metrics": {
    "num_functions": 1, "num_constants": 0,
    "il_unopt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
    "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 1, "asm_movs": 0, "text_bytes": 4, "rodata_bytes": 0},
    "wasm": {"insts": 1, "locals": 0, "code_bytes": 2}
  },
  "constants": {"il_unopt": "", "il_opt": ""},
  "functions": [
    {
      "name": "ygamma_g", "display_name": "(gamma):g",
      "metrics": {
        "il_unopt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "il_opt": {"expr_nodes": 1, "make_variants": 0, "create_closures": 0, "direct_calls": 0, "closure_calls": 0, "join_points": 0},
        "x86_64": {"reg_unopt_blocks": 1, "reg_unopt_insts": 1, "reg_opt_blocks": 1, "reg_opt_insts": 1, "lowered_orig_insts": 1, "lowered_spilled_insts": 1, "spill_loads": 0, "spill_stores": 0, "frame_slots": 0, "assigned_insts": 1, "asm_insts": 1, "asm_movs": 0, "text_bytes": 4},
        "wasm": {"insts": 1, "locals": 0, "code_bytes": 2}
      }
    }
  ]
}
EOF

# Duplicate input should deduplicate cleanly; multi-module sums should match.
python3 "$AGG" --out "$TMPDIR/before.metrics.json" \
  "$TMPDIR/m1.pipeline.json" "$TMPDIR/m1.pipeline.json" "$TMPDIR/m_extra.pipeline.json"
python3 "$AGG" --out "$TMPDIR/after.metrics.json" \
  "$TMPDIR/m2.pipeline.json" "$TMPDIR/m_extra_after.pipeline.json" "$TMPDIR/m_added.pipeline.json"
python3 "$AGG" --out "$TMPDIR/empty.metrics.json"

python3 - "$TMPDIR/before.metrics.json" "$TMPDIR/empty.metrics.json" <<'PY'
import json, sys
from pathlib import Path
d = json.loads(Path(sys.argv[1]).read_text())
assert "stages" not in d["modules"][0]["functions"][0]
assert "source" not in d["modules"][0]
assert d["num_modules"] == 2
assert d["totals"]["x86_64"]["text_bytes"] == 80
empty = json.loads(Path(sys.argv[2]).read_text())
assert empty["num_modules"] == 0 and empty["totals"] == {}
PY

python3 "$CMP" summarize "$TMPDIR/before.metrics.json" | grep -q "x86_64.text_bytes | 80"
python3 "$CMP" diff "$TMPDIR/before.metrics.json" "$TMPDIR/after.metrics.json" --top 5 --format markdown | grep -q " -12 "
python3 "$CMP" diff "$TMPDIR/before.metrics.json" "$TMPDIR/after.metrics.json" --top 5 --format json > "$TMPDIR/diff.json"
python3 "$CMP" diff "$TMPDIR/before.metrics.json" "$TMPDIR/after.metrics.json" --top 0 --format json > "$TMPDIR/diff0.json"
python3 "$CMP" diff "$TMPDIR/empty.metrics.json" "$TMPDIR/after.metrics.json" --top 5 --format markdown | grep -q "n/a"
python3 - "$TMPDIR/diff.json" "$TMPDIR/diff0.json" <<'PY'
import json, sys
from pathlib import Path
d = json.loads(Path(sys.argv[1]).read_text())
assert any(r["metric"] == "x86_64.text_bytes" and r["delta"] == -12 for r in d["summary"])
assert any(r["metric"] == "num_functions" and r["delta"] == 1 for r in d["summary"])
by_name = {r["display_name"]: r for r in d["top_movers"]}
assert by_name["(alpha):f"]["d_text_bytes"] == -16
assert by_name["(alpha):f"]["status"] == "changed"
assert by_name["(beta):spill"]["d_spills"] == -2 and by_name["(beta):spill"]["score"] == 2
assert by_name["(gamma):g"]["status"] == "added"
d0 = json.loads(Path(sys.argv[2]).read_text())
assert d0["top_movers"] == []
PY

# Invalid CLI arguments and malformed JSON must fail cleanly (exit non-zero).
echo "{bad json" > "$TMPDIR/bad.json"
if python3 "$CMP" diff "$TMPDIR/before.metrics.json" "$TMPDIR/after.metrics.json" --top -1 2>/dev/null; then
  echo "ERROR: expected negative --top to fail" >&2; exit 1
fi
if python3 "$CMP" summarize "$TMPDIR/bad.json" 2>/dev/null; then
  echo "ERROR: expected malformed JSON summarize to fail" >&2; exit 1
fi
if python3 "$RUN_BENCH" --native-bin "$BENCH_BIN" --runs 0 2>/dev/null; then
  echo "ERROR: expected --runs 0 to fail" >&2; exit 1
fi
if python3 "$RUN_BENCH" --compare "$TMPDIR/bad.json" "$TMPDIR/bad.json" 2>/dev/null; then
  echo "ERROR: expected malformed JSON compare to fail" >&2; exit 1
fi

python3 "$RUN_BENCH" --native-bin "$BENCH_BIN" --iters 1 --runs 2 --out "$TMPDIR/b1.json" >/dev/null
python3 "$RUN_BENCH" --native-bin "$BENCH_BIN" --workloads dict-ops list-sort --iters 1 --runs 1 --out "$TMPDIR/b2.json" >/dev/null
python3 - "$TMPDIR/b2.json" "$TMPDIR/b3.json" <<'PY'
import json, sys
from pathlib import Path
d = json.loads(Path(sys.argv[1]).read_text())
d["native"]["dict-ops"]["checksum"] += 1
Path(sys.argv[2]).write_text(json.dumps(d))
PY
CMP_OUT="$(python3 "$RUN_BENCH" --compare "$TMPDIR/b1.json" "$TMPDIR/b3.json")"
echo "$CMP_OUT" | grep -q "dict-ops"
echo "$CMP_OUT" | grep -q "CHECKSUM MISMATCH"
echo "$CMP_OUT" | grep -q "removed"
echo "metrics-and-bench-test passed"
