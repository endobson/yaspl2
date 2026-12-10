def _runfiles_path(workspace, f):
  if f.short_path.startswith("../"):
    return f.short_path[3:]
  return "{}/{}".format(workspace, f.short_path)

def _wasm_transition_impl(settings, attr):
  return {"//command_line_option:platforms": [str(Label("//constraints/platforms:wasm32_wasi"))]}

_wasm_transition = transition(
  implementation = _wasm_transition_impl,
  inputs = [],
  outputs = ["//command_line_option:platforms"],
)

def _yaspl_wasm_artifact_impl(ctx):
  binary_target = ctx.attr.binary[0]
  wasm_files = binary_target[OutputGroupInfo].wasm.to_list()
  if len(wasm_files) != 1:
    fail("Expected exactly 1 wasm output file, got %d" % len(wasm_files))
  src_wasm = wasm_files[0]
  out = ctx.actions.declare_file(ctx.attr.name + ".wasm")
  ctx.actions.symlink(output = out, target_file = src_wasm)
  return [
    DefaultInfo(
      files = depset([out]),
      runfiles = ctx.runfiles(files = [out]),
    ),
  ]

yaspl_wasm_artifact = rule(
  implementation = _yaspl_wasm_artifact_impl,
  attrs = {
    "binary": attr.label(
      mandatory = True,
      cfg = _wasm_transition,
    ),
  },
)

def _node_sh_test_impl(ctx):
  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  node_files = list(node_info.tool_files)

  ctx.actions.write(
    output = ctx.outputs.executable,
    is_executable = True,
    content = """#!/usr/bin/env bash
set -euo pipefail
RUNFILES="${{TEST_SRCDIR:-$0.runfiles}}"
WORKSPACE="${{TEST_WORKSPACE:-_main}}"
export NODE_BIN="${{RUNFILES}}/{node_path}"
exec bash "${{RUNFILES}}/${{WORKSPACE}}/{script_path}" "$@"
""".format(
      node_path = _runfiles_path("${WORKSPACE}", node_info.node),
      script_path = ctx.file.script.short_path,
    ),
  )

  runfiles = ctx.runfiles(
    files = [ctx.file.script] + node_files,
    transitive_files = depset(transitive = [d.files for d in ctx.attr.data]),
  )
  runfiles = runfiles.merge_all([d[DefaultInfo].default_runfiles for d in ctx.attr.data])

  return [
    DefaultInfo(
      executable = ctx.outputs.executable,
      runfiles = runfiles,
    ),
  ]

node_sh_test = rule(
  implementation = _node_sh_test_impl,
  executable = True,
  test = True,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "script": attr.label(
      allow_single_file = [".sh"],
      mandatory = True,
    ),
    "data": attr.label_list(allow_files = True),
  },
)
