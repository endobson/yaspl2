def _runfiles_path(workspace, f):
  if f.short_path.startswith("../"):
    return f.short_path[3:]
  return "{}/{}".format(workspace, f.short_path)

def _sh_quote(s):
  return "'" + s.replace("'", "'\"'\"'") + "'"

def _bin_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Must have exactly one source file.", "srcs")

  output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/prim-language:prim_language_toolchain"]

  ctx.actions.run(
    inputs = ctx.files.srcs,
    outputs = [output_object],
    executable = ctx.executable._compiler,
    arguments = [
      toolchain.platform,
      ctx.files.srcs[0].path,
      output_object.path,
    ]
  )

  is_wasm = toolchain.backend == "wasm"
  linked_output = ctx.actions.declare_file("%s.wasm" % ctx.attr.name) if is_wasm else ctx.outputs.executable

  ctx.actions.run(
    inputs = [output_object],
    outputs = [linked_output],
    executable = ctx.executable._linker,
    arguments = [
      toolchain.platform,
      linked_output.path,
      output_object.path,
    ]
  )

  if is_wasm:
    ctx.actions.write(
      output = ctx.outputs.executable,
      is_executable = True,
      content = """#!/usr/bin/env bash
set -euo pipefail
if [[ -n "${{RUNFILES_DIR:-}}" ]]; then
  RUNFILES="${{RUNFILES_DIR}}"
elif [[ -n "${{TEST_SRCDIR:-}}" ]]; then
  RUNFILES="${{TEST_SRCDIR}}"
elif [[ -d "$0.runfiles" ]]; then
  RUNFILES="$0.runfiles"
else
  echo "Unable to locate runfiles directory" >&2
  exit 1
fi
WORKSPACE="${{TEST_WORKSPACE:-_main}}"
NODE_BIN="${{RUNFILES}}/{node_path}"
RUNNER="${{RUNFILES}}/{runner_path}"
WASM_FILE="${{RUNFILES}}/{wasm_path}"
exec "$NODE_BIN" --disable-warning=ExperimentalWarning "$RUNNER" "$WASM_FILE" "$@"
""".format(
        node_path = _runfiles_path("${WORKSPACE}", toolchain.node),
        runner_path = _runfiles_path("${WORKSPACE}", toolchain.wasm_runner),
        wasm_path = _runfiles_path("${WORKSPACE}", linked_output),
      ),
    )

    return [
      DefaultInfo(
        executable = ctx.outputs.executable,
        files = depset([ctx.outputs.executable]),
        runfiles = ctx.runfiles(
          files = [linked_output, toolchain.wasm_runner] + toolchain.node_files,
        ),
      ),
      OutputGroupInfo(
        wasm = depset([linked_output]),
      ),
    ]

  return [
    DefaultInfo(
      executable = ctx.outputs.executable,
      files = depset([ctx.outputs.executable]),
    ),
  ]

prim_binary = rule(
  implementation = _bin_impl,
  executable = True,
  toolchains = ["//libraries/prim-language:prim_language_toolchain"],
  attrs = {
    "srcs": attr.label_list(
      allow_files=[".prim"],
      mandatory=True,
      allow_empty=False,
    ),
    "_compiler": attr.label(
      default=Label("//libraries/prim-language:prim-language-compiler"),
      executable=True,
      cfg="exec",
    ),
    "_linker": attr.label(
      default=Label("//libraries:linker"),
      executable=True,
      cfg="exec",
    ),
  }
)

def _lib_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Must have exactly one source file.", "srcs")

  output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/prim-language:prim_language_toolchain"]

  ctx.actions.run(
    inputs = ctx.files.srcs,
    outputs = [output_object],
    executable = ctx.executable._compiler,
    arguments = [
      toolchain.platform,
      ctx.files.srcs[0].path,
      output_object.path,
    ]
  )

  return [
    DefaultInfo(
      files = depset([output_object])
    ),
  ]

prim_library = rule(
  implementation = _lib_impl,
  toolchains = ["//libraries/prim-language:prim_language_toolchain"],
  attrs = {
    "srcs": attr.label_list(
      allow_files=[".prim"],
      mandatory=True,
      allow_empty=True
    ),
    "_compiler": attr.label(
      default=Label("//prebuilt:prim_language_library_compiler"),
      executable=True,
      allow_files=True,
      cfg="exec",
    ),
  }
)


def _binary_test_impl(ctx):
  cmd = " ".join(
    [_sh_quote("./" + ctx.executable.binary.short_path)] +
    [_sh_quote(arg) for arg in ctx.attr.binary_args]
  )
  ctx.actions.write(
    output = ctx.outputs.executable,
    content =
      "#!/bin/sh\n" +
      'TMP_OUT="${TEST_TMPDIR:-/tmp}/binary_test_stdout.$$"\n' +
      'EXP_OUT="${TEST_TMPDIR:-/tmp}/binary_test_expected.$$"\n' +
      'trap \'rm -f "$TMP_OUT" "$EXP_OUT"\' EXIT\n' +
      cmd + ' > "$TMP_OUT"\n' +
      "EXIT_CODE=$?\n" +
      "EXPECTED_OUTPUT=" + _sh_quote(ctx.attr.output) + "\n" +
      'printf \'%s\' "$EXPECTED_OUTPUT" > "$EXP_OUT"\n' +
      "PASSED=0\n" +
      'if [ "$EXIT_CODE" -ne "' + str(ctx.attr.exit_code) + '" ]\n' +
      "then\n" +
      '  echo "Expected exit code: ' + str(ctx.attr.exit_code) + '"\n' +
      '  echo "Got exit code: $EXIT_CODE"\n' +
      "  PASSED=1\n" +
      "fi\n" +
      'if ! cmp -s "$TMP_OUT" "$EXP_OUT"\n' +
      "then\n" +
      '  printf \'Expected output: "%s"\\n\' "$EXPECTED_OUTPUT"\n' +
      '  printf \'Got output: "%s"\\n\' "$(cat "$TMP_OUT")"\n' +
      "  PASSED=1\n" +
      "fi\n" +
      "exit $PASSED\n",
    is_executable = True)

  return [DefaultInfo(
    runfiles = ctx.runfiles(files = [ctx.executable.binary]).merge(
      ctx.attr.binary[DefaultInfo].default_runfiles,
    ),
  )]


binary_test = rule(
  implementation = _binary_test_impl,
  test = True,
  attrs = {
    "binary": attr.label(
       allow_files = True,
       executable = True,
       cfg = "target",
    ),
    "binary_args": attr.string_list(),
    "exit_code": attr.int(),
    "output": attr.string(default = "")
  }
)

def _prim_language_toolchain_impl(ctx):
  return [
    platform_common.ToolchainInfo(
      backend = "x86_64",
      platform = ctx.attr.platform,
    ),
  ]

prim_language_toolchain = rule(
  implementation = _prim_language_toolchain_impl,
  attrs = {
    'platform': attr.string(),
  }
)

def _prim_language_wasm_toolchain_impl(ctx):
  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  return [
    platform_common.ToolchainInfo(
      backend = "wasm",
      platform = "wasm",
      wasm_runner = ctx.file.wasm_runner,
      node = node_info.node,
      node_files = list(node_info.tool_files),
    ),
  ]

prim_language_wasm_toolchain = rule(
  implementation = _prim_language_wasm_toolchain_impl,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "wasm_runner": attr.label(
      default = Label("//libraries/yaspl:wasi-runner.mjs"),
      allow_single_file = True,
    ),
  },
)
