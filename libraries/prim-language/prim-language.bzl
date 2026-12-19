load("//libraries:yaspl.bzl", "collect_data_runfiles", "package_wasm_binary")

def _sh_quote(s):
  return "'" + s.replace("'", "'\"'\"'") + "'"

_bootstrap_linker = attr.label(
  default=Label("//prebuilt:linker"),
  executable=True,
  allow_files=True,
  cfg="exec",
)

def _bin_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Must have exactly one source file.", "srcs")
  src_file = ctx.files.srcs[0]

  output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/prim-language:prim_language_toolchain"]

  compile_args = ctx.actions.args()
  compile_args.add(toolchain.platform)
  compile_args.add(src_file)
  compile_args.add(output_object)

  ctx.actions.run(
    inputs = ctx.files.srcs,
    outputs = [output_object],
    mnemonic = "PrimCompile",
    executable = ctx.executable._compiler,
    arguments = [compile_args],
  )

  is_wasm = toolchain.backend == "wasm"
  linked_output = ctx.actions.declare_file("%s.wasm" % ctx.attr.name) if is_wasm else ctx.outputs.executable

  input_objects = depset(
    direct = [output_object],
    transitive = [d[DefaultInfo].files for d in ctx.attr.deps],
  )
  link_args = ctx.actions.args()
  link_args.add(toolchain.platform)
  link_args.add(linked_output)
  link_args.add_all(input_objects)

  ctx.actions.run(
    inputs = input_objects,
    outputs = [linked_output],
    mnemonic = "PrimLink",
    executable = toolchain.linker,
    arguments = [link_args],
  )

  if is_wasm:
    return package_wasm_binary(ctx, toolchain, linked_output, ctx.attr.data)

  return [
    DefaultInfo(
      executable = ctx.outputs.executable,
      files = depset([ctx.outputs.executable]),
      runfiles = collect_data_runfiles(ctx, ctx.attr.data),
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
    "deps": attr.label_list(
      allow_files=[".o"],
    ),
    "data": attr.label_list(
      allow_files=True,
    ),
    "_compiler": attr.label(
      default=Label("//libraries/prim-language:prim-language-compiler"),
      executable=True,
      cfg="exec",
    ),
  }
)

def _lib_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Must have exactly one source file.", "srcs")
  src_file = ctx.files.srcs[0]

  output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/prim-language:prim_language_toolchain"]

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(src_file)
  args.add(output_object)

  ctx.actions.run(
    inputs = ctx.files.srcs,
    outputs = [output_object],
    mnemonic = "PrimCompile",
    executable = ctx.executable._compiler,
    arguments = [args],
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
      allow_empty=False,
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
      '  printf \'Expected output (%s bytes): "\' "$(wc -c < "$EXP_OUT" | tr -d \' \')"\n' +
      '  cat "$EXP_OUT"\n' +
      '  printf \'"\\n\'\n' +
      '  printf \'Got output (%s bytes): "\' "$(wc -c < "$TMP_OUT" | tr -d \' \')"\n' +
      '  cat "$TMP_OUT"\n' +
      '  printf \'"\\n\'\n' +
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
      linker = ctx.attr.linker[DefaultInfo].files_to_run,
    ),
  ]

prim_language_toolchain = rule(
  implementation = _prim_language_toolchain_impl,
  attrs = {
    'platform': attr.string(),
    'linker': _bootstrap_linker,
  }
)

def _prim_language_wasm_toolchain_impl(ctx):
  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  return [
    platform_common.ToolchainInfo(
      backend = "wasm",
      platform = "wasm",
      linker = ctx.attr.linker[DefaultInfo].files_to_run,
      wasm_runner = ctx.file.wasm_runner,
      node = node_info.node,
      node_files = list(node_info.tool_files),
    ),
  ]

prim_language_wasm_toolchain = rule(
  implementation = _prim_language_wasm_toolchain_impl,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "linker": _bootstrap_linker,
    "wasm_runner": attr.label(
      default = Label("//libraries/yaspl:wasi-runner.mjs"),
      allow_single_file = True,
    ),
  },
)
