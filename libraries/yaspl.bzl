yaspl_provider = provider(fields = ["source_file", "module_name_file", "input_signatures",
                                    "signature", "transitive_objects", "transitive_sources"])
yaspl_src_provider = provider(fields = ["files"])

def _lib_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Only one source is supported", "srcs")
  src_file = ctx.files.srcs[0]

  output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)
  output_signature = ctx.actions.declare_file("%s.sig" % ctx.attr.name)
  output_module_name = ctx.actions.declare_file("%s.module_name" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]
  input_signatures = [dep[yaspl_provider].signature for dep in ctx.attr.deps]

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(output_object)
  args.add(output_signature)
  args.add(src_file)
  args.add_all(input_signatures)

  ctx.actions.run(
    inputs = input_signatures + ctx.files.srcs,
    outputs = [output_object, output_signature],
    mnemonic = "YasplCompile",
    executable = ctx.executable._library_compiler,
    arguments = [args],
  )

  ctx.actions.run_shell(
    inputs = ctx.files.srcs,
    outputs = [output_module_name],
    command = 'echo "$(head -n 1 %s | sed -e "s/#:module //")" > %s'
       % (src_file.path, output_module_name.path),
  )

  return [
    yaspl_provider(
      source_file = src_file,
      module_name_file = output_module_name,
      signature = output_signature,
      input_signatures = input_signatures,
      transitive_objects = depset(
        direct = [output_object],
        transitive = [dep[yaspl_provider].transitive_objects for dep in ctx.attr.deps]
      ),
      transitive_sources = depset(
        direct = [src_file],
        transitive = [
          dep[yaspl_provider].transitive_sources
          for dep in ctx.attr.deps
          if hasattr(dep[yaspl_provider], "transitive_sources")
        ],
        order = "postorder",
      ),
    ),
    DefaultInfo(
      files = depset([output_object])
    ),
  ]

def _src_impl(ctx):
  output_list = ctx.outputs.list

  transitive_srcs = depset(
    direct = ctx.files.srcs,
    transitive = [dep[yaspl_src_provider].files for dep in ctx.attr.deps],
  )
  args = ctx.actions.args()
  args.add_all(transitive_srcs)

  ctx.actions.run_shell(
    outputs = [output_list],
    command = 'printf "%%s\n" "$@" > %s' % output_list.path,
    arguments = [args],
  )

  return [
    DefaultInfo(
      files = depset(direct = [output_list], transitive = [transitive_srcs]),
      runfiles = ctx.runfiles(
        files = [output_list],
        transitive_files = transitive_srcs,
      ),
    ),
    yaspl_src_provider(files = transitive_srcs),
  ]

def _bin_impl(ctx):
  if (len(ctx.attr.deps) != 1):
    fail("Only one dep is supported", "deps")
  dep = ctx.attr.deps[0]

  output_main_stub = ctx.actions.declare_file("%s_main.o" % ctx.attr.name)

  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(output_main_stub)
  args.add(dep[yaspl_provider].signature)

  ctx.actions.run(
    inputs = [dep[yaspl_provider].signature],
    tools = [ctx.executable._main_stub],
    outputs = [output_main_stub],
    mnemonic = "YasplGenerateMain",
    executable = ctx.executable._main_stub,
    arguments = [args],
  )

  input_objects = depset(
    direct = [output_main_stub],
    transitive = [ctx.attr._runtime_objects.files,
                  dep[yaspl_provider].transitive_objects],
  )

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(ctx.outputs.executable)
  args.add_all(input_objects)

  ctx.actions.run(
    inputs = input_objects,
    tools = [ctx.executable._linker],
    outputs = [ctx.outputs.executable],
    mnemonic = "YasplLink",
    executable = ctx.executable._linker,
    arguments = [args],
  )
  return [
    DefaultInfo(
      files = depset([ctx.outputs.executable]),
      runfiles = ctx.runfiles(transitive_files = depset(transitive = [d.files for d in ctx.attr.data]))
    ),
  ]

def _link_impl(ctx):
  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]

  input_objects = depset(
    direct = [obj for obj in ctx.files.objects],
    transitive = [dep[yaspl_provider].transitive_objects for dep in ctx.attr.deps],
  )

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(ctx.outputs.output)
  args.add_all(input_objects)

  ctx.actions.run(
    inputs = input_objects,
    tools = [ctx.executable._linker],
    outputs = [ctx.outputs.output],
    mnemonic = "YasplLink",
    executable = ctx.executable._linker,
    arguments = [args],
  )
  return [
    DefaultInfo(
      files = depset([ctx.outputs.output])
    ),
  ]


_yaspl_src_file_extensions = [".yaspl"]

_bootstrap_library_compiler = attr.label(
  default=Label("//prebuilt:library_compiler"),
  executable=True,
  allow_files=True,
  cfg="exec",
)

_bootstrap_main_stub = attr.label(
  default=Label("//prebuilt:main_stub"),
  executable=True,
  allow_files=True,
  cfg="exec",
)

_bootstrap_linker = attr.label(
  default=Label("//prebuilt:linker"),
  executable=True,
  allow_files=True,
  cfg="exec",
)

_yaspl_runtime_objects = attr.label(
  default=Label("//libraries/yaspl/runtime:runtime"),
)


yaspl_library = rule(
  implementation = _lib_impl,
  toolchains = ["//libraries/yaspl:yaspl_toolchain"],
  attrs = {
    "srcs": attr.label_list(
      allow_files=_yaspl_src_file_extensions,
      mandatory=True,
      allow_empty=False,
    ),
    "deps": attr.label_list(
      providers = [yaspl_provider],
    ),
    "source_rule_name": attr.string(),
    "_library_compiler": _bootstrap_library_compiler,
  }
)

def _yaspl_binary_rule(test):
  return rule(
    implementation = _bin_impl,
    executable = True,
    test = test,
    toolchains = ["//libraries/yaspl:yaspl_toolchain"],
    attrs = {
      "deps": attr.label_list(
        providers = [yaspl_provider],
      ),
      "data": attr.label_list(allow_files=True),
      "_main_stub": _bootstrap_main_stub,
      "_linker": _bootstrap_linker,
      "_runtime_objects": _yaspl_runtime_objects,
    },
  )
yaspl_prim_binary = _yaspl_binary_rule(False)
yaspl_prim_test = _yaspl_binary_rule(True)

# CLI contract for //libraries:wasm-compiler:
#   <wasm-compiler> <output.wasm> <main-module-name> <source.yaspl>...
# where <source.yaspl>... are in topological (dependencies-before-dependents) order
# and <main-module-name> is either an s-expression like "(hello-world)" or slash-separated.
def _compile_wasm_action(ctx, dep, output_wasm):
  sources = dep[yaspl_provider].transitive_sources
  mod_name_file = dep[yaspl_provider].module_name_file

  args = ctx.actions.args()
  args.add(ctx.executable._wasm_compiler)
  args.add(output_wasm)
  args.add(mod_name_file)
  args.add_all(sources)

  ctx.actions.run_shell(
    inputs = depset(
      direct = [mod_name_file],
      transitive = [sources],
    ),
    tools = [ctx.executable._wasm_compiler],
    outputs = [output_wasm],
    mnemonic = "YasplCompileWasm",
    command = 'wasm_compiler="$1"; out="$2"; mod_file="$3"; shift 3; exec "$wasm_compiler" "$out" "$(cat "$mod_file")" "$@"',
    arguments = [args],
  )

def _wasm_bin_impl(ctx):
  if (len(ctx.attr.deps) != 1):
    fail("Only one dep is supported", "deps")
  dep = ctx.attr.deps[0]
  output_wasm = ctx.actions.declare_file("%s.wasm" % ctx.attr.name)
  _compile_wasm_action(ctx, dep, output_wasm)
  return [
    DefaultInfo(
      files = depset([output_wasm]),
    ),
  ]

def _runfiles_path(workspace, f):
  if f.short_path.startswith("../"):
    return f.short_path[3:]
  return "{}/{}".format(workspace, f.short_path)

def _wasm_test_impl(ctx):
  if (len(ctx.attr.deps) != 1):
    fail("Only one dep is supported", "deps")
  dep = ctx.attr.deps[0]
  output_wasm = ctx.actions.declare_file("%s.wasm" % ctx.attr.name)
  _compile_wasm_action(ctx, dep, output_wasm)

  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  node_files = list(node_info.tool_files)

  config_file = ctx.actions.declare_file("%s.wasm_test_config.json" % ctx.attr.name)
  ctx.actions.write(
    output = config_file,
    content = json.encode({
      "expected_exit_code": ctx.attr.expected_exit_code,
      "check_stdout": ctx.attr.check_stdout,
      "expected_stdout": ctx.attr.expected_stdout,
      "check_stderr": ctx.attr.check_stderr,
      "expected_stderr": ctx.attr.expected_stderr,
      "stdin": ctx.attr.stdin,
      "wasm_args": ctx.attr.wasm_args,
    }),
  )

  ctx.actions.write(
    output = ctx.outputs.executable,
    is_executable = True,
    content = """#!/usr/bin/env bash
set -euo pipefail
RUNFILES="${{TEST_SRCDIR:-$0.runfiles}}"
WORKSPACE="${{TEST_WORKSPACE:-_main}}"
NODE_BIN="${{RUNFILES}}/{node_path}"
RUNNER="${{RUNFILES}}/${{WORKSPACE}}/{runner_path}"
WASM_FILE="${{RUNFILES}}/${{WORKSPACE}}/{wasm_path}"
CONFIG_FILE="${{RUNFILES}}/${{WORKSPACE}}/{config_path}"
exec "$NODE_BIN" "$RUNNER" --wasm "$WASM_FILE" --config "$CONFIG_FILE"
""".format(
      node_path = _runfiles_path("${WORKSPACE}", node_info.node),
      runner_path = ctx.file._runner.short_path,
      wasm_path = output_wasm.short_path,
      config_path = config_file.short_path,
    ),
  )

  return [
    DefaultInfo(
      executable = ctx.outputs.executable,
      runfiles = ctx.runfiles(
        files = [output_wasm, ctx.file._runner, config_file] + node_files,
        transitive_files = depset(transitive = [d.files for d in ctx.attr.data]),
      ),
    ),
  ]

_wasm_compiler = attr.label(
  default = Label("//libraries:wasm-compiler"),
  executable = True,
  cfg = "exec",
)

yaspl_prim_wasm_binary = rule(
  implementation = _wasm_bin_impl,
  attrs = {
    "deps": attr.label_list(
      providers = [yaspl_provider],
    ),
    "_wasm_compiler": _wasm_compiler,
  },
)

yaspl_prim_wasm_test = rule(
  implementation = _wasm_test_impl,
  executable = True,
  test = True,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "deps": attr.label_list(
      providers = [yaspl_provider],
    ),
    "data": attr.label_list(allow_files = True),
    "wasm_args": attr.string_list(),
    "stdin": attr.string(default = ""),
    "check_stdout": attr.bool(default = False),
    "expected_stdout": attr.string(default = ""),
    "check_stderr": attr.bool(default = False),
    "expected_stderr": attr.string(default = ""),
    "expected_exit_code": attr.int(default = 0),
    "_wasm_compiler": _wasm_compiler,
    "_runner": attr.label(
      default = Label("//libraries/yaspl:wasm-test-runner.mjs"),
      allow_single_file = True,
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

  return [
    DefaultInfo(
      executable = ctx.outputs.executable,
      runfiles = ctx.runfiles(
        files = [ctx.file.script] + node_files,
        transitive_files = depset(transitive = [d.files for d in ctx.attr.data]),
      ),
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

yaspl_srcs = rule(
  implementation = _src_impl,
  attrs = {
    "srcs": attr.label_list(
      allow_files=_yaspl_src_file_extensions,
    ),
    "list": attr.output(),
    "deps": attr.label_list(
      providers = [yaspl_src_provider],
    )
  },
)

yaspl_link = rule(
  implementation = _link_impl,
  attrs = {
    "output": attr.output(),
    "deps": attr.label_list(
      providers = [yaspl_provider],
    ),
    "objects": attr.label_list(
      allow_files = [".o"],
    ),
    "_linker": _bootstrap_linker,
  },
  toolchains = ["//libraries/yaspl:yaspl_toolchain"],
)

def _yaspl_toolchain_impl(ctx):
  return [
    platform_common.ToolchainInfo(
      platform = ctx.attr.platform,
    ),
  ]

yaspl_toolchain = rule(
  implementation = _yaspl_toolchain_impl,
  attrs = {
    'platform': attr.string(),
  }
)

def _yaspl_make_variables_impl(ctx):
  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]

  return [
    platform_common.TemplateVariableInfo({
        "YASPL_PLATFORM": toolchain.platform,
    }),
  ]

yaspl_make_variables = rule(
  implementation = _yaspl_make_variables_impl,
  toolchains = ["//libraries/yaspl:yaspl_toolchain"],
)

def yaspl_test(name, srcs=[], deps=[], size="medium", tags=[], data=[]):
  yaspl_library(
    # TODO make this testonly once aspects work better
    name = name + "_lib",
    source_rule_name = name,
    srcs = srcs,
    deps = deps,
  )

  yaspl_prim_test(
    name = name,
    deps = [name + "_lib"],
    size = size,
    # TODO make this testonly once aspects work better
    testonly = 0,
    data = data,
    tags = tags,
  )

def yaspl_binary(name, srcs=[], deps=[]):
  # TODO claim lib suffix here
  yaspl_library(
    name = name + "_mainlib",
    source_rule_name = name,
    srcs = srcs,
    deps = deps,
  )

  yaspl_prim_binary(
    name = name,
    deps = [name + "_mainlib"],
  )

def yaspl_wasm_binary(name, srcs=[], deps=[], lib=None):
  if lib != None:
    if srcs or deps:
      fail("Cannot specify both lib and srcs/deps", "lib")
    target_lib = lib
  else:
    yaspl_library(
      name = name + "_mainlib",
      source_rule_name = name,
      srcs = srcs,
      deps = deps,
    )
    target_lib = name + "_mainlib"

  yaspl_prim_wasm_binary(
    name = name,
    deps = [target_lib],
  )

def yaspl_wasm_test(
    name,
    srcs=[],
    deps=[],
    lib=None,
    size="medium",
    tags=[],
    data=[],
    wasm_args=[],
    stdin="",
    expected_stdout=None,
    expected_stderr=None,
    expected_exit_code=0):
  if lib != None:
    if srcs or deps:
      fail("Cannot specify both lib and srcs/deps", "lib")
    target_lib = lib
  else:
    yaspl_library(
      name = name + "_lib",
      source_rule_name = name,
      srcs = srcs,
      deps = deps,
    )
    target_lib = name + "_lib"

  yaspl_prim_wasm_test(
    name = name,
    deps = [target_lib],
    size = size,
    testonly = 0,
    data = data,
    tags = tags,
    wasm_args = wasm_args,
    stdin = stdin,
    check_stdout = expected_stdout != None,
    expected_stdout = expected_stdout if expected_stdout != None else "",
    check_stderr = expected_stderr != None,
    expected_stderr = expected_stderr if expected_stderr != None else "",
    expected_exit_code = expected_exit_code,
  )

def _relative_label(label_string, suffix):
  if label_string.startswith("//"):
    label = Label(label_string)
    return "//" + label.package + ":" + label.name + suffix
  elif label_string.startswith(":"):
    return label_string + suffix
  else:
    fail("Label is not valid: " + label_string)

def _bootstrap_inner(name, srcs, deps):
  yaspl_srcs(
    name=name + ".src",
    list=name + ".src.list",
    srcs=srcs,
    deps=[_relative_label(dep, ".src") for dep in deps],
  )

  source_file_suffix = ".src_dep"
  source_group_suffix = ".srcs"

  for src in srcs:
    native.filegroup(
      name=src + source_file_suffix,
      srcs=[src],
      data=[_relative_label(dep, source_group_suffix) for dep in deps],
    )

  native.filegroup(
    name=name + source_group_suffix,
    data=[src + source_file_suffix for src in srcs],
  )

def yaspl_bootstrap_library(name, srcs, deps=[]):
  yaspl_library(
    name=name,
    srcs=srcs,
    deps=deps,
  )
  _bootstrap_inner(name, srcs, deps)

def yaspl_bootstrap_binary(name, srcs=[], deps=[]):
  yaspl_binary(
    name=name,
    srcs=srcs,
    deps=deps,
  )

  _bootstrap_inner(name, srcs, deps)

  native.filegroup(
    name = name + "_library_files",
    srcs = [
         name + ".src",
         name + ".srcs",
    ],
  )
