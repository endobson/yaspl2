yaspl_provider = provider(fields = ["source_file", "module_name_file", "input_signatures",
                                    "signature", "transitive_objects"])
yaspl_src_provider = provider(fields = ["files"])

def _runfiles_path(workspace, f):
  if f.short_path.startswith("../"):
    return f.short_path[3:]
  return "{}/{}".format(workspace, f.short_path)

def _lib_impl(ctx):
  if (len(ctx.files.srcs) != 1):
    fail("Only one source is supported", "srcs")
  src_file = ctx.files.srcs[0]

  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]
  input_signatures = [dep[yaspl_provider].signature for dep in ctx.attr.deps]

  output_signature = ctx.actions.declare_file("%s.sig" % ctx.attr.name)
  output_module_name = ctx.actions.declare_file("%s.module_name" % ctx.attr.name)

  if toolchain.backend == "wasm":
    output_object = ctx.actions.declare_file("%s.imod" % ctx.attr.name)
    args = ctx.actions.args()
    args.add(output_object)
    args.add(output_signature)
    args.add(src_file)
    args.add_all(input_signatures)

    ctx.actions.run(
      inputs = input_signatures + ctx.files.srcs,
      outputs = [output_object, output_signature],
      mnemonic = "YasplCompileWasmLib",
      executable = toolchain.wasm_library_compiler,
      arguments = [args],
    )
  else:
    output_object = ctx.actions.declare_file("%s.o" % ctx.attr.name)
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
      executable = toolchain.library_compiler,
      arguments = [args],
    )

  ctx.actions.run_shell(
    inputs = ctx.files.srcs,
    outputs = [output_module_name],
    command = 'set -euo pipefail; grep -m 1 "^#:module " "$1" | sed -e "s/^#:module //" > "$2"',
    arguments = [src_file.path, output_module_name.path],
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

  toolchain = ctx.toolchains["//libraries/yaspl:yaspl_toolchain"]

  if toolchain.backend == "wasm":
    output_wasm = ctx.actions.declare_file("%s.wasm" % ctx.attr.name)
    input_objects = dep[yaspl_provider].transitive_objects

    args = ctx.actions.args()
    args.add(output_wasm)
    args.add(dep[yaspl_provider].signature)
    args.add_all(input_objects)

    ctx.actions.run(
      inputs = depset(
        direct = [dep[yaspl_provider].signature],
        transitive = [input_objects],
      ),
      outputs = [output_wasm],
      mnemonic = "YasplLinkWasm",
      executable = toolchain.wasm_linker,
      arguments = [args],
    )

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
exec "$NODE_BIN" "$RUNNER" "$WASM_FILE" "$@"
""".format(
        node_path = _runfiles_path("${WORKSPACE}", toolchain.node),
        runner_path = _runfiles_path("${WORKSPACE}", toolchain.wasm_runner),
        wasm_path = _runfiles_path("${WORKSPACE}", output_wasm),
      ),
    )

    return [
      DefaultInfo(
        executable = ctx.outputs.executable,
        files = depset([ctx.outputs.executable]),
        runfiles = ctx.runfiles(
          files = [output_wasm, toolchain.wasm_runner] + toolchain.node_files,
          transitive_files = depset(transitive = [d.files for d in ctx.attr.data]),
        ),
      ),
      OutputGroupInfo(
        wasm = depset([output_wasm]),
      ),
    ]

  output_main_stub = ctx.actions.declare_file("%s_main.o" % ctx.attr.name)

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(output_main_stub)
  args.add(dep[yaspl_provider].signature)

  ctx.actions.run(
    inputs = [dep[yaspl_provider].signature],
    outputs = [output_main_stub],
    mnemonic = "YasplGenerateMain",
    executable = toolchain.main_stub,
    arguments = [args],
  )

  input_objects = depset(
    direct = [output_main_stub],
    transitive = [toolchain.runtime_objects,
                  dep[yaspl_provider].transitive_objects],
  )

  args = ctx.actions.args()
  args.add(toolchain.platform)
  args.add(ctx.outputs.executable)
  args.add_all(input_objects)

  ctx.actions.run(
    inputs = input_objects,
    outputs = [ctx.outputs.executable],
    mnemonic = "YasplLink",
    executable = toolchain.linker,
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
  if toolchain.backend == "wasm":
    fail("yaspl_link is only supported for native x86-64 toolchains; use yaspl_binary with --output_groups=wasm for WebAssembly")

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
    outputs = [ctx.outputs.output],
    mnemonic = "YasplLink",
    executable = toolchain.linker,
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
    },
  )
yaspl_prim_binary = _yaspl_binary_rule(False)
yaspl_prim_test = _yaspl_binary_rule(True)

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
  },
  toolchains = ["//libraries/yaspl:yaspl_toolchain"],
)

def _yaspl_toolchain_impl(ctx):
  return [
    platform_common.ToolchainInfo(
      backend = "x86_64",
      platform = ctx.attr.platform,
      library_compiler = ctx.attr.library_compiler[DefaultInfo].files_to_run,
      main_stub = ctx.attr.main_stub[DefaultInfo].files_to_run,
      linker = ctx.attr.linker[DefaultInfo].files_to_run,
      runtime_objects = ctx.attr.runtime_objects.files if ctx.attr.runtime_objects else depset(),
    ),
  ]

yaspl_toolchain = rule(
  implementation = _yaspl_toolchain_impl,
  attrs = {
    "platform": attr.string(),
    "library_compiler": _bootstrap_library_compiler,
    "main_stub": _bootstrap_main_stub,
    "linker": _bootstrap_linker,
    "runtime_objects": attr.label(default = None),
  }
)

def _yaspl_wasm_toolchain_impl(ctx):
  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  return [
    platform_common.ToolchainInfo(
      backend = "wasm",
      platform = "wasm",
      wasm_library_compiler = ctx.attr.wasm_library_compiler[DefaultInfo].files_to_run,
      wasm_linker = ctx.attr.wasm_linker[DefaultInfo].files_to_run,
      wasm_runner = ctx.file.wasm_runner,
      node = node_info.node,
      node_files = list(node_info.tool_files),
    ),
  ]

yaspl_wasm_toolchain = rule(
  implementation = _yaspl_wasm_toolchain_impl,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "wasm_library_compiler": attr.label(
      default = Label("//libraries:wasm-library-compiler"),
      executable = True,
      cfg = "exec",
    ),
    "wasm_linker": attr.label(
      default = Label("//libraries:wasm-linker"),
      executable = True,
      cfg = "exec",
    ),
    "wasm_runner": attr.label(
      default = Label("//libraries/yaspl:wasi-runner.mjs"),
      allow_single_file = True,
    ),
  },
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

def yaspl_test(name, srcs=[], deps=[], size="medium", tags=[], data=[], target_compatible_with=[]):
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
    target_compatible_with = target_compatible_with,
  )

def yaspl_binary(name, srcs=[], deps=[], target_compatible_with=[]):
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
    target_compatible_with = target_compatible_with,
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
