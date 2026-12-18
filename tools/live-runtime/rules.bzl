load("//libraries:yaspl.bzl", "wasm_transition", "yaspl_provider")

def _yaspl_wasm_stdlib_bundle_impl(ctx):
  transitive_mods = depset(
    transitive = [dep[yaspl_provider].transitive_modules for dep in ctx.attr.deps],
  ).to_list()

  seen_sigs = {}
  manifest_entries = []
  all_mod_files = []

  for mod in transitive_mods:
    sig_path = mod.signature.path
    if sig_path in seen_sigs:
      continue
    seen_sigs[sig_path] = True
    manifest_entries.append({
      "moduleNameFile": mod.module_name_file.path,
      "sigFile": mod.signature.path,
      "objFile": mod.object.path,
      "inputSigFiles": [s.path for s in mod.input_signatures],
    })
    all_mod_files.append(mod.module_name_file)
    all_mod_files.append(mod.signature)
    all_mod_files.append(mod.object)

  manifest_file = ctx.actions.declare_file(ctx.label.name + ".manifest.json")
  ctx.actions.write(
    output = manifest_file,
    content = json.encode(manifest_entries),
  )

  out_name = ctx.attr.out if ctx.attr.out else ctx.label.name + ".bin"
  out_file = ctx.actions.declare_file(out_name)

  node_info = ctx.toolchains["@rules_nodejs//nodejs:toolchain_type"].nodeinfo
  args = ctx.actions.args()
  args.add(ctx.file._packer)
  args.add(manifest_file)
  args.add(out_file)

  ctx.actions.run(
    executable = node_info.node,
    inputs = depset(
      direct = [manifest_file, ctx.file._packer] + all_mod_files + list(node_info.tool_files),
    ),
    outputs = [out_file],
    arguments = [args],
    mnemonic = "YasplPackStdlib",
  )

  return [
    DefaultInfo(
      files = depset([out_file]),
      runfiles = ctx.runfiles(files = [out_file]),
    ),
  ]

yaspl_wasm_stdlib_bundle = rule(
  implementation = _yaspl_wasm_stdlib_bundle_impl,
  toolchains = ["@rules_nodejs//nodejs:toolchain_type"],
  attrs = {
    "deps": attr.label_list(
      providers = [yaspl_provider],
      cfg = wasm_transition,
      mandatory = True,
    ),
    "out": attr.string(default = ""),
    "_packer": attr.label(
      default = Label("//tools/live-runtime:pack-stdlib.mjs"),
      allow_single_file = True,
    ),
  },
)
