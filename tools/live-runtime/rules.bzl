load("//libraries:yaspl.bzl", "wasm_transition", "yaspl_provider")

_StdlibModulesInfo = provider(fields = ["modules"])

def _stdlib_module_aspect_impl(target, ctx):
  if ctx.rule.kind != "yaspl_library":
    return [_StdlibModulesInfo(modules = depset())]

  prov = target[yaspl_provider]
  obj_files = [f for f in target[DefaultInfo].files.to_list() if f.basename.endswith(".o")]
  if len(obj_files) != 1:
    fail("Expected exactly 1 .o output for %s, got %d" % (target.label, len(obj_files)))

  mod_entry = struct(
    module_name_file = prov.module_name_file,
    signature = prov.signature,
    object = obj_files[0],
    input_signatures = tuple(prov.input_signatures),
  )
  transitive = [dep[_StdlibModulesInfo].modules for dep in ctx.rule.attr.deps]
  return [_StdlibModulesInfo(modules = depset(direct = [mod_entry], transitive = transitive))]

_stdlib_module_aspect = aspect(
  implementation = _stdlib_module_aspect_impl,
  attr_aspects = ["deps"],
  provides = [_StdlibModulesInfo],
)

def _sexp_bytes(s):
  return '#"%s"' % s.replace("\\", "\\\\").replace('"', '\\"')

def _yaspl_wasm_stdlib_bundle_impl(ctx):
  transitive_mods = depset(
    transitive = [dep[_StdlibModulesInfo].modules for dep in ctx.attr.deps],
  ).to_list()

  seen_sigs = {}
  manifest_lines = []
  all_mod_files = []

  for mod in transitive_mods:
    sig_path = mod.signature.path
    if sig_path in seen_sigs:
      continue
    seen_sigs[sig_path] = True
    dep_items = " ".join([_sexp_bytes(s.path) for s in mod.input_signatures])
    manifest_lines.append("(%s %s %s (%s))" % (
      _sexp_bytes(mod.module_name_file.path),
      _sexp_bytes(mod.signature.path),
      _sexp_bytes(mod.object.path),
      dep_items,
    ))
    all_mod_files.append(mod.module_name_file)
    all_mod_files.append(mod.signature)
    all_mod_files.append(mod.object)

  manifest_file = ctx.actions.declare_file(ctx.label.name + ".manifest.sexp")
  ctx.actions.write(
    output = manifest_file,
    content = "\n".join(manifest_lines) + "\n",
  )

  out_name = ctx.attr.out if ctx.attr.out else ctx.label.name + ".bin"
  out_file = ctx.actions.declare_file(out_name)

  args = ctx.actions.args()
  args.add(manifest_file)
  args.add(out_file)

  ctx.actions.run(
    executable = ctx.executable._packer,
    inputs = depset(
      direct = [manifest_file] + all_mod_files,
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
  attrs = {
    "deps": attr.label_list(
      providers = [yaspl_provider],
      cfg = wasm_transition,
      aspects = [_stdlib_module_aspect],
      mandatory = True,
    ),
    "out": attr.string(default = ""),
    "_packer": attr.label(
      default = Label("//tools/live-runtime:pack-stdlib"),
      executable = True,
      cfg = "exec",
    ),
  },
)
