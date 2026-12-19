load("//libraries:yaspl.bzl", "yaspl_provider")

def _runtime_objects_impl(ctx):
  objects = []
  for dep in ctx.attr.deps:
    if yaspl_provider in dep:
      objects.append(dep[yaspl_provider].transitive_objects)
    else:
      objects.append(dep[DefaultInfo].files)

  return [
      DefaultInfo(
        files = depset(transitive = objects)
      )
  ]

runtime_objects = rule(
    implementation = _runtime_objects_impl,
    attrs = {
      "deps": attr.label_list(),
    }
)

def _wasm_runtime_objects_impl(ctx):
  rt_obj = ctx.actions.declare_file(ctx.label.name + "-runtime.o")
  prim_obj = ctx.actions.declare_file(ctx.label.name + "-prim.o")
  ctx.actions.run(
    outputs = [rt_obj, prim_obj],
    executable = ctx.executable.tool,
    arguments = [rt_obj.path, prim_obj.path],
    mnemonic = "YasplWasmRuntime",
  )
  return [
    DefaultInfo(files = depset([rt_obj, prim_obj])),
  ]

wasm_runtime_objects = rule(
    implementation = _wasm_runtime_objects_impl,
    attrs = {
      "tool": attr.label(
        executable = True,
        cfg = "exec",
        mandatory = True,
      ),
    }
)
