load("//libraries:yaspl.bzl", "yaspl_provider")

def _yaspl_pipeline_dump_impl(target, ctx):
    if ctx.rule.kind != "yaspl_library":
        return []

    output = ctx.actions.declare_file(target.label.name + ".pipeline.json")
    src_file = target[yaspl_provider].source_file
    input_signatures = target[yaspl_provider].input_signatures

    args = ctx.actions.args()
    args.add(output)
    args.add(src_file)
    args.add_all(input_signatures)

    ctx.actions.run(
        inputs = [src_file] + input_signatures,
        outputs = [output],
        executable = ctx.executable._pipeline_dump,
        arguments = [args],
    )

    return [
        OutputGroupInfo(pipeline_json = depset([output])),
    ]

yaspl_pipeline_dump = aspect(
    implementation = _yaspl_pipeline_dump_impl,
    attrs = {
        "_pipeline_dump": attr.label(
            default = Label("//tools:pipeline-dump"),
            executable = True,
            cfg = "exec",
        ),
    },
)
