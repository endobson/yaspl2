load("//libraries:yaspl.bzl", "yaspl_provider")
load(":yaspl-transitive-rules.bzl", "transitive_attrs", "transitivify_impl")

yaspl_pipeline_metrics_provider = provider(fields = ["files"])

def _yaspl_library_pipeline_metrics_impl(target, ctx):
    output = ctx.actions.declare_file(ctx.label.name + ".metrics.pipeline.json")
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

    return yaspl_pipeline_metrics_provider(files = depset([output]))

def _yaspl_pipeline_metrics_impl(target, ctx):
    return [transitivify_impl(
        target,
        ctx,
        _yaspl_library_pipeline_metrics_impl,
        yaspl_pipeline_metrics_provider,
    )]

yaspl_pipeline_metrics = aspect(
    implementation = _yaspl_pipeline_metrics_impl,
    attr_aspects = transitive_attrs,
    provides = [yaspl_pipeline_metrics_provider],
    attrs = {
        "_pipeline_dump": attr.label(
            default = Label("//tools:pipeline-dump"),
            executable = True,
            cfg = "exec",
        ),
    },
)

def _yaspl_pipeline_metrics_bundle_impl(ctx):
    files = depset(transitive = [d[yaspl_pipeline_metrics_provider].files for d in ctx.attr.deps])
    args = ctx.actions.args()
    args.add("--out", ctx.outputs.out)
    args.add_all(files)

    ctx.actions.run_shell(
        inputs = depset(direct = [ctx.file._aggregator], transitive = [files]),
        outputs = [ctx.outputs.out],
        command = "agg=\"$1\"; shift; python3 \"$agg\" \"$@\"",
        arguments = [ctx.file._aggregator.path, args],
    )
    return [DefaultInfo(files = depset([ctx.outputs.out]))]

yaspl_pipeline_metrics_bundle = rule(
    implementation = _yaspl_pipeline_metrics_bundle_impl,
    attrs = {
        "deps": attr.label_list(aspects = [yaspl_pipeline_metrics]),
        "_aggregator": attr.label(
            default = Label("//tools:aggregate-pipeline-metrics.py"),
            allow_single_file = True,
        ),
    },
    outputs = {
        "out": "%{name}.metrics.json",
    },
)
