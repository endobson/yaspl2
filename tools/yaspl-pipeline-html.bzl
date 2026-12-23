load("//libraries:yaspl.bzl", "yaspl_provider")

def _yaspl_pipeline_html_impl(target, ctx):
    if ctx.rule.kind != "yaspl_library":
        return []

    json_out = ctx.actions.declare_file(target.label.name + ".html.pipeline.json")
    html_out = ctx.actions.declare_file(target.label.name + ".pipeline.html")
    src_file = target[yaspl_provider].source_file
    input_signatures = target[yaspl_provider].input_signatures

    dump_args = ctx.actions.args()
    dump_args.add(json_out)
    dump_args.add(src_file)
    dump_args.add_all(input_signatures)

    ctx.actions.run(
        inputs = [src_file] + input_signatures,
        outputs = [json_out],
        executable = ctx.executable._pipeline_dump,
        arguments = [dump_args],
    )

    ctx.actions.run_shell(
        inputs = [json_out, ctx.file._renderer, ctx.file._template],
        outputs = [html_out],
        command = "python3 \"$1\" --single \"$2\" --template \"$3\" --out \"$4\" --label-a \"$5\"",
        arguments = [
            ctx.file._renderer.path,
            json_out.path,
            ctx.file._template.path,
            html_out.path,
            str(target.label),
        ],
    )

    return [
        OutputGroupInfo(pipeline_html = depset([html_out])),
    ]

yaspl_pipeline_html = aspect(
    implementation = _yaspl_pipeline_html_impl,
    attrs = {
        "_pipeline_dump": attr.label(
            default = Label("//tools:pipeline-dump"),
            executable = True,
            cfg = "exec",
        ),
        "_renderer": attr.label(
            default = Label("//tools:render-pipeline-html.py"),
            allow_single_file = True,
        ),
        "_template": attr.label(
            default = Label("//tools:pipeline-viewer-template.html"),
            allow_single_file = True,
        ),
    },
)
