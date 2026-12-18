load("@rules_oci//oci:defs.bzl", "oci_image", "oci_load", "oci_push")
load("@rules_pkg//pkg:pkg.bzl", "pkg_tar")
load(
    "//libraries:yaspl.bzl",
    "node_test",
    "yaspl_binary",
    "yaspl_library",
    "yaspl_test",
    "yaspl_wasm_artifact",
)
load("//rules:yaspl-embed-file.bzl", "yaspl_embed_file")
load("//tools/live-runtime:rules.bzl", "yaspl_wasm_stdlib_bundle")

package(
    default_visibility = ["//visibility:public"],
)

exports_files([
    "pack-stdlib.mjs",
    "web/protocol.js",
])

yaspl_library(
    name = "protocol",
    srcs = ["protocol.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "protocol-test",
    size = "small",
    srcs = ["tests/protocol-test.yaspl"],
    deps = [
        ":protocol",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_binary(
    name = "compiler",
    srcs = ["compiler-main.yaspl"],
    deps = [
        ":protocol",
        "//libraries:compiler_lib",
        "//libraries:intermediate-expression-printer",
        "//libraries:intermediate-language",
        "//libraries:intermediate-to-module-signature",
        "//libraries:io",
        "//libraries:module-name",
        "//libraries:module-signature",
        "//libraries:module-signature-serialization",
        "//libraries:prim-types",
        "//libraries:sexp-parser",
        "//libraries:types",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly-object",
        "//libraries/yaspl:intermediate-to-wasm",
        "//libraries/yaspl:wasm-linker",
        "//libraries/yaspl/conversions:source-language-parser",
        "//libraries/yaspl/frontend:errors",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_wasm_artifact(
    name = "compiler-wasm",
    binary = ":compiler",
    out = "compiler.wasm",
)

yaspl_wasm_stdlib_bundle(
    name = "stdlib-bundle",
    out = "stdlib.bin",
    deps = [
        "//libraries:buffered-port",
        "//libraries:byte-escapes",
        "//libraries:io",
        "//libraries:panic",
        "//libraries:pretty-print",
        "//libraries:sexp-lexer",
        "//libraries:sexp-parser",
        "//libraries:sexp-printer",
        "//libraries:yunit",
        "//libraries/algorithms:depth-first-search",
        "//libraries/data:aligned-bytes",
        "//libraries/data:assoc-list",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:directed-graph",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:indexed-set",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:list-multi-dict",
        "//libraries/data:maybe",
        "//libraries/data:multi-set",
        "//libraries/data:numbers",
        "//libraries/data:ordering",
        "//libraries/data:range-map",
        "//libraries/data:red-black-tree",
        "//libraries/data:regexp",
        "//libraries/data:set",
        "//libraries/data:set-multi-dict",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/data:undirected-graph",
        "//libraries/data:unique-dict",
        "//libraries/formats:html",
        "//libraries/formats:sexp",
        "//libraries/formats:svg",
        "//libraries/formats:xml",
    ],
)

pkg_tar(
    name = "static-site-web-tar",
    srcs = [
        "web/app.js",
        "web/index.html",
        "web/protocol.js",
        "web/styles.css",
        "web/wasi.js",
        "web/worker.js",
    ],
    strip_prefix = "web",
)

pkg_tar(
    name = "static-site",
    srcs = [
        ":compiler-wasm",
        ":stdlib-bundle",
    ],
    strip_prefix = ".",
    deps = [":static-site-web-tar"],
)

filegroup(
    name = "static-site-files",
    srcs = [
        "web/app.js",
        "web/index.html",
        "web/protocol.js",
        "web/styles.css",
        "web/wasi.js",
        "web/worker.js",
        ":compiler-wasm",
        ":stdlib-bundle",
    ],
)

node_test(
    name = "compiler-wasm-test",
    size = "small",
    data = [
        ":compiler-wasm",
        ":stdlib-bundle",
        "web/protocol.js",
    ],
    script = "tests/compiler-wasm-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

yaspl_embed_file(
    name = "embed-index-html",
    srcs = ["web/index.html"],
    module_name = "tools live-runtime embed index-html",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-styles-css",
    srcs = ["web/styles.css"],
    module_name = "tools live-runtime embed styles-css",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-wasi-js",
    srcs = ["web/wasi.js"],
    module_name = "tools live-runtime embed wasi-js",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-protocol-js",
    srcs = ["web/protocol.js"],
    module_name = "tools live-runtime embed protocol-js",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-worker-js",
    srcs = ["web/worker.js"],
    module_name = "tools live-runtime embed worker-js",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-app-js",
    srcs = ["web/app.js"],
    module_name = "tools live-runtime embed app-js",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-compiler-wasm",
    srcs = [":compiler-wasm"],
    module_name = "tools live-runtime embed compiler-wasm",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_embed_file(
    name = "embed-stdlib-bin",
    srcs = [":stdlib-bundle"],
    module_name = "tools live-runtime embed stdlib-bin",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

yaspl_binary(
    name = "live-runtime-server",
    srcs = ["live-runtime-server-main.yaspl"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":embed-app-js",
        ":embed-compiler-wasm",
        ":embed-index-html",
        ":embed-protocol-js",
        ":embed-stdlib-bin",
        ":embed-styles-css",
        ":embed-wasi-js",
        ":embed-worker-js",
        "//libraries:http-server",
        "//libraries:io",
        "//libraries:ip",
        "//libraries:tcp",
        "//libraries/data:bytes",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/protocols/http:http-response",
        "//libraries/protocols/http:http-responses",
    ],
)

node_test(
    name = "server-and-wasi-test",
    size = "small",
    data = [
        ":compiler-wasm",
        ":live-runtime-server",
        ":static-site",
        ":stdlib-bundle",
        "web/app.js",
        "web/index.html",
        "web/protocol.js",
        "web/styles.css",
        "web/wasi.js",
        "web/worker.js",
    ],
    script = "tests/server-and-wasi-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

pkg_tar(
    name = "live-runtime-layer",
    srcs = [
        ":live-runtime-server",
    ],
    strip_prefix = ".",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

oci_image(
    name = "live-runtime-image",
    architecture = "amd64",
    entrypoint = [
        "/live-runtime-server",
        "0.0.0.0",
        "8080",
    ],
    os = "linux",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    tars = [":live-runtime-layer"],
)

oci_push(
    name = "live-runtime-push",
    image = ":live-runtime-image",
    repository = "gcr.io/crucial-bloom-404/live-runtime",
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

oci_load(
    name = "live-runtime-load",
    image = ":live-runtime-image",
    repo_tags = ["live-runtime:latest"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":compiler",
    ] + select({
        "@platforms//cpu:x86_64": [":live-runtime-server"],
        "//conditions:default": [],
    }),
)
