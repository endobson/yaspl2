load("@rules_oci//oci:defs.bzl", "oci_image", "oci_load", "oci_push")
load("@rules_pkg//pkg:pkg.bzl", "pkg_tar")
load(
    "//libraries:yaspl.bzl",
    "yaspl_binary",
    "yaspl_library",
    "yaspl_test",
)
load(
    "//tools/live-runtime:rules.bzl",
    "node_sh_test",
    "yaspl_wasm_artifact",
)
load("//rules:yaspl-embed-file.bzl", "yaspl_embed_file")

package(
    default_visibility = ["//visibility:public"],
)

exports_files(["web/protocol.js"])

STDLIB_SRCS = [
    "//libraries:io.yaspl",
    "//libraries:panic.yaspl",
    "//libraries/data:bytes.yaspl",
    "//libraries/data:either.yaspl",
    "//libraries/data:join-list.yaspl",
    "//libraries/data:lifted-primitives.yaspl",
    "//libraries/data:list.yaspl",
    "//libraries/data:maybe.yaspl",
    "//libraries/data:numbers.yaspl",
    "//libraries/data:ordering.yaspl",
    "//libraries/data:source-location.yaspl",
    "//libraries/data:tuples.yaspl",
]

yaspl_library(
    name = "protocol",
    srcs = ["protocol.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:tuples",
    ],
)

yaspl_library(
    name = "ir-printer",
    srcs = ["ir-printer.yaspl"],
    deps = [
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:module-name",
        "//libraries:top-level-name",
        "//libraries:types",
        "//libraries:variant-info",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/yaspl:math-operations",
        "//libraries/yaspl:var",
    ],
)

yaspl_binary(
    name = "compiler",
    srcs = ["compiler-main.yaspl"],
    deps = [
        ":ir-printer",
        ":protocol",
        "//libraries:compiler_lib",
        "//libraries:intermediate-language",
        "//libraries:intermediate-to-module-signature",
        "//libraries:io",
        "//libraries:module-name",
        "//libraries:module-signature",
        "//libraries:prim-types",
        "//libraries:sexp-parser",
        "//libraries:types",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/yaspl:intermediate-to-wasm",
        "//libraries/yaspl/conversions:source-language-parser",
        "//libraries/yaspl/frontend:errors",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_wasm_artifact(
    name = "compiler-wasm",
    binary = ":compiler",
)

yaspl_test(
    name = "protocol-test",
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

node_sh_test(
    name = "compiler-wasm-test",
    data = [
        ":compiler-wasm",
        "tests/compiler-wasm-test.mjs",
        "web/protocol.js",
    ],
    script = "tests/compiler-wasm-test.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

node_sh_test(
    name = "web-runtime-test",
    data = [
        ":compiler-wasm",
        "tests/web-runtime-test.mjs",
        "web/app.js",
        "web/protocol.js",
        "web/wasi.js",
    ] + STDLIB_SRCS,
    script = "tests/web-runtime-test.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

yaspl_embed_file(
    name = "embed-index-html",
    srcs = ["web/index.html"],
    module_name = "tools live-runtime embed index-html",
)

yaspl_embed_file(
    name = "embed-styles-css",
    srcs = ["web/styles.css"],
    module_name = "tools live-runtime embed styles-css",
)

yaspl_embed_file(
    name = "embed-wasi-js",
    srcs = ["web/wasi.js"],
    module_name = "tools live-runtime embed wasi-js",
)

yaspl_embed_file(
    name = "embed-protocol-js",
    srcs = ["web/protocol.js"],
    module_name = "tools live-runtime embed protocol-js",
)

yaspl_embed_file(
    name = "embed-app-js",
    srcs = ["web/app.js"],
    module_name = "tools live-runtime embed app-js",
)

yaspl_embed_file(
    name = "embed-compiler-wasm",
    srcs = [":compiler-wasm"],
    module_name = "tools live-runtime embed compiler-wasm",
)

yaspl_embed_file(
    name = "embed-stdlib-maybe",
    srcs = ["//libraries/data:maybe.yaspl"],
    module_name = "tools live-runtime embed stdlib-maybe",
)

yaspl_embed_file(
    name = "embed-stdlib-ordering",
    srcs = ["//libraries/data:ordering.yaspl"],
    module_name = "tools live-runtime embed stdlib-ordering",
)

yaspl_embed_file(
    name = "embed-stdlib-tuples",
    srcs = ["//libraries/data:tuples.yaspl"],
    module_name = "tools live-runtime embed stdlib-tuples",
)

yaspl_embed_file(
    name = "embed-stdlib-either",
    srcs = ["//libraries/data:either.yaspl"],
    module_name = "tools live-runtime embed stdlib-either",
)

yaspl_embed_file(
    name = "embed-stdlib-lifted-primitives",
    srcs = ["//libraries/data:lifted-primitives.yaspl"],
    module_name = "tools live-runtime embed stdlib-lifted-primitives",
)

yaspl_embed_file(
    name = "embed-stdlib-list",
    srcs = ["//libraries/data:list.yaspl"],
    module_name = "tools live-runtime embed stdlib-list",
)

yaspl_embed_file(
    name = "embed-stdlib-numbers",
    srcs = ["//libraries/data:numbers.yaspl"],
    module_name = "tools live-runtime embed stdlib-numbers",
)

yaspl_embed_file(
    name = "embed-stdlib-bytes",
    srcs = ["//libraries/data:bytes.yaspl"],
    module_name = "tools live-runtime embed stdlib-bytes",
)

yaspl_embed_file(
    name = "embed-stdlib-source-location",
    srcs = ["//libraries/data:source-location.yaspl"],
    module_name = "tools live-runtime embed stdlib-source-location",
)

yaspl_embed_file(
    name = "embed-stdlib-panic",
    srcs = ["//libraries:panic.yaspl"],
    module_name = "tools live-runtime embed stdlib-panic",
)

yaspl_embed_file(
    name = "embed-stdlib-io",
    srcs = ["//libraries:io.yaspl"],
    module_name = "tools live-runtime embed stdlib-io",
)

yaspl_embed_file(
    name = "embed-stdlib-join-list",
    srcs = ["//libraries/data:join-list.yaspl"],
    module_name = "tools live-runtime embed stdlib-join-list",
)

yaspl_binary(
    name = "live-runtime-server",
    srcs = ["live-runtime-server-main.yaspl"],
    deps = [
        ":embed-app-js",
        ":embed-compiler-wasm",
        ":embed-index-html",
        ":embed-protocol-js",
        ":embed-stdlib-bytes",
        ":embed-stdlib-either",
        ":embed-stdlib-io",
        ":embed-stdlib-join-list",
        ":embed-stdlib-lifted-primitives",
        ":embed-stdlib-list",
        ":embed-stdlib-maybe",
        ":embed-stdlib-numbers",
        ":embed-stdlib-ordering",
        ":embed-stdlib-panic",
        ":embed-stdlib-source-location",
        ":embed-stdlib-tuples",
        ":embed-styles-css",
        ":embed-wasi-js",
        "//libraries:http-server",
        "//libraries:io",
        "//libraries:ip",
        "//libraries:tcp",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
        "//libraries/protocols/http:http-response",
        "//libraries/protocols/http:http-responses",
    ],
)

node_sh_test(
    name = "server-test",
    data = [
        ":compiler-wasm",
        ":live-runtime-server",
        "tests/server-test.mjs",
        "web/app.js",
        "web/index.html",
        "web/protocol.js",
        "web/styles.css",
        "web/wasi.js",
    ] + STDLIB_SRCS,
    script = "tests/server-test.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

pkg_tar(
    name = "live-runtime-layer",
    srcs = [
        ":live-runtime-server",
    ],
    strip_prefix = ".",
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
        ":live-runtime-server",
    ],
)
