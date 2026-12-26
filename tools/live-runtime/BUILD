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
load("//tools/live-runtime:rules.bzl", "yaspl_wasm_stdlib_bundle")

package(
    default_visibility = ["//visibility:public"],
)

WEB_FILES = [
    "web/app.js",
    "web/examples.js",
    "web/index.html",
    "web/protocol.js",
    "web/runtime.js",
    "web/styles.css",
    "web/wasi.js",
    "web/worker.js",
]

exports_files(WEB_FILES)

yaspl_library(
    name = "protocol",
    srcs = ["protocol.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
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

yaspl_library(
    name = "pack-stdlib_lib",
    srcs = ["pack-stdlib.yaspl"],
    deps = [
        ":protocol",
        "//libraries:sexp-parser",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/formats:sexp",
    ],
)

yaspl_binary(
    name = "pack-stdlib",
    srcs = ["pack-stdlib-main.yaspl"],
    deps = [
        ":pack-stdlib_lib",
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
    ],
)

yaspl_test(
    name = "pack-stdlib-test",
    size = "small",
    srcs = ["tests/pack-stdlib-test.yaspl"],
    deps = [
        ":pack-stdlib_lib",
        ":protocol",
        "//libraries:yunit",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_library(
    name = "module-summary",
    srcs = ["module-summary.yaspl"],
    deps = [
        "//libraries:intermediate-language",
        "//libraries:module-name",
        "//libraries:types",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:source-location",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_library(
    name = "stdlib-loader",
    srcs = ["stdlib-loader.yaspl"],
    deps = [
        ":protocol",
        "//libraries:module-name",
        "//libraries:module-signature",
        "//libraries:module-signature-serialization",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly-object",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_library(
    name = "compiler_lib",
    srcs = ["compiler.yaspl"],
    deps = [
        ":module-summary",
        ":protocol",
        ":stdlib-loader",
        "//libraries:compiler_lib",
        "//libraries:intermediate-expression-printer",
        "//libraries:intermediate-language",
        "//libraries:module-name",
        "//libraries:prim-implementation",
        "//libraries:prim-types",
        "//libraries:types",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
        "//libraries/data:utf8",
        "//libraries/formats:wasm-linker",
        "//libraries/formats:web-assembly-object",
        "//libraries/yaspl:intermediate-to-wasm",
        "//libraries/yaspl:parser",
        "//libraries/yaspl:wasm-main-stub",
        "//libraries/yaspl:wasm-runtime",
        "//libraries/yaspl/frontend:errors",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_binary(
    name = "compiler",
    srcs = ["compiler-main.yaspl"],
    deps = [
        ":compiler_lib",
        ":protocol",
        "//libraries:io",
        "//libraries/data:either",
    ],
)

yaspl_wasm_artifact(
    name = "compiler-wasm",
    binary = ":compiler",
    out = "compiler.wasm",
)

yaspl_test(
    name = "compiler-test",
    size = "small",
    srcs = ["tests/compiler-test.yaspl"],
    deps = [
        ":compiler_lib",
        ":module-summary",
        ":protocol",
        ":stdlib-loader",
        "//libraries:compiler_lib",
        "//libraries:intermediate-language",
        "//libraries:intermediate-to-module-signature",
        "//libraries:module-signature-serialization",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly-object-writer",
        "//libraries/yaspl:intermediate-to-wasm",
        "//libraries/yaspl:parser",
        "//libraries/yaspl/languages:source-language",
    ],
)

# Curated set of Wasm-compatible standard library modules (excluding host-only
# OS/networking drivers and compiler internals) precompiled into stdlib.bin.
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
        "//libraries/data:utf8",
        "//libraries/formats:html",
        "//libraries/formats:sexp",
        "//libraries/formats:svg",
        "//libraries/formats:xml",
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

node_test(
    name = "wasi-and-worker-test",
    size = "small",
    data = [
        ":compiler-wasm",
        ":stdlib-bundle",
        "web/protocol.js",
        "web/runtime.js",
        "web/wasi.js",
        "web/worker.js",
    ],
    script = "tests/wasi-and-worker-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

pkg_tar(
    name = "static-site-web-tar",
    srcs = WEB_FILES,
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
    srcs = WEB_FILES + [
        ":compiler-wasm",
        ":stdlib-bundle",
    ],
)

node_test(
    name = "static-site-and-examples-test",
    size = "small",
    data = [
        ":compiler-wasm",
        ":static-site",
        ":stdlib-bundle",
    ] + WEB_FILES,
    script = "tests/static-site-and-examples-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

yaspl_binary(
    name = "live-runtime-server",
    srcs = ["live-runtime-server-main.yaspl"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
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
    name = "server-test",
    size = "small",
    data = [
        ":compiler-wasm",
        ":live-runtime-server",
        ":static-site",
        ":stdlib-bundle",
    ] + WEB_FILES,
    script = "tests/server-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

pkg_tar(
    name = "live-runtime-static-web-layer",
    package_dir = "/static",
    srcs = WEB_FILES,
    strip_prefix = "web",
)

pkg_tar(
    name = "live-runtime-static-artifacts-layer",
    package_dir = "/static",
    srcs = [
        ":compiler-wasm",
        ":stdlib-bundle",
    ],
    strip_prefix = ".",
)

pkg_tar(
    name = "live-runtime-server-layer",
    srcs = [":live-runtime-server"],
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
        "/static",
    ],
    os = "linux",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    tars = [
        ":live-runtime-static-web-layer",
        ":live-runtime-static-artifacts-layer",
        ":live-runtime-server-layer",
    ],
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
        ":pack-stdlib",
    ] + select({
        "@platforms//cpu:x86_64": [":live-runtime-server"],
        "//conditions:default": [],
    }),
)
