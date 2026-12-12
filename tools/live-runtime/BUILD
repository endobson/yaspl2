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

node_test(
    name = "compiler-wasm-test",
    data = [
        ":compiler-wasm",
        ":stdlib-bundle",
        "web/protocol.js",
    ],
    script = "tests/compiler-wasm-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":compiler",
    ],
)
