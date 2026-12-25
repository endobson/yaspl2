load(
    "//libraries:yaspl.bzl",
    "yaspl_binary",
    "yaspl_library",
    "yaspl_test",
)
load("//tools/live-runtime:rules.bzl", "yaspl_wasm_stdlib_bundle")

package(
    default_visibility = ["//visibility:public"],
)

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

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":pack-stdlib",
    ],
)
