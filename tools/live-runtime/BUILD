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

package(
    default_visibility = ["//visibility:public"],
)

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
