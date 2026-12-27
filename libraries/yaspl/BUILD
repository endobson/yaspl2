load(
    "//libraries:yaspl.bzl",
    "node_test",
    "yaspl_bootstrap_library",
    "yaspl_library",
    "yaspl_make_variables",
    "yaspl_test",
    "yaspl_toolchain",
    "yaspl_wasm_toolchain",
)

package(
    default_visibility = ["//visibility:public"],
)

toolchain_type(name = "yaspl_toolchain")

yaspl_toolchain(
    name = "osx_yaspl_toolchain_impl",
    platform = "osx",
    runtime_objects = "//libraries/yaspl/runtime:runtime",
)

toolchain(
    name = "osx_yaspl_toolchain",
    target_compatible_with = [
        "@platforms//os:osx",
        "@platforms//cpu:x86_64",
    ],
    toolchain = ":osx_yaspl_toolchain_impl",
    toolchain_type = ":yaspl_toolchain",
)

yaspl_toolchain(
    name = "linux_yaspl_toolchain_impl",
    platform = "linux",
    runtime_objects = "//libraries/yaspl/runtime:runtime",
)

toolchain(
    name = "linux_yaspl_toolchain",
    target_compatible_with = [
        "@platforms//os:linux",
        "@platforms//cpu:x86_64",
    ],
    toolchain = ":linux_yaspl_toolchain_impl",
    toolchain_type = ":yaspl_toolchain",
)

yaspl_toolchain(
    name = "yasplos_yaspl_toolchain_impl",
    platform = "yasplos",
)

toolchain(
    name = "yasplos_yaspl_toolchain",
    target_compatible_with = [
        "//constraints/os:yasplos",
        "@platforms//cpu:x86_64",
    ],
    toolchain = ":yasplos_yaspl_toolchain_impl",
    toolchain_type = ":yaspl_toolchain",
)

yaspl_wasm_toolchain(
    name = "wasm_yaspl_toolchain_impl",
    runtime_objects = "//libraries/yaspl/runtime:wasm-runtime",
)

toolchain(
    name = "wasm_yaspl_toolchain",
    target_compatible_with = [
        "@platforms//os:wasi",
        "@platforms//cpu:wasm32",
    ],
    toolchain = ":wasm_yaspl_toolchain_impl",
    toolchain_type = ":yaspl_toolchain",
)

yaspl_make_variables(
    name = "make_variables",
)

yaspl_bootstrap_library(
    name = "assembly-function",
    srcs = ["assembly-function.yaspl"],
    deps = [
        ":x86-64-assembly",
        "//libraries:prim-names",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "intermediate-to-register",
    srcs = ["intermediate-to-register.yaspl"],
    deps = [
        ":mangle-names",
        ":math-operations",
        ":top-level-objects",
        ":var",
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:top-level-name",
        "//libraries:variant-info",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:indexed-set",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
        "//libraries/prim-language:block-number",
        "//libraries/prim-language:register-language",
        "//libraries/prim-language:register-language-builder",
        "//libraries/prim-language:variant-info",
    ],
)

yaspl_bootstrap_library(
    name = "intermediate-to-wasm",
    srcs = ["intermediate-to-wasm.yaspl"],
    deps = [
        ":mangle-names",
        ":math-operations",
        ":var",
        ":wasm-abi",
        ":wasm-codegen",
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:module-name",
        "//libraries:prim-names",
        "//libraries:top-level-name",
        "//libraries:variant-info",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_test(
    name = "intermediate-to-wasm-test",
    srcs = ["intermediate-to-wasm-test.yaspl"],
    deps = [
        ":intermediate-to-wasm",
        ":math-operations",
        ":var",
        ":wasm-main-stub",
        ":wasm-runtime",
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:io",
        "//libraries:module-name",
        "//libraries:prim-implementation",
        "//libraries:prim-names",
        "//libraries:prim-types",
        "//libraries:top-level-name",
        "//libraries:variant-info",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/formats:wasm-linker",
        "//libraries/formats:wasm-object-test-helpers",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
        "//libraries/formats:web-assembly-object-writer",
    ],
)

node_test(
    name = "wasm-execution-test",
    size = "small",
    data = [
        ":intermediate-to-wasm-test",
        ":wasi-runner.mjs",
        ":wasm-test-harness.mjs",
    ],
    script = "wasm-execution-test.mjs",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = 0,
)

yaspl_test(
    name = "backend-stress-test",
    size = "small",
    srcs = ["backend-stress-test.yaspl"],
    deps = [
        "//libraries:yunit",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_bootstrap_library(
    name = "mangle-names",
    srcs = ["mangle-names.yaspl"],
    deps = [
        "//libraries:module-name",
        "//libraries:top-level-name",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_bootstrap_library(
    name = "math-operations",
    srcs = ["math-operations.yaspl"],
)

yaspl_bootstrap_library(
    name = "optimize-intermediate",
    srcs = ["optimize-intermediate.yaspl"],
    deps = [
        ":var",
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:module-signature",
        "//libraries:prim-names",
        "//libraries:prim-types",
        "//libraries:top-level-name",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "optimize-intermediate-test",
    size = "small",
    srcs = ["optimize-intermediate-test.yaspl"],
    deps = [
        ":math-operations",
        ":optimize-intermediate",
        ":var",
        "//libraries:intermediate-expression",
        "//libraries:intermediate-language",
        "//libraries:module-name",
        "//libraries:module-signature",
        "//libraries:prim-implementation",
        "//libraries:prim-names",
        "//libraries:prim-types",
        "//libraries:top-level-name",
        "//libraries:types",
        "//libraries:variant-info",
        "//libraries:yunit",
        "//libraries/data:dict",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_bootstrap_library(
    name = "parser",
    srcs = ["parser.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:module-signature",
        "//libraries:module-signature-serialization",
        "//libraries:sexp-parser",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:source-location",
        "//libraries/yaspl/conversions:source-language-parser",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_test(
    name = "parser-test",
    size = "small",
    srcs = ["parser-test.yaspl"],
    deps = [
        ":parser",
        "//libraries:module-name",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/yaspl/languages:source-language",
    ],
)

yaspl_bootstrap_library(
    name = "top-level-object-optimizer",
    srcs = ["top-level-object-optimizer.yaspl"],
    deps = [
        ":top-level-objects",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
        "//libraries/prim-language:simplify-register-language",
    ],
)

yaspl_bootstrap_library(
    name = "top-level-objects-to-x86-64",
    srcs = ["top-level-objects-to-x86-64.yaspl"],
    deps = [
        ":top-level-objects",
        ":x86-64-assembly",
        "//libraries:prim-names",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/prim-language:register-language-compiler",
    ],
)

yaspl_bootstrap_library(
    name = "top-level-objects",
    srcs = ["top-level-objects.yaspl"],
    deps = [
        "//libraries:module-signature",
        "//libraries/data:list",
        "//libraries/prim-language:register-language",
    ],
)

yaspl_bootstrap_library(
    name = "var",
    srcs = ["var.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:numbers",
        "//libraries/data:ordering",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-abi",
    srcs = ["wasm-abi.yaspl"],
    deps = [
        "//libraries/data:list",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-codegen",
    srcs = ["wasm-codegen.yaspl"],
    deps = [
        ":math-operations",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-main-stub",
    srcs = ["wasm-main-stub.yaspl"],
    deps = [
        ":mangle-names",
        ":wasm-abi",
        "//libraries:prim-names",
        "//libraries:top-level-name",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_library(
    name = "wasm-runtime",
    srcs = ["wasm-runtime.yaspl"],
    deps = [
        ":mangle-names",
        ":wasm-abi",
        "//libraries:prim-names",
        "//libraries:top-level-name",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_test(
    name = "wasm-runtime-test",
    size = "small",
    srcs = ["wasm-runtime-test.yaspl"],
    deps = [
        ":mangle-names",
        ":wasm-main-stub",
        ":wasm-runtime",
        "//libraries:module-name",
        "//libraries:prim-implementation",
        "//libraries:prim-names",
        "//libraries:top-level-name",
        "//libraries:types",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:set",
        "//libraries/formats:wasm-object-test-helpers",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_bootstrap_library(
    name = "x86-64-assembly",
    srcs = ["x86-64-assembly.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:set",
    ],
)

yaspl_bootstrap_library(
    name = "x86-64-assembly-printer",
    srcs = ["x86-64-assembly-printer.yaspl"],
    deps = [
        ":x86-64-assembly",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:numbers",
        "//libraries/data:set",
    ],
)

yaspl_bootstrap_library(
    name = "x86-64-runtime",
    srcs = ["x86-64-runtime.yaspl"],
    deps = [
        ":assembly-function",
        ":mangle-names",
        ":x86-64-assembly",
        "//libraries:prim-names",
        "//libraries:system-abi",
        "//libraries:top-level-name",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "x86-64-runtime-test",
    srcs = ["x86-64-runtime-test.yaspl"],
    deps = [
        ":assembly-function",
        ":x86-64-assembly",
        ":x86-64-runtime",
        "//libraries:system-abi",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "x86-64-instruction-assembler",
    srcs = ["x86-64-instruction-assembler.yaspl"],
    deps = [
        ":x86-64-assembly",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

exports_files([
    "wasi-runner.mjs",
    "wasm-test-harness.mjs",
])

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [],
)
