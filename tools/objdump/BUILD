load("//libraries:yaspl.bzl", "yaspl_binary", "yaspl_library", "yaspl_test")

package(
    default_visibility = ["//visibility:public"],
)

yaspl_binary(
    name = "objdump",
    srcs = ["objdump.yaspl"],
    deps = [
        ":wasm-objdump",
        "//libraries:io",
        "//libraries:system-abi",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/formats:pe",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_library(
    name = "wasm-objdump",
    srcs = ["wasm-objdump.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
    ],
)

yaspl_test(
    name = "wasm-objdump-test",
    size = "small",
    srcs = ["wasm-objdump-test.yaspl"],
    deps = [
        ":wasm-objdump",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
        "//libraries/formats:web-assembly",
        "//libraries/formats:web-assembly-object",
        "//libraries/formats:web-assembly-object-writer",
    ],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":objdump",
    ],
)
