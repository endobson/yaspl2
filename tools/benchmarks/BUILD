load("//libraries:yaspl.bzl", "yaspl_binary", "yaspl_library", "yaspl_test")

package(
    default_visibility = ["//visibility:public"],
)

yaspl_library(
    name = "workloads",
    srcs = ["workloads.yaspl"],
    deps = [
        "//libraries:compiler_lib",
        "//libraries:module-signature",
        "//libraries:sexp-parser",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:source-location",
        "//libraries/data:tuples",
        "//libraries/yaspl:top-level-objects",
        "//libraries/yaspl/conversions:source-language-parser",
        "//libraries/yaspl/frontend:errors",
    ],
)

yaspl_binary(
    name = "benchmark-main",
    srcs = ["benchmark-main.yaspl"],
    deps = [
        ":workloads",
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//tools:command-line",
    ],
)

yaspl_test(
    name = "benchmark-test",
    size = "small",
    srcs = ["benchmark-test.yaspl"],
    deps = [
        ":workloads",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

sh_test(
    name = "metrics-and-bench-test",
    size = "small",
    srcs = ["metrics-and-bench-test.sh"],
    data = [
        ":benchmark-main",
        "//:scripts/compare-metrics.py",
        "//:scripts/run-benchmarks.py",
        "//tools:aggregate-pipeline-metrics.py",
    ],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = 0,
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":benchmark-main",
    ],
)
