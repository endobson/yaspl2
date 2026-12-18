load("//libraries:yaspl.bzl", "yaspl_library", "yaspl_test")
load("//libraries/core-language:core-language.bzl", "core_library")

package(
    default_visibility = ["//visibility:public"],
)

core_library(
    name = "example-functions",
    srcs = ["example-functions.core"],
)

yaspl_test(
    name = "example-functions-test",
    srcs = ["example-functions-test.yaspl"],
    deps = [
        ":example-functions",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_library(
    name = "runtime-test-helper",
    srcs = ["runtime-test-helper.yaspl"],
)

core_library(
    name = "runtime-test-dep",
    srcs = ["runtime-test-dep.core"],
)

core_library(
    name = "runtime-test-lib",
    srcs = ["runtime-test.core"],
    deps = [
        ":runtime-test-dep",
        ":runtime-test-helper",
    ],
)

yaspl_test(
    name = "runtime-test",
    size = "small",
    srcs = ["runtime-test.yaspl"],
    deps = [
        ":runtime-test-dep",
        ":runtime-test-lib",
        "//libraries:system-abi",
        "//libraries:yunit",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

filegroup(
    name = "package_binaries",
    srcs = [
    ],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)
