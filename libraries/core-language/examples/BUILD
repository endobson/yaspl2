load("//libraries:yaspl.bzl", "yaspl_test")
load("//libraries/core-language:core-language.bzl", "core_library")

package(
    default_visibility = ["//visibility:public"],
)

core_library(
    name = "example-functions",
    srcs = ["example-functions.core"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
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

filegroup(
    name = "package_binaries",
    srcs = [
    ],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)
