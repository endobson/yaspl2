load("@minimal_racket//:racket.bzl", "racket_library", "racket_test")

package(
    default_visibility = ["//visibility:public"],
)

racket_library(
    name = "pattern",
    srcs = ["pattern.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        "//bootstrap:parser-structs",
    ],
)

racket_library(
    name = "module",
    srcs = ["module.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":pattern",
        "//bootstrap:machine-structs",
        "//bootstrap:parser-structs",
        "//bootstrap:primitives",
        "//bootstrap:signature-structs",
        "//bootstrap:utils",
    ],
)

racket_library(
    name = "pattern-test",
    srcs = ["pattern-test.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":pattern",
        "//bootstrap:compiler",
        "//bootstrap:libraries",
        "//bootstrap:machine-structs",
        "//bootstrap:parser-structs",
    ],
)

racket_test(
    name = "pattern-test_test",
    testonly = 0,
    main_module = "pattern-test.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":pattern-test",
    ],
)

racket_library(
    name = "module-test",
    srcs = ["module-test.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":module",
        "//bootstrap:parser-structs",
        "//bootstrap:signature-structs",
        "//bootstrap:type-structs",
    ],
)

racket_test(
    name = "module-test_test",
    testonly = 0,
    main_module = "module-test.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":module-test",
    ],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [],
)
