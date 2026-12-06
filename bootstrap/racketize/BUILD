load("@minimal_racket//:racket.bzl", "racket_library", "racket_test")

package(
    default_visibility = ["//visibility:public"],
)

racket_library(
    name = "pattern",
    srcs = ["pattern.rkt"],
    deps = [
        "//bootstrap:machine-structs",
        "//bootstrap:parser-structs",
    ],
)

racket_library(
    name = "module",
    srcs = ["module.rkt"],
    deps = [
        ":pattern",
        "//bootstrap:machine-structs",
        "//bootstrap:parser-structs",
        "//bootstrap:signature-structs",
        "//bootstrap:utils",
    ],
)

racket_library(
    name = "pattern-test",
    srcs = ["pattern-test.rkt"],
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
    deps = [
        ":pattern-test",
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
