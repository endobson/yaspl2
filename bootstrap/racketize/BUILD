load("@minimal_racket//:racket.bzl", "racket_library")

package(
    default_visibility = ["//visibility:public"],
)

racket_library(
    name = "pattern",
    srcs = ["pattern.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        "//bootstrap:machine-structs",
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
        "//bootstrap:signature-structs",
        "//bootstrap:utils",
    ],
)
