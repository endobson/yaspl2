load("@minimal_racket//:racket.bzl", "racket_binary", "racket_library", "racket_test")
load(":bootstrap.bzl", "bootstrap_binary")

package(
    default_visibility = ["//visibility:public"],
)

racket_library(
    name = "parser-structs",
    srcs = ["parser-structs.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

racket_library(
    name = "parser",
    srcs = ["parser.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":parser-structs",
        ":utils",
    ],
)

racket_library(
    name = "machine-structs",
    srcs = ["machine-structs.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

racket_library(
    name = "signature-structs",
    srcs = ["signature-structs.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

racket_library(
    name = "primitives",
    srcs = ["primitives.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":machine-structs",
        ":parser-structs",
        ":signature-structs",
        ":type-structs",
    ],
)

racket_library(
    name = "validator",
    srcs = ["validator.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":parser-structs",
        ":signature-structs",
        ":type-structs",
        ":utils",
    ],
)

racket_library(
    name = "libraries",
    srcs = ["libraries.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":parser",
        ":parser-structs",
        ":primitives",
        ":topo-sort",
        ":validator",
    ],
)

racket_library(
    name = "compiler",
    srcs = ["compiler.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":machine-structs",
        ":parser-structs",
        ":primitives",
        ":topo-sort",
        ":utils",
        "//bootstrap/racketize:module",
    ],
)

racket_library(
    name = "racketize-compiler-main",
    srcs = ["racketize-compiler-main.rkt"],
    data = [
        "//libraries:compiler_library_files",
    ],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":compiler",
        ":libraries",
        ":primitives",
    ],
)

racket_binary(
    name = "racketize-compiler",
    main_module = "racketize-compiler-main.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":racketize-compiler-main",
    ],
)

genrule(
    name = "gen_compiler_racketized",
    srcs = [
        "//libraries:compiler_library_files",
    ],
    outs = ["compiler-racketized.rkt"],
    cmd = "$(execpath :racketize-compiler) $@",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    tools = [":racketize-compiler"],
)

racket_library(
    name = "compiler-racketized",
    srcs = ["compiler-racketized.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":machine-structs",
    ],
)

racket_library(
    name = "bootstrap-compiler",
    srcs = ["bootstrap-compiler.rkt"],
    data = [
        "//libraries/yaspl/runtime:runtime-sources",
        "//libraries/yaspl/runtime:runtime-sources.list",
    ],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":compiler",
        ":compiler-racketized",
    ],
)

racket_library(
    name = "bootstrapper-main",
    srcs = ["bootstrapper-main.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":bootstrap-compiler",
    ],
)

racket_binary(
    name = "bootstrapper",
    main_module = "bootstrapper-main.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":bootstrapper-main",
    ],
)

racket_library(
    name = "topo-sort",
    srcs = ["topo-sort.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":parser-structs",
    ],
)

racket_library(
    name = "utils",
    srcs = ["utils.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

racket_library(
    name = "type-structs",
    srcs = ["type-structs.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
)

bootstrap_binary(
    name = "bootstrap_library_compiler",
    source_files = "//libraries:library-compiler_library_files",
)

bootstrap_binary(
    name = "bootstrap_main_stub",
    source_files = "//libraries:main-stub_library_files",
)

bootstrap_binary(
    name = "bootstrap_linker",
    source_files = "//libraries:linker_library_files",
)

bootstrap_binary(
    name = "bootstrap_prim_language_library_compiler",
    source_files = "//libraries/prim-language:prim-language-library-compiler_library_files",
)

bootstrap_binary(
    name = "bootstrap_core_language_compiler",
    source_files = "//libraries/core-language:compiler_library_files",
)

racket_library(
    name = "topo-sort-test",
    srcs = ["topo-sort-test.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":parser-structs",
        ":topo-sort",
    ],
)

racket_test(
    name = "topo-sort-test_test",
    testonly = 0,
    main_module = "topo-sort-test.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":topo-sort-test",
    ],
)

racket_library(
    name = "racketize-test",
    srcs = ["racketize-test.rkt"],
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":compiler",
        ":libraries",
        ":machine-structs",
        ":parser-structs",
        ":primitives",
    ],
)

racket_test(
    name = "racketize-test_test",
    testonly = 0,
    main_module = "racketize-test.rkt",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    deps = [
        ":racketize-test",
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
