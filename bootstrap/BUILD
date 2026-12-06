load("@minimal_racket//:racket.bzl", "racket_binary", "racket_library", "racket_test")
load(":bootstrap.bzl", "bootstrap_binary")

package(
    default_visibility = ["//visibility:public"],
)

racket_library(
    name = "parser-structs",
    srcs = ["parser-structs.rkt"],
)

racket_library(
    name = "parser",
    srcs = ["parser.rkt"],
    deps = [
        ":parser-structs",
        ":utils",
    ],
)

racket_library(
    name = "machine-structs",
    srcs = ["machine-structs.rkt"],
)

racket_library(
    name = "signature-structs",
    srcs = ["signature-structs.rkt"],
)

racket_library(
    name = "primitives",
    srcs = ["primitives.rkt"],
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
    deps = [
        ":machine-structs",
        ":parser-structs",
        ":primitives",
        ":topo-sort",
        ":utils",
        "//bootstrap/racketize:module",
        "//bootstrap/racketize:pattern",
    ],
)

racket_library(
    name = "racketize-compiler-main",
    srcs = ["racketize-compiler-main.rkt"],
    deps = [
        ":compiler",
        ":libraries",
        ":primitives",
    ],
)

racket_binary(
    name = "racketize-compiler",
    data = [
        "//libraries:compiler_library_files",
    ],
    main_module = "racketize-compiler-main.rkt",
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
    tools = [":racketize-compiler"],
)

racket_library(
    name = "compiler-racketized",
    srcs = ["compiler-racketized.rkt"],
    deps = [
        ":machine-structs",
    ],
)

racket_library(
    name = "bootstrap-compiler",
    srcs = ["bootstrap-compiler.rkt"],
    deps = [
        ":compiler",
        ":compiler-racketized",
    ],
)

racket_library(
    name = "bootstrapper-main",
    srcs = ["bootstrapper-main.rkt"],
    deps = [
        ":bootstrap-compiler",
    ],
)

racket_binary(
    name = "bootstrapper",
    data = [
        "//libraries/yaspl/runtime:runtime-sources",
        "//libraries/yaspl/runtime:runtime-sources.list",
    ],
    main_module = "bootstrapper-main.rkt",
    deps = [
        ":bootstrapper-main",
    ],
)

racket_library(
    name = "topo-sort",
    srcs = ["topo-sort.rkt"],
    deps = [
        ":parser-structs",
    ],
)

racket_library(
    name = "utils",
    srcs = ["utils.rkt"],
)

racket_library(
    name = "type-structs",
    srcs = ["type-structs.rkt"],
)

racket_library(
    name = "racketize-test",
    srcs = ["racketize-test.rkt"],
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
    deps = [
        ":racketize-test",
    ],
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

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [],
)
