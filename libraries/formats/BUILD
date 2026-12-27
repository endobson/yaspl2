load("//libraries:yaspl.bzl", "yaspl_bootstrap_library", "yaspl_library", "yaspl_test")

package(
    default_visibility = ["//visibility:public"],
)

yaspl_bootstrap_library(
    name = "elf",
    srcs = ["elf.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
    ],
)

yaspl_bootstrap_library(
    name = "elf-writer",
    srcs = ["elf-writer.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:panic",
        "//libraries:structured-elf",
        "//libraries:structured-native-code",
        "//libraries/data:aligned-bytes",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:indexed-set",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:set",
        "//libraries/data:tuples",
    ],
)

yaspl_library(
    name = "html",
    srcs = ["html.yaspl"],
    deps = [
        ":xml",
        "//libraries/data:join-list",
        "//libraries/data:list",
    ],
)

yaspl_library(
    name = "json",
    srcs = ["json.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "json-test",
    size = "small",
    srcs = ["json-test.yaspl"],
    deps = [
        ":json",
        "//libraries:yunit",
        "//libraries/data:list",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "mach-o",
    srcs = ["mach-o.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:panic",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "mach-o-writer",
    srcs = ["mach-o-writer.yaspl"],
    deps = [
        ":mach-o",
        "//libraries:io",
        "//libraries:panic",
        "//libraries:structured-mach-o",
        "//libraries:structured-native-code",
        "//libraries/data:aligned-bytes",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:indexed-set",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:set",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "pe",
    srcs = ["pe.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries/data:aligned-bytes",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_test(
    name = "pe-test",
    size = "small",
    srcs = ["pe-test.yaspl"],
    deps = [
        ":pe",
        ":pe-writer",
        "//libraries:structured-native-code",
        "//libraries:structured-pe",
        "//libraries:yunit",
        "//libraries/data:aligned-bytes",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_bootstrap_library(
    name = "pe-writer",
    srcs = ["pe-writer.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:structured-native-code",
        "//libraries:structured-pe",
        "//libraries/data:aligned-bytes",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:list-multi-dict",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:set",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "sexp",
    srcs = ["sexp.yaspl"],
    deps = [
        "//libraries/data:list",
        "//libraries/data:source-location",
    ],
)

yaspl_library(
    name = "svg",
    srcs = ["svg.yaspl"],
    deps = [
        ":xml",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-linker",
    srcs = ["wasm-linker.yaspl"],
    deps = [
        ":wasm-linker-emit",
        ":wasm-linker-gc",
        ":wasm-linker-index",
        ":wasm-linker-types",
        ":web-assembly-object",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:list",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-linker-emit",
    srcs = ["wasm-linker-emit.yaspl"],
    deps = [
        ":wasm-linker-types",
        ":web-assembly",
        ":web-assembly-object",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-linker-gc",
    srcs = ["wasm-linker-gc.yaspl"],
    deps = [
        ":wasm-linker-types",
        ":web-assembly",
        ":web-assembly-object",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-linker-index",
    srcs = ["wasm-linker-index.yaspl"],
    deps = [
        ":wasm-linker-types",
        ":web-assembly",
        ":web-assembly-object",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:set",
    ],
)

yaspl_test(
    name = "wasm-linker-test",
    size = "small",
    srcs = ["wasm-linker-test.yaspl"],
    deps = [
        ":wasm-linker",
        ":wasm-object-test-helpers",
        ":web-assembly",
        ":web-assembly-object",
        ":web-assembly-object-writer",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "wasm-linker-types",
    srcs = ["wasm-linker-types.yaspl"],
    deps = [
        ":web-assembly",
        ":web-assembly-object",
        "//libraries/data:bytes",
        "//libraries/data:dict",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:ordering",
        "//libraries/data:set",
        "//libraries/data:tuples",
    ],
)

yaspl_library(
    name = "wasm-object-test-helpers",
    srcs = ["wasm-object-test-helpers.yaspl"],
    deps = [
        ":web-assembly",
        ":web-assembly-object",
        ":web-assembly-object-writer",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
    ],
)

yaspl_bootstrap_library(
    name = "web-assembly",
    srcs = ["web-assembly.yaspl"],
    deps = [
        ":web-assembly-leb128",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:ordering",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "web-assembly-leb128",
    srcs = ["web-assembly-leb128.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "web-assembly-object",
    srcs = ["web-assembly-object.yaspl"],
    deps = [
        ":web-assembly",
        ":web-assembly-leb128",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "web-assembly-object-test",
    size = "small",
    srcs = ["web-assembly-object-test.yaspl"],
    deps = [
        ":web-assembly",
        ":web-assembly-object",
        ":web-assembly-object-writer",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:tuples",
    ],
)

yaspl_bootstrap_library(
    name = "web-assembly-object-writer",
    srcs = ["web-assembly-object-writer.yaspl"],
    deps = [
        ":web-assembly",
        ":web-assembly-object",
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:index-tree",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_test(
    name = "web-assembly-printer-test",
    size = "small",
    srcs = ["web-assembly-printer-test.yaspl"],
    deps = [
        ":web-assembly",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_test(
    name = "web-assembly-test",
    size = "small",
    srcs = ["web-assembly-test.yaspl"],
    deps = [
        ":web-assembly",
        "//libraries:yunit",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:join-list",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:ordering",
        "//libraries/data:tuples",
    ],
)

yaspl_library(
    name = "xml",
    srcs = ["xml.yaspl"],
    deps = [
        "//libraries/data:bytes",
        "//libraries/data:join-list",
        "//libraries/data:list",
    ],
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
)
