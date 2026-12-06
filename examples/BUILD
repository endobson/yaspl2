load("//libraries:yaspl.bzl", "yaspl_binary", "yaspl_wasm_binary", "yaspl_wasm_test")

package(
    default_visibility = ["//visibility:public"],
)

yaspl_binary(
    name = "hello-world",
    srcs = ["hello-world.yaspl"],
    deps = [],
)

yaspl_binary(
    name = "http-echo-server",
    srcs = ["http-echo-server.yaspl"],
    deps = [
        "//libraries:http-server",
        "//libraries:io",
        "//libraries:ip",
        "//libraries:tcp",
        "//libraries/data:bytes",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
        "//libraries/protocols/http:http-response",
        "//libraries/protocols/http:http-responses",
    ],
)

yaspl_binary(
    name = "thread-example",
    srcs = ["thread-example.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:mach",
    ],
)

yaspl_binary(
    name = "true",
    srcs = ["true.yaspl"],
    deps = [],
)

yaspl_binary(
    name = "wc",
    srcs = ["wc.yaspl"],
    deps = [
        "//libraries/data:numbers",
    ],
)

yaspl_binary(
    name = "udp-echo-server",
    srcs = ["udp-echo-server.yaspl"],
    deps = [
        "//libraries:io",
        "//libraries:ip",
        "//libraries:udp",
        "//libraries/data:bytes",
        "//libraries/data:lifted-primitives",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_wasm_binary(
    name = "hello-world-wasm",
    srcs = ["hello-world.yaspl"],
    deps = [],
)

yaspl_wasm_test(
    name = "hello-world-wasm-test",
    size = "small",
    expected_stdout = "hello world\n",
    lib = ":hello-world-wasm_mainlib",
)

yaspl_wasm_binary(
    name = "true-wasm",
    srcs = ["true.yaspl"],
    deps = [],
)

yaspl_wasm_test(
    name = "true-wasm-test",
    size = "small",
    expected_stdout = "",
    lib = ":true-wasm_mainlib",
)

yaspl_wasm_binary(
    name = "wc-wasm",
    srcs = ["wc.yaspl"],
    deps = [
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "wc-wasm-test",
    size = "small",
    expected_stdout = "123",
    lib = ":wc-wasm_mainlib",
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [
        ":hello-world",
        ":hello-world-wasm",
        ":http-echo-server",
        ":thread-example",
        ":true",
        ":true-wasm",
        ":udp-echo-server",
        ":wc",
        ":wc-wasm",
    ],
)
