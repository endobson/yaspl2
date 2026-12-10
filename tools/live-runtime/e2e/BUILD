load("//tools/live-runtime:rules.bzl", "node_sh_test")

package(
    default_visibility = ["//visibility:public"],
)

filegroup(
    name = "e2e_harness_files",
    srcs = [
        "harness.mjs",
        "protocol.mjs",
        "run_e2e.sh",
        "//tools/live-runtime:web/protocol.js",
    ] + glob(["tiers/*.mjs"]),
)

node_sh_test(
    name = "e2e_harness_self_test",
    size = "small",
    args = ["--self-test"],
    data = [":e2e_harness_files"],
    script = "run_e2e.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

node_sh_test(
    name = "e2e_tier1_test",
    size = "medium",
    args = [
        "--tier",
        "1",
    ],
    data = [
        ":e2e_harness_files",
        "//tools/live-runtime:live-runtime-server",
    ],
    script = "run_e2e.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

node_sh_test(
    name = "e2e_tier2_test",
    size = "medium",
    args = [
        "--tier",
        "2",
    ],
    data = [
        ":e2e_harness_files",
        "//tools/live-runtime:live-runtime-server",
    ],
    script = "run_e2e.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

node_sh_test(
    name = "e2e_tier3_test",
    size = "medium",
    args = [
        "--tier",
        "3",
    ],
    data = [
        ":e2e_harness_files",
        "//tools/live-runtime:live-runtime-server",
    ],
    script = "run_e2e.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

node_sh_test(
    name = "e2e_tier4_test",
    size = "medium",
    args = [
        "--tier",
        "4",
    ],
    data = [
        ":e2e_harness_files",
        "//tools/live-runtime:live-runtime-server",
    ],
    script = "run_e2e.sh",
    target_compatible_with = ["@platforms//cpu:x86_64"],
    testonly = False,
)

test_suite(
    name = "package_tests",
    testonly = 0,
)

filegroup(
    name = "package_binaries",
    srcs = [],
)
