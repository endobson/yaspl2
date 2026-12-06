load("//libraries:yaspl.bzl", "yaspl_library", "yaspl_wasm_test")

package(
    default_visibility = ["//visibility:public"],
)

yaspl_library(
    name = "mod-values-lib_lib",
    srcs = ["modules/mod-values-lib.yaspl"],
)

yaspl_library(
    name = "mod-types-lib_lib",
    srcs = ["modules/mod-types-lib.yaspl"],
)

yaspl_library(
    name = "mod-rename-a_lib",
    srcs = ["modules/mod-rename-a.yaspl"],
)

yaspl_library(
    name = "mod-rename-b_lib",
    srcs = ["modules/mod-rename-b.yaspl"],
)

yaspl_library(
    name = "mod-poly-lib_lib",
    srcs = ["modules/mod-poly-lib.yaspl"],
)

yaspl_library(
    name = "mod-chain-base_lib",
    srcs = ["modules/mod-chain-base.yaspl"],
)

yaspl_library(
    name = "mod-chain-mid_lib",
    srcs = ["modules/mod-chain-mid.yaspl"],
    deps = [
        ":mod-chain-base_lib",
    ],
)

yaspl_library(
    name = "mod-diamond-d_lib",
    srcs = ["modules/mod-diamond-d.yaspl"],
)

yaspl_library(
    name = "mod-diamond-b_lib",
    srcs = ["modules/mod-diamond-b.yaspl"],
    deps = [
        ":mod-diamond-d_lib",
    ],
)

yaspl_library(
    name = "mod-diamond-c_lib",
    srcs = ["modules/mod-diamond-c.yaspl"],
    deps = [
        ":mod-diamond-d_lib",
    ],
)

yaspl_library(
    name = "mod-type-rename-lib_lib",
    srcs = ["modules/mod-type-rename-lib.yaspl"],
)

yaspl_library(
    name = "mod-selective-lib_lib",
    srcs = ["modules/mod-selective-lib.yaspl"],
)

yaspl_library(
    name = "mod-poly-multi-lib_lib",
    srcs = ["modules/mod-poly-multi-lib.yaspl"],
    deps = [
        "//libraries/data:tuples",
    ],
)

yaspl_library(
    name = "mod-empty-types-lib_lib",
    srcs = ["modules/mod-empty-types-lib.yaspl"],
)

yaspl_library(
    name = "mod-adt-lib_lib",
    srcs = ["modules/mod-adt-lib.yaspl"],
)

yaspl_library(
    name = "mod-poly-closure-lib_lib",
    srcs = ["modules/mod-poly-closure-lib.yaspl"],
)

yaspl_library(
    name = "bst-lib_lib",
    srcs = ["apps/bst-lib.yaspl"],
    deps = [
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
    ],
)

# Consolidated core language feature tests
yaspl_wasm_test(
    name = "features-arith",
    size = "small",
    srcs = ["features/arith.yaspl"],
    expected_stderr = "",
    expected_stdout = (
        "15\n5\n50\n3\n1\n" +
        "0\n0\n-42\n42\n" +
        "4611686018427387904\n-4611686018427387904\n" +
        "0\n0\n1\n0\n0\n7\n1000000\n7\n" +
        "8\n14\n80\n5\n" +
        "1111100\n" +
        "200\n-56\n0\n255\n-128\n127\n" +
        "50000\n-15536\n65535\n-32768\n" +
        "3000000000\n-1294967296\n1234567890123\n4294967295\n-2147483648\n"
    ),
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-bool",
    size = "small",
    srcs = ["features/bool.yaspl"],
    expected_stderr = "",
    expected_stdout = (
        "one\ntwo\nthree\n" +
        "yes\nno\nTFTFTF\nneg\nzero\nsmall\nlarge\n" +
        "99\n7\npass\nfail\n10\nT\nF\n11\n9\nprinted\n"
    ),
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-bytes",
    size = "small",
    srcs = ["features/bytes.yaspl"],
    expected_stderr = "",
    expected_stdout = (
        "4\nABC!\n66\n" +
        "eq\nneq\n0\n0\neq\nneq\nneq\neq\n" +
        "ell\nworld\n0\nabcd\n" +
        "foo-bar-baz\n0\nxy\n" +
        "0\n255\n6:abcdef\n"
    ),
    stdin = "abcdef",
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-adts",
    size = "small",
    srcs = ["features/adts.yaspl"],
    expected_stderr = "",
    expected_stdout = (
        "25\n24\n30\nR\nG\nB\n" +
        "zero\none\ntwo\nother\nmillion\nother\n" +
        "1\n2\n0\nempty\nother\n" +
        "3\n60\n0\nempty\n" +
        "42\nnone\nerr\n100\n77\n0\n"
    ),
    deps = [
        "//libraries:io",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-closures",
    size = "small",
    srcs = ["features/closures.yaspl"],
    expected_stderr = "",
    expected_stdout = "15\n24\n17\n23\n27\n60\n123\n25\n25\n11\n20\n22\n",
    deps = [
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-recursion",
    size = "small",
    srcs = ["features/recursion.yaspl"],
    expected_stderr = "",
    expected_stdout = "55\neven\nodd\n0\n5000050000\n250000\n100000\n150000\nyes\nodd\n1000\n",
    deps = [
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-io-stdout-stderr-stdin",
    size = "small",
    srcs = ["features/io-stdout-stderr-stdin.yaspl"],
    expected_exit_code = 7,
    expected_stderr = "hello stderr\nerr-msg\n",
    expected_stdout = "hello stdout\n3\nalpha\nbeta\ngamma\nout-msg\ninput payload\nsecond line",
    stdin = "input payload\nsecond line",
    wasm_args = ["alpha", "beta", "gamma"],
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "features-io-exit-255",
    size = "small",
    srcs = ["features/io-exit-255.yaspl"],
    expected_exit_code = 255,
    expected_stderr = "",
    expected_stdout = "",
)

yaspl_wasm_test(
    name = "features-io-empty-stdin-and-args",
    size = "small",
    srcs = ["features/io-empty-stdin-and-args.yaspl"],
    expected_stderr = "",
    expected_stdout = "0\n0\n",
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

# Multi-module compilation and linking tests
yaspl_wasm_test(
    name = "mod-values",
    size = "small",
    srcs = ["modules/mod-values-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "36\n",
    deps = [
        ":mod-values-lib_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-types-patterns",
    size = "small",
    srcs = ["modules/mod-types-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "hello\n",
    deps = [
        ":mod-types-lib_lib",
        "//libraries:io",
    ],
)

yaspl_wasm_test(
    name = "mod-renamed-imports",
    size = "small",
    srcs = ["modules/mod-rename-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "65\n",
    deps = [
        ":mod-rename-a_lib",
        ":mod-rename-b_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-polymorphic",
    size = "small",
    srcs = ["modules/mod-poly-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "ok\n42\n",
    deps = [
        ":mod-poly-lib_lib",
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-poly-multi-inst",
    size = "small",
    srcs = ["modules/mod-poly-multi-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "hi\n9\n",
    deps = [
        ":mod-poly-multi-lib_lib",
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:numbers",
        "//libraries/data:tuples",
    ],
)

yaspl_wasm_test(
    name = "mod-chained",
    size = "small",
    srcs = ["modules/mod-chain-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "42\n",
    deps = [
        ":mod-chain-mid_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-diamond",
    size = "small",
    srcs = ["modules/mod-diamond-a.yaspl"],
    expected_stderr = "",
    expected_stdout = "23\n",
    deps = [
        ":mod-diamond-b_lib",
        ":mod-diamond-c_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-selective-import",
    size = "small",
    srcs = ["modules/mod-selective-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "14\n",
    deps = [
        ":mod-selective-lib_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-type-rename",
    size = "small",
    srcs = ["modules/mod-type-rename-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "88\n",
    deps = [
        ":mod-type-rename-lib_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-empty-types",
    size = "small",
    srcs = ["modules/mod-empty-types-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "0\n",
    deps = [
        ":mod-empty-types-lib_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-adts-patterns",
    size = "small",
    srcs = ["modules/mod-adt-main.yaspl"],
    expected_exit_code = 2,
    expected_stderr = "bad\n",
    expected_stdout = "100\n",
    deps = [
        ":mod-adt-lib_lib",
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "mod-poly-closure",
    size = "small",
    srcs = ["modules/mod-poly-closure-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "42\n",
    deps = [
        ":mod-poly-closure-lib_lib",
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:numbers",
    ],
)

# Application and combination tests
yaspl_wasm_test(
    name = "apps-tailrec-bytes-io",
    size = "small",
    srcs = ["apps/tailrec-bytes-io.yaspl"],
    expected_stderr = "",
    expected_stdout = "0123456789\n",
    deps = [
        "//libraries:io",
    ],
)

yaspl_wasm_test(
    name = "apps-hof-case-match",
    size = "small",
    srcs = ["apps/hof-case-match.yaspl"],
    expected_stderr = "",
    expected_stdout = "30\n",
    deps = [
        "//libraries:io",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-mutual-rec-adt",
    size = "small",
    srcs = ["apps/mutual-rec-adt.yaspl"],
    expected_stderr = "",
    expected_stdout = "15\n",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-stdin-split-fold",
    size = "small",
    srcs = ["apps/stdin-split-fold.yaspl"],
    expected_stderr = "",
    expected_stdout = "60\n",
    stdin = "10,20,30",
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-cli-transform",
    size = "small",
    srcs = ["apps/cli-transform.yaspl"],
    expected_stderr = "",
    expected_stdout = "HELLO YASPL2!",
    stdin = "hello Yaspl2!",
    wasm_args = ["-u", "-n"],
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:list",
    ],
)

yaspl_wasm_test(
    name = "apps-rle",
    size = "small",
    srcs = ["apps/rle.yaspl"],
    expected_stderr = "",
    expected_stdout = "3a3b3c1a\n",
    stdin = "aaabbbccca",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-calc",
    size = "small",
    srcs = ["apps/calc.yaspl"],
    expected_stderr = "",
    expected_stdout = "20\n",
    stdin = "+ * 3 4 - 10 2",
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:either",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-bst-sort",
    size = "small",
    srcs = ["apps/bst-main.yaspl"],
    expected_stderr = "",
    expected_stdout = "1\n3\n4\n5\n8\n9\n",
    deps = [
        ":bst-lib_lib",
        "//libraries:io",
        "//libraries/data:lifted-primitives",
        "//libraries/data:list",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "apps-wc",
    size = "small",
    srcs = ["apps/wc-app.yaspl"],
    expected_stderr = "",
    expected_stdout = "2 5 24\n",
    stdin = "hello world\nfoo bar baz\n",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

# Adversarial and scale regression tests
yaspl_wasm_test(
    name = "adv-scale-leb128-memgrow",
    size = "small",
    srcs = ["adversarial/scale-leb128-memgrow.yaspl"],
    expected_stderr = "",
    expected_stdout = "91\n240\n200000\n65\n255\n66425\n",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-nested-join-case",
    size = "small",
    srcs = ["adversarial/nested-join-case.yaspl"],
    expected_stderr = "",
    expected_stdout = "1\n2\n3\n4\n5\n107\n207\n99\n10\n11\n12\n7\n",
    deps = [
        "//libraries:io",
        "//libraries/data:either",
        "//libraries/data:list",
        "//libraries/data:maybe",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-mixed-variant-indirect-tail",
    size = "small",
    srcs = ["adversarial/mixed-variant-indirect-tail.yaspl"],
    expected_stderr = "",
    expected_stdout = "true\nalpha\n250\n-42\nomega\nlp2\n5\nhello\n5\n200000\n136\n",
    stdin = "hello",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-le-bytes-shifts-divrem",
    size = "small",
    srcs = ["adversarial/le-bytes-shifts-divrem.yaspl"],
    expected_stderr = "",
    expected_stdout = "3\n2\n-3\n2\n9223372036854775807\n1\n205\n171\n254\n255\n120\n86\n52\n18\n0\n255\n255\n255\n",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-heap-multipage-grow",
    size = "small",
    srcs = ["adversarial/heap-multipage-grow.yaspl"],
    expected_stderr = "",
    expected_stdout = "0\n141\n66\n498598\n",
    deps = [
        "//libraries:io",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-io-read-write-slices",
    size = "small",
    srcs = ["adversarial/io-read-write-slices.yaspl"],
    expected_stderr = "",
    expected_stdout = ".HELLO.W\n0\n5\n5\n0\n8\n....HELLO.WORLD.\n",
    stdin = "HELLOWORLD",
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:numbers",
    ],
)

yaspl_wasm_test(
    name = "adv-args-special-chars",
    size = "small",
    srcs = ["adversarial/args-special-chars.yaspl"],
    expected_stderr = "",
    expected_stdout = "5\n0:0:\n1:11:hello world\n2:5:a\tb\nc\n3:7:λ-utf8\n4:8:\"quoted\"\n",
    wasm_args = ["", "hello world", "a\tb\nc", "λ-utf8", "\"quoted\""],
    deps = [
        "//libraries:io",
        "//libraries/data:bytes",
        "//libraries/data:list",
        "//libraries/data:numbers",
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
