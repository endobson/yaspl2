# Contributing to YASPL2

GitHub Actions CI (`.github/workflows/main.yml`) runs full bootstrapped verification on pushes to `master` (and manual `workflow_dispatch`), not automatically on pull requests. Please run the appropriate local checks described below before submitting a PR.

## Development Setup (`prebuilt/saved/`)

By default, aliases in `prebuilt/BUILD` (`library_compiler`, `main_stub`, `linker`, `prim_language_library_compiler`, `core_language_compiler`, `aspect-missing-dependencies`, and `module-index-validator`) resolve to prebuilt binaries in `prebuilt/saved/` (which is gitignored). Using `prebuilt/saved/` avoids running the Racket bootstrapper on incremental builds.

On a fresh checkout, populate `prebuilt/saved/` once:

```bash
./scripts/prebuild-binaries.sh
```

**When to re-run `./scripts/prebuild-binaries.sh`:** Only when `prebuilt/saved/` is missing, or after modifying (or pulling upstream changes to) the compiler, linker, runtime, bootstrapper, or the prebuilt aspect binaries. Do **not** re-run it for ordinary non-compiler PRs.

If you pull upstream changes that add compiler primitives or update the language/compiler without refreshing `prebuilt/saved/`, incremental checks such as `//meta:lint-test` can fail with unbound-value errors until you re-run `./scripts/prebuild-binaries.sh` or pass `--define yaspl_bootstrap=true`.

## Testing Before Submitting a PR

Match your test scope to the files you changed so simple and non-compiler changes stay fast.

### Avoiding Unnecessary Expensive Checks

Two checks in the repository are intentionally expensive:

- **`--define yaspl_bootstrap=true`** switches `prebuilt/BUILD` aliases to `//bootstrap:*`, rebuilding the compilers and linker from scratch via `//bootstrap:bootstrapper` (Racket) and invalidating every YASPL compilation action in the repository.
- **`//meta:validate-ir-test`** (included whenever you run `bazel test //...`) runs `//tools:aspect-ir-validator` (`compile-single-module` plus unreachable-block analysis) on every `.yaspl` module reachable from `//:all_binaries` and `//:all_tests`.

For non-compiler changes, **keep using `prebuilt/saved/`** and **do not run `bazel test //...` or `--define yaspl_bootstrap=true`**.

### Quick-Reference Table

| Change Type | Required Pre-PR Checks | Skip |
| --- | --- | --- |
| 1. Docs & non-code files | Verify links, formatting, and documented paths/commands | All Bazel builds/tests, lint, IR validation, bootstrap |
| 2. Racket-only non-bootstrap utilities (`libraries/os/*.rkt`) | `bazel test //libraries/os:compression-test_test` and build modified `racket_binary` targets | YASPL tests, `//meta:lint-test`, `//meta:validate-ir-test`, bootstrap |
| 3. Non-compiler YASPL code, tools, examples, tests | `bazel test //path/to/pkg:... //meta:lint-test` & `bazel build //path/to/pkg:...` (or `//:all_tests` / `//:all_binaries` for shared libraries) | `--define yaspl_bootstrap=true`, `./scripts/prebuild-binaries.sh`, `//meta:validate-ir-test` (`bazel test //...`) |
| 4. Shared bootstrap libraries (non-compiler logic) | `bazel test //:all_tests //meta:lint-test` and `bazel build //bootstrap:bootstrap_library_compiler` (or affected `//bootstrap:bootstrap_*`) | `--define yaspl_bootstrap=true //...` and `//meta:validate-ir-test` (unless compiler output/IR changes) |
| 5. Compiler, linker, IR/codegen, `prim-language`, `core-language`, runtime, IR validator | `bazel test --keep_going --define yaspl_bootstrap=true //...`, `bazel test --keep_going --platforms=//constraints/platforms:wasm32_wasi --define yaspl_bootstrap=true //...`, and `bazel build --define yaspl_bootstrap=true //:all_binaries` | — (also refresh `./scripts/prebuild-binaries.sh` afterwards) |
| 6. Bootstrapper (`bootstrap/`), `.bzl` rules, `MODULE.bazel`, toolchain | `bazel test --keep_going --define yaspl_bootstrap=true //...` and `bazel test --keep_going --platforms=//constraints/platforms:wasm32_wasi --define yaspl_bootstrap=true //...` | — |

### 1. Documentation and Non-Code Changes

Applies to `README.md`, `CONTRIBUTING.md`, `docs/*.md`, `.github/CODEOWNERS`, `todo-list`, and similar non-code files.

- No Bazel build or test run is needed.
- Verify Markdown formatting, relative links, file paths, script names, and any documented commands.

### 2. Racket-Only Non-Bootstrap Utilities

Applies to Racket code outside `bootstrap/` (such as `libraries/os/*.rkt`).

```bash
bazel test //libraries/os:compression-test_test
bazel build //libraries/os:make-gpt  # or any modified racket_binary targets
```

Skip YASPL tests, `//meta:lint-test`, `//meta:validate-ir-test`, and `--define yaspl_bootstrap=true`.

### 3. Non-Compiler YASPL Libraries, Tools, Examples, and Tests

Applies to non-bootstrap `.yaspl` libraries (such as `libraries/http-server.yaspl`, `libraries/tcp.yaspl`, `libraries/buffered-port.yaspl`, `libraries/protocols/`, `libraries/database/`, `libraries/code-http-server/`, `libraries/os/*.yaspl`), tools and servers (`tools/doc-server/`, `tools/gcs-server/`, `tools/web-calculator/`, `tools/objdump/`, `tools/shell/`, `tools/linter.yaspl`), `examples/`, `web-assembly/`, and unit test files.

Use `prebuilt/saved/` (no `--define yaspl_bootstrap=true`) and **skip** `./scripts/prebuild-binaries.sh` and `//meta:validate-ir-test` (do **not** run `bazel test //...`).

- **Localized / leaf changes** (examples, standalone tools/servers, test-only edits, or libraries with no outside callers):
  ```bash
  bazel test //path/to/pkg:... //meta:lint-test
  bazel build //path/to/pkg:...
  ```
  (If your Bazel cache is already warm, `bazel test //:all_tests //meta:lint-test` is also fast because untouched targets stay cached.)
- **Shared non-compiler library changes** (libraries depended on by other packages or binaries):
  ```bash
  bazel test //:all_tests //meta:lint-test
  bazel build //:all_binaries
  ```
  (Or build just the affected binaries if only a narrow set of targets depends on the library.)

Additional notes:
- If you add or remove packages, tests, or binaries, verify registration with `./scripts/check-exhaustive-tests-and-binaries.sh`.
- If you modify `tools/aspect-missing-dependencies*` or `tools/module-index-validator*` (which are prebuilt via `prebuilt/BUILD`), build those targets directly and refresh `prebuilt/saved/` when testing scripts that invoke them.
- If you modify container packaging (`oci_image` / `pkg_tar` in `tools/doc-server/`, `tools/gcs-server/`, or `tools/web-calculator/`), also build the modified `*-image` target.

### 4. Shared Bootstrap Libraries (Non-Compiler Logic Changes)

Applies to `yaspl_bootstrap_library` targets that are imported by the compiler or linker (such as `libraries/data/*`, `libraries/io.yaspl`, `libraries/formats/*`).

To check whether a source file belongs to the bootstrap dependency graph, query its source file label:

```bash
bazel query 'rdeps(//bootstrap:all, //path/to/pkg:file.yaspl) intersect //bootstrap:all'
```

If this prints empty results, the file is **not** a bootstrap library and Tier 3 applies.

Because the Racket bootstrapper compiles bootstrap libraries under a restricted subset of YASPL (see [`bootstrap/README.md`](bootstrap/README.md)), verify bootstrap compatibility alongside standard tests and linting:

```bash
bazel test //:all_tests //meta:lint-test
bazel build //bootstrap:bootstrap_library_compiler  # or any other affected //bootstrap:bootstrap_* target
```

Still **skip** `--define yaspl_bootstrap=true //...` and `//meta:validate-ir-test` unless the change affects compiler output or IR generation.

### 5. Compiler, Linker, IR/Codegen, Language, Runtime, or IR Validator Changes

Applies to `libraries/compiler*.yaspl`, `libraries/type-*.yaspl`, `libraries/linker*.yaspl`, `libraries/assembler.yaspl`, `libraries/prim-*.yaspl`, `libraries/yaspl/`, `libraries/yaspl/runtime/`, `libraries/prim-language/`, `libraries/core-language/`, and `tools/aspect-ir-validator*`.

While iterating, run targeted tests incrementally using `prebuilt/saved/` (plus `bazel test //meta:validate-ir-test` when modifying lowering, optimization, or register-language passes). Before submitting the PR, run the full bootstrapped test suite and build all binaries from scratch (matching `.github/workflows/main.yml`):

```bash
bazel test --keep_going --define yaspl_bootstrap=true //...
bazel test --keep_going --platforms=//constraints/platforms:wasm32_wasi --define yaspl_bootstrap=true //...
bazel build --define yaspl_bootstrap=true //:all_binaries
```

(Note that `libraries/yaspl/intermediate-to-wasm.yaspl`, `libraries/yaspl/wasm-abi.yaspl`, `libraries/yaspl/wasm-codegen.yaspl`, `libraries/yaspl/wasm-main-stub.yaspl`, `libraries/formats/wasm-linker*.yaspl`, `libraries/formats/web-assembly-object.yaspl`, `libraries/prim-language/prim-to-wasm.yaspl`, and `libraries/core-language/conversions/lower-to-wasm.yaspl` are compiled into the bootstrap `library_compiler`, `main_stub`, `linker`, `prim_language_library_compiler`, and `core_language_compiler` binaries, so changes to them require `--define yaspl_bootstrap=true`—or refreshing `prebuilt/saved/` via `./scripts/prebuild-binaries.sh`—to take effect on `wasm32_wasi` builds.)

See [`docs/execution-model.md`](docs/execution-model.md#cross-backend-semantic-differences) for known Wasm vs. x86-64 semantic differences (bounds checking, narrow integer casts, WASI vs. POSIX errnos, and `panic` behavior).

Refresh `prebuilt/saved/` afterwards so future incremental builds pick up the updated compiler:

```bash
./scripts/prebuild-binaries.sh
```

### 6. Bootstrapper (`bootstrap/`), Bazel Rules (`.bzl`), `MODULE.bazel`, or Toolchain Changes

See [`bootstrap/README.md`](bootstrap/README.md) for the bootstrap compiler architecture, design invariants, and debugging/inspection recipes.

For fast smoke checks while iterating (`--build_tests_only` avoids rebuilding the 5 slow `bootstrap_binary` genrules during Racket unit-test iteration):

```bash
bazel test --build_tests_only //bootstrap/... //libraries/os:compression-test_test
bazel build //bootstrap:bootstrapper
```

Before submitting the PR, run the full bootstrapped test suites (native and Wasm):

```bash
bazel test --keep_going --define yaspl_bootstrap=true //...
bazel test --keep_going --platforms=//constraints/platforms:wasm32_wasi --define yaspl_bootstrap=true //...
```

Note: `cloudbuild/cloudbuild.yaml` uses Bazelisk (via pinned `gcr.io/bazel-public/ubuntu2404`), so Cloud Build automatically uses the Bazel version pinned in `.bazelversion`.

## YASPL Style & API Conventions

See [`docs/yaspl-style-guide.md`](docs/yaspl-style-guide.md) for YASPL module structure, API design conventions (such as fallible `(Maybe ...)` return types over panicking wrappers and avoiding sentinel `Int`s), and common syntax/type-system gotchas (`let`, `match-define`, `panic` kinds, and value vs. pattern exports).

## Linting, IR Validation, and Target Registration

- **`//meta:lint-test`** checks all `.yaspl` modules reachable from `//:all_binaries` and `//:all_tests` for unused imports, unused definitions and local bindings, unused `BUILD` dependencies, unsorted module headers/bindings, and trailing whitespace or missing EOF newlines. Inspect lint output directly with `./scripts/lint-check.sh`.
- **`//meta:validate-ir-test`** runs register-language unreachable-block validation (`//tools:aspect-ir-validator`) across every `.yaspl` module reachable from `//:all_binaries` and `//:all_tests`. Because this compiles and validates IR for the entire repository, reserve it for compiler, IR, and bootstrap PRs.
- **Target registration:** Register new packages in `ALL_PACKAGES` in `BUILD` and add new tests and binaries to each package's `package_tests` (`test_suite`) and `package_binaries` (`filegroup`) targets. Verify registration with:
  ```bash
  ./scripts/check-exhaustive-tests-and-binaries.sh
  ```
  On a clean tree, this script should output only `//meta:lint-test` and `//meta:validate-ir-test`.
- **Non-YASPL test rules in `ALL_PACKAGES`:** Any non-YASPL test target inside a package listed in `ALL_PACKAGES` (such as `sh_test`, `node_test`, `racket_test`, or `binary_test`) must set `testonly = 0` so it can be collected by the package's `testonly = 0` `package_tests` `test_suite`, and its rule kind must be handled by `transitivify_impl` in [`tools/yaspl-transitive-rules.bzl`](tools/yaspl-transitive-rules.bzl) so `//meta:*` aspects traversing `//:all_tests` accept it (`sh_test`, `node_test`, `racket_test`, and `binary_test` are already supported).
- **Host-only `target_compatible_with`:** New x86-64/host-only targets—such as `racket_library`, `racket_binary`, `racket_test`, or `genrule` targets in `bootstrap/` (and subpackages), hardware/OS-specific `core_library` targets (such as `libraries/os/*.core` and `libraries/yaspl/runtime/{initialize-heap,fill-stack}`), x86-64/host-specific `prim_library` targets (`libraries/yaspl/runtime/{read-memory,variant-descriptor}`), or native-only tests—must set `target_compatible_with = ["@platforms//cpu:x86_64"]` so `--platforms=//constraints/platforms:wasm32_wasi //...` skips them cleanly instead of failing toolchain resolution (portable `core_library`, `prim_library`, and `prim_binary` targets build on `wasm32_wasi` by default).

## Helper Scripts (`scripts/`)

- `./scripts/prebuild-binaries.sh` — Bootstrap and copy compiler/tool binaries into `prebuilt/saved/`.
- `./scripts/lint-check.sh` — Build and print `//meta:lint.lint`.
- `./scripts/add-missing-dependencies.sh` — Add missing dependencies to `BUILD` files via `buildozer`.
- `./scripts/clean-up-imports.sh` — Clean up unused imports and dependencies.
- `./scripts/fix-build-files.sh` — Format `BUILD` files with `buildozer` and `buildifier`.
- `./scripts/check-exhaustive-tests-and-binaries.sh` — Verify all tests and binaries are included in `//:all_tests` and `//:all_binaries`.

## Updating the Minimal Racket Toolchain (`@minimal_racket`)

The Racket Bazel rules and version definitions live in [`endobson/minimal-racket`](https://github.com/endobson/minimal-racket), not in this repository. **Do not patch `@minimal_racket` inside `yaspl2`** (for example, via `http_archive(patches = ...)`). Instead:

1. Make the Racket version or rule update in `endobson/minimal-racket` first (see `updating/updating.md` in that repository).
2. In `yaspl2/MODULE.bazel`, update `archive_override(module_name = "minimal_racket", ...)` (`urls`, `strip_prefix`, and SRI `integrity` pointing to `https://github.com/endobson/minimal-racket/archive/<SHA>.tar.gz`). Because `minimal_racket` is loaded via `bazel_dep`, `minimal-racket/MODULE.bazel` supplies the `http_file` entries and toolchain registrations automatically.
3. To test an un-upstreamed `minimal-racket` commit before it lands in `endobson/minimal-racket`, either pass `--override_module=minimal_racket=/path/to/minimal-racket` (optionally with `--lockfile_mode=off` to leave `MODULE.bazel.lock` untouched), or download the archive from your fork as `<SHA>.tar.gz` into a temporary directory and run Bazel with `--distdir=<dir>` to verify the exact upstream `archive_override` URL, `strip_prefix`, and `integrity`.
4. Verify the resolved Racket binary and full bootstrapped test suite:
   ```bash
   bazel run @minimal_racket//linux/v<VER>:bin/racket -- --version
   bazel test --keep_going --define yaspl_bootstrap=true //...
   ```
