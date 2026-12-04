# YASPL2

YASPL2 is a self-hosted programming language, compiler, linker, and toolchain targeting `x86-64` (Linux, macOS, and an experimental bare-metal/UEFI OS target `yasplos`), built with Bazel.

## Repository Layout

- `bootstrap/` — Racket-based bootstrap compiler (`//bootstrap:bootstrapper`) that builds the YASPL compiler, linker, and intermediate-language compilers from source using `@minimal_racket`.
- `libraries/` — Self-hosted compiler, linker, assembler, type checker, data structures (`libraries/data/`), `core-language/`, `prim-language/`, `yaspl/` backend/runtime, networking/protocols, and OS code (`libraries/os/`).
- `prebuilt/` — Aliases (`prebuilt/BUILD`) resolving compiler and tool binaries to `prebuilt/saved/` by default, or to `//bootstrap:*` when `--define yaspl_bootstrap=true` is set.
- `tools/` — Bazel aspect tooling (linter, missing/unused dependency analysis, import cleanup, IR validation, module index) and applications (`doc-server`, `gcs-server`, `web-calculator`, `objdump`, `shell`).
- `meta/` — Repository-wide verification tests (`//meta:lint-test`, `//meta:validate-ir-test`).
- `examples/` — Example YASPL programs (`hello-world`, `wc`, `http-echo-server`, `snake`, etc.).
- `scripts/` — Development and maintenance scripts.
- `constraints/`, `rules/`, `web-assembly/`, `cloudbuild/`, `grammar` — Platform/OS constraints, Bazel rules, WebAssembly experiments, Cloud Build configuration, and language grammar.

## Prerequisites

YASPL2 pins its Bazel version in `.bazelversion` (currently `8.6.0`). All other build dependencies, including Minimal Racket, are fetched by Bazel via `MODULE.bazel`.

- **With Bazelisk (recommended):** Bazelisk reads `.bazelversion` automatically.
- **With the official Bazel installer (Linux, matching `.github/workflows/main.yml`):**
  ```bash
  wget "https://github.com/bazelbuild/bazel/releases/download/8.6.0/bazel-8.6.0-installer-linux-x86_64.sh"
  shasum -c travis/bazel-8.6.0-installer-linux-x86_64.sh.sha256
  chmod u+x bazel-8.6.0-installer-linux-x86_64.sh
  ./bazel-8.6.0-installer-linux-x86_64.sh --user
  ```
  Ensure `$HOME/bin` is on your `PATH`.

Note: `cloudbuild/cloudbuild.yaml` runs Cloud Build with Bazel `8.3.1`, so `MODULE.bazel` must remain compatible with Bazel 8.

## Building and Testing

### Fresh Checkout / Bootstrapped Builds (`--define yaspl_bootstrap=true`)

`prebuilt/saved/` is gitignored and does not exist in a fresh checkout. Running plain `bazel test //...` without `--define yaspl_bootstrap=true` fails until `prebuilt/saved/` is populated.

Run the full CI test suite from scratch using the Racket bootstrapper:

```bash
bazel test --keep_going --define yaspl_bootstrap=true //...
```

(Note that a cold bootstrapped `//...` run takes several minutes.)

For fast smoke checks when testing Racket or bootstrap changes:

```bash
bazel test //libraries/os:compression-test_test
bazel build //bootstrap:bootstrapper
```

### Standard Incremental Development (`prebuilt/saved/`)

To avoid re-running the Racket bootstrapper on every build, populate `prebuilt/saved/` once (and re-run after compiler, linker, or bootstrapper changes):

```bash
./scripts/prebuild-binaries.sh
```

Once `prebuilt/saved/` is populated, standard builds and tests run without extra flags:

```bash
bazel test //...
bazel test //:all_tests
bazel build //...
```

### Linting, IR Validation, and Target Registration

`//meta:lint-test` and `//meta:validate-ir-test` check all targets reachable from `//:all_binaries` and `//:all_tests`. Register new packages, tests, and binaries in `BUILD`, and verify registration with:

```bash
./scripts/check-exhaustive-tests-and-binaries.sh
```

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

## Helper Scripts (`scripts/`)

- `./scripts/prebuild-binaries.sh` — Bootstrap and copy compiler/tool binaries into `prebuilt/saved/`.
- `./scripts/lint-check.sh` — Build and print `//meta:lint.lint`.
- `./scripts/add-missing-dependencies.sh` — Add missing dependencies to `BUILD` files via `buildozer`.
- `./scripts/clean-up-imports.sh` — Clean up unused imports and dependencies.
- `./scripts/fix-build-files.sh` — Format `BUILD` files with `buildozer` and `buildifier`.
- `./scripts/check-exhaustive-tests-and-binaries.sh` — Verify all tests and binaries are included in `//:all_tests` and `//:all_binaries`.
