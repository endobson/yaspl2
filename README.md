# YASPL2

YASPL2 is a self-hosted programming language, compiler, linker, and toolchain targeting `x86-64` (Linux, macOS, and an experimental bare-metal/UEFI OS target `yasplos`), built with Bazel.

## Repository Layout

- [`bootstrap/`](bootstrap/README.md) — Racket-based bootstrap compiler (`//bootstrap:bootstrapper`) that builds the YASPL compiler, linker, and intermediate-language compilers from source using `@minimal_racket` (see [`bootstrap/README.md`](bootstrap/README.md)).
- [`docs/`](docs/) — Architecture and design documentation (see [`docs/execution-model.md`](docs/execution-model.md) for the runtime value representation, calling conventions, memory management, and backend semantics, and [`docs/yaspl-style-guide.md`](docs/yaspl-style-guide.md) for YASPL module structure, API conventions, and syntax/type gotchas).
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

## Quick Start

`prebuilt/saved/` is gitignored and does not exist in a fresh checkout. Populate it once using the Racket bootstrapper so incremental builds and tests run without rebuilding the compiler from scratch:

```bash
./scripts/prebuild-binaries.sh
bazel test //:all_tests
bazel build //examples:hello-world
```

To build from scratch without `prebuilt/saved/`, pass `--define yaspl_bootstrap=true` to Bazel.

## Contributing

See [`CONTRIBUTING.md`](CONTRIBUTING.md) for contributor guidelines, including:

- **Pre-PR testing requirements** tiered by change type (so non-compiler and documentation changes skip expensive from-scratch bootstrapped rebuilds and full-repo IR validation)
- **Development workflow with `prebuilt/saved/`** and when to refresh prebuilt binaries
- **Linting, IR validation, and target registration** in `BUILD`
- **Helper scripts** in `scripts/`
- **Updating the `@minimal_racket` toolchain**
