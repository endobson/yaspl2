# YASPL2

YASPL2 is a self-hosted programming language, compiler, linker, and toolchain targeting `x86-64` (Linux, macOS, and an experimental bare-metal/UEFI OS target `yasplos`) and `wasm32` (`WASI`), built with Bazel.

## Repository Layout

- [`bootstrap/`](bootstrap/README.md) — Racket-based bootstrap compiler (`//bootstrap:bootstrapper`) that builds the YASPL compiler, linker, and intermediate-language compilers from source using `@minimal_racket` (see [`bootstrap/README.md`](bootstrap/README.md)).
- [`docs/`](docs/) — Architecture and design documentation (see [`docs/execution-model.md`](docs/execution-model.md) for the runtime value representation, calling conventions, memory management, and backend semantics, and [`docs/yaspl-style-guide.md`](docs/yaspl-style-guide.md) for YASPL module structure, API conventions, and syntax/type gotchas).
- `libraries/` — Self-hosted compiler, linker, assembler, type checker, data structures (`libraries/data/`), `core-language/`, `prim-language/`, `yaspl/` backend/runtime, networking/protocols, and OS code (`libraries/os/`).
- `prebuilt/` — Aliases (`prebuilt/BUILD`) resolving compiler and tool binaries to `prebuilt/saved/` by default, or to `//bootstrap:*` when `--define yaspl_bootstrap=true` is set.
- `tools/` — Bazel aspect tooling (linter, missing/unused dependency analysis, import cleanup, IR validation, module index) and applications (`doc-server`, `gcs-server`, [`live-runtime`](tools/live-runtime/README.md), `web-calculator`, `objdump`, `shell`).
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

## WebAssembly (WASI)

Target `--platforms=//constraints/platforms:wasm32_wasi` to compile `yaspl_library`, `yaspl_binary`, `yaspl_test`, `core_library`, `prim_library`, `prim_binary`, and `binary_test` targets incrementally into relocatable WebAssembly `.o` objects, link them statically into WASI Preview 1 `.wasm` modules, and run them via Node.js (`libraries/yaspl/wasi-runner.mjs` wrapper):

```bash
bazel test --platforms=//constraints/platforms:wasm32_wasi //:all_tests
bazel run --platforms=//constraints/platforms:wasm32_wasi //examples:hello-world
bazel build --platforms=//constraints/platforms:wasm32_wasi --output_groups=wasm //examples:hello-world
bazel build --platforms=//constraints/platforms:wasm32_wasi --output_groups=wasm //libraries/prim-language/examples:factorial
```

(Add `--define yaspl_bootstrap=true` if `prebuilt/saved/` is not populated, or replace `//:all_tests` with `//...` to build and test every Wasm-compatible target in the repository.)

Current Wasm/WASI runtime limitations (see [`docs/execution-model.md`](docs/execution-model.md) for memory layout, runtime details, and cross-backend semantic differences):
- **Limited host/OS primitives:** `open-input-file`, `open-output-file`, `delete-file`, and `make-directory` are supported via `.` and `/` preopens in `libraries/yaspl/wasi-runner.mjs`, while `set_file_or_directory_permissions`, sockets/networking, `ioctl`, `mmap_anon`, stack/memory inspection, and Mach IPC primitives are stubbed as `unreachable` traps. Host-only targets (`bootstrap/`, `meta/`, OCI images, hardware/OS-specific `core_library` targets—`libraries/os/*.core`, `//libraries/yaspl/runtime:initialize-heap`, and `//libraries/yaspl/runtime:fill-stack` along with `//libraries:stack-trace`—x86-64/host-specific `prim_library` targets—`//libraries/yaspl/runtime:read-memory` and `//libraries/yaspl/runtime:variant-descriptor`, which is replaced natively on Wasm by `libraries/yaspl/wasm-runtime.yaspl`—and native-only tests such as `//libraries/yaspl/runtime:fill-stack-test`) are marked `@platforms//cpu:x86_64` and skipped automatically on `wasm32_wasi`.
- **Linear-memory allocator:** uses a monotonic 8-byte-aligned bump allocator over Wasm32 linear memory with no garbage collection.
- **Tail calls required (YASPL):** emitted YASPL `.wasm` binaries (including those linking `core_library` modules) require the WebAssembly Tail Calls proposal (`return_call` / `return_call_indirect`, supported by the hermetic Node.js toolchain); standalone `prim_binary` modules use standard direct calls only.

## Contributing

See [`CONTRIBUTING.md`](CONTRIBUTING.md) for contributor guidelines, including:

- **Pre-PR testing requirements** tiered by change type (so non-compiler and documentation changes skip expensive from-scratch bootstrapped rebuilds and full-repo IR validation)
- **Development workflow with `prebuilt/saved/`** and when to refresh prebuilt binaries
- **Linting, IR validation, and target registration** in `BUILD`
- **Helper scripts** in `scripts/`
- **Updating the `@minimal_racket` toolchain**
