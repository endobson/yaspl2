# YASPL2 Live-Runtime Browser Playground & Static Server

`tools/live-runtime/` implements YASPL2's in-browser WebAssembly playground and deployment stack: the `YSB1` framing protocol and precompiled standard-library packer, the WASI `compiler.wasm` compiler, the browser WASI Preview 1 sandbox and Web Worker runtime, the static playground UI, and the directory-backed HTTP server and OCI image.

In the browser live-runtime architecture, the host (JavaScript/WASI runner) loads a single precompiled standard-library archive (`stdlib.bin`, built for `wasm32_wasi`) alongside `compiler.wasm`. On each user edit, the host sends a framed `CompileRequest` containing the `YSB1` stdlib bundle and the user's YASPL source over `stdin`, and reads a framed `CompileResponse` (diagnostics, module metadata, IR, and linked `.wasm`) from `stdout`. Shipping precompiled `.sig` + `.o` artifacts in a single indexed bundle avoids recompiling ~40 stdlib modules in the browser and lets `compiler.wasm` slice only the transitive dependencies actually imported by the user's program.

---

## Wire Formats

All integer fields and length prefixes are **unsigned 32-bit little-endian integers (`u32_le`)**.

Let `len_bytes` denote a length-prefixed byte sequence:

```text
len_bytes := u32_le(length) || byte[length]
```

Decoders validate every length and offset against the input buffer and reject truncated inputs or any trailing bytes after the final field.

### 1. `YSB1` — YASPL Stdlib Bundle v1

Encoded by `encode-stdlib-bundle` and decoded by `decode-stdlib-bundle-index` / `decode-stdlib-bundle` in [`protocol.yaspl`](protocol.yaspl):

```text
YSB1 :=
  magic         : 4 bytes ("YSB1", 0x59 0x53 0x42 0x31)
  num_modules   : u32_le
  modules[0..num_modules-1]

module[i] :=
  name          : len_bytes      # trimmed module name, e.g. #"(dict)"
  sig_bytes     : len_bytes      # compiled .sig file bytes
  obj_bytes     : len_bytes      # compiled wasm32_wasi .o file bytes
  num_deps      : u32_le
  dep_indices   : u32_le[num_deps]
```

**Invariants enforced on encode and decode:**
- **Header:** Input must be at least 8 bytes and begin with ASCII `"YSB1"`.
- **Strict topological DAG order:** For every module at index `i` (`0 <= i < num_modules`), every dependency index `d` in `dep_indices` must satisfy `0 <= d < i`. This guarantees acyclicity and allows single-pass resolution without forward references.
- **Exact framing:** Every length-prefixed field and `u32_le` must lie within bounds, and the end of `module[num_modules - 1]` must match `(bytes-length input)` with no trailing bytes.

**Zero-copy `ByteSpan` indexing:**
`decode-stdlib-bundle-index` validates the entire `YSB1` frame in a single pass and returns a `StdlibBundleIndex` holding the original raw `Bytes` plus a list of `StdlibModuleSpan` entries whose `sig-span` and `obj-span` are half-open `[start, end)` `ByteSpan` ranges into `raw`. Unselected stdlib modules are never copied onto the heap; callers materialize individual `.sig` or `.o` payloads on demand via `slice-byte-span` (or materialize the whole bundle via `decode-stdlib-bundle`).

Encoders assemble fragments with tail-recursive left-leaning `JoinList` accumulators so `jl->list` flattens in `O(1)` stack space before a single `bytes-append` allocation.

### 2. `CompileRequest`

Sent by the host to `compiler.wasm` on `stdin`; encoded/decoded by `encode-request` / `decode-request`:

```text
CompileRequest :=
  stdlib_bundle : len_bytes      # raw YSB1 bundle bytes
  user_source   : len_bytes      # user YASPL source bytes
```

No trailing bytes are permitted after `user_source`.

### 3. `CompileResponse`

Emitted by `compiler.wasm` on `stdout`; encoded/decoded by `encode-response` / `decode-response`:

```text
CompileResponse :=
  ok            : u8             # 0x00 (failure) or 0x01 (success); other values rejected
  module_name   : len_bytes      # compiled module name
  imports       : len_bytes      # formatted imports metadata
  exports       : len_bytes      # formatted exports metadata
  ir            : len_bytes      # intermediate representation dump
  error         : len_bytes      # diagnostic message (when ok = 0x00)
  wasm          : len_bytes      # linked .wasm binary (when ok = 0x01)
```

No trailing bytes are permitted after `wasm`.

---

## Manifest Format & `pack-stdlib`

`//tools/live-runtime:pack-stdlib` ([`pack-stdlib-main.yaspl`](pack-stdlib-main.yaspl) + [`pack-stdlib.yaspl`](pack-stdlib.yaspl)) packs a `.manifest.sexp` file into a `YSB1` binary:

```bash
pack-stdlib <manifest.sexp> <output.bin>
```

### `.manifest.sexp` Input Format

Each top-level S-expression in the manifest describes one compiled stdlib module using YASPL bytes literals (`#"..."`):

```scheme
(#"path/to/mod.module_name" #"path/to/mod.sig" #"path/to/mod.o" (#"path/to/dep1.sig" #"path/to/dep2.sig"))
```

The four elements of each entry are:
1. `module-name-path` — file containing the module's canonical name (trimmed of leading/trailing ASCII `SP`, `\t`, `\n`, `\r` via `trim-ascii-whitespace`).
2. `sig-path` — path to the compiled `.sig` file (also used as the unique key for resolving dependency edges).
3. `obj-path` — path to the compiled `wasm32_wasi` `.o` object file.
4. `(dep-sig-path ...)` — list of `.sig` paths for the module's direct dependencies.

### Validation & Topological Sorting Guarantees

`pack-stdlib-entries` validates the manifest graph and produces a deterministic `YSB1` bundle:
- **Whitespace & empty-name rejection:** Module names are trimmed of ASCII whitespace; empty names are rejected.
- **Reserved `(prim)` rejection:** A module named `(prim)` is rejected (primitives are built into the compiler).
- **Duplicate detection:** Duplicate `sig-path` entries or duplicate module names are rejected.
- **Dependency hygiene:** Per-module `input-sig-paths` are deduplicated, self-dependencies are rejected, and any dependency `.sig` missing from the manifest is rejected.
- **Deterministic lexicographical Kahn's topological sort:** Ready nodes (in-degree `0`) are maintained in ascending `bytes<` order, yielding a unique, reproducible module order across builds. If any nodes remain with positive in-degree, packing fails with a cycle error listing the stuck module names in sorted order.
- **Sorted dependency indices:** Each module's `dep_indices` are resolved to the sorted bundle indices and emitted in ascending numeric order, satisfying `0 <= dep_idx < current_module_idx`.

---

## Bazel Bundling Rule (`rules.bzl`)

[`rules.bzl`](rules.bzl) defines `yaspl_wasm_stdlib_bundle` and its supporting `_stdlib_module_aspect`:

1. **`wasm_transition` on `deps`:** Every target listed in `yaspl_wasm_stdlib_bundle(deps = [...])` is built under `wasm_transition` (`//constraints/platforms:wasm32_wasi`), even when the user invokes `bazel build` on an `x86-64` host.
2. **`_stdlib_module_aspect`:** Walks `deps` transitively across all `yaspl_library` targets, collecting each module's `yaspl_provider` (`module_name_file`, `signature`, `input_signatures`) and its single `.o` output from `DefaultInfo` into `_StdlibModulesInfo`.
3. **Manifest generation & packing:** `_yaspl_wasm_stdlib_bundle_impl` deduplicates collected modules by `signature.path`, writes `<name>.manifest.sexp`, and runs `//tools/live-runtime:pack-stdlib` (built for `cfg = "exec"`, the host toolchain) with mnemonic `YasplPackStdlib` to produce `<out>` (default `<name>.bin`).

`//tools/live-runtime:stdlib-bundle` in [`BUILD`](BUILD) uses `yaspl_wasm_stdlib_bundle` to package the curated set of Wasm-compatible standard library modules (excluding host-only OS/networking drivers and compiler internals) into `stdlib.bin`.

---

## File & Target Map

| File | Bazel Target (`//tools/live-runtime:...`) | Role |
| --- | --- | --- |
| [`protocol.yaspl`](protocol.yaspl) | `:protocol` | `YSB1`, `CompileRequest`, and `CompileResponse` codecs + zero-copy `StdlibBundleIndex` |
| [`pack-stdlib.yaspl`](pack-stdlib.yaspl) | `:pack-stdlib_lib` | `.manifest.sexp` parser, graph validator, deterministic Kahn's toposort, and `YSB1` packer |
| [`pack-stdlib-main.yaspl`](pack-stdlib-main.yaspl) | `:pack-stdlib` | Host CLI (`pack-stdlib <manifest.sexp> <output.bin>`) |
| [`module-summary.yaspl`](module-summary.yaspl) | `:module-summary` | Human-readable formatters for source imports/exports and typed intermediate exports |
| [`stdlib-loader.yaspl`](stdlib-loader.yaspl) | `:stdlib-loader` | Lazy zero-copy `YSB1` transitive closure loader and collision/integrity validator |
| [`compiler.yaspl`](compiler.yaspl) | `:compiler_lib` | In-memory UTF-8/parse/typecheck/IR/Wasm-codegen/link pipeline (`compile-request->response`) |
| [`compiler-main.yaspl`](compiler-main.yaspl) | `:compiler`, `:compiler-wasm` | WASI stdin→stdout framing entrypoint and `yaspl_wasm_artifact` (`compiler.wasm`) |
| [`live-runtime-server-main.yaspl`](live-runtime-server-main.yaspl) | `:live-runtime-server`, `:live-runtime-image` | Directory-backed static HTTP server (`<ip> <port> <static-dir>`) and layered OCI image (`x86_64`) |
| [`web/index.html`](web/index.html), [`web/styles.css`](web/styles.css) | — | Browser playground HTML/CSS layout (relative asset URLs) |
| [`web/examples.js`](web/examples.js) | — | 6 built-in YASPL playground example programs and default stdin |
| [`web/app.js`](web/app.js) | — | Browser UI entrypoint driving `runtime.js` with streaming output and analysis views |
| [`web/protocol.js`](web/protocol.js) | — | Matching JS `u32_le` `encodeRequest` / `decodeResponse` framing codec for browser/Node hosts |
| [`web/wasi.js`](web/wasi.js) | — | Browser WASI preview1 sandbox with bounded stdout/stderr caps, streaming metadata, and FS errno stubs |
| [`web/worker.js`](web/worker.js) | — | Web Worker message handler (`createWorkerHandler`) with throttled UTF-8 streaming |
| [`web/runtime.js`](web/runtime.js) | — | Promise-based worker lifecycle wrapper (`createWorkerRuntime`) with timeout, cancel, and respawn |
| [`rules.bzl`](rules.bzl) | — | `_stdlib_module_aspect` and `yaspl_wasm_stdlib_bundle` Starlark rule |
| [`BUILD`](BUILD) | `:stdlib-bundle`, `:static-site`, `:static-site-files`, `:package_tests`, `:package_binaries` | Builds `stdlib.bin`, `compiler.wasm`, flat 10-file `static-site.tar`, OCI image, and registers package tests/binaries |
| [`tests/protocol-test.yaspl`](tests/protocol-test.yaspl) | `:protocol-test` | Round-trip, bounds, DAG invariant, and error-path tests for `protocol.yaspl` |
| [`tests/pack-stdlib-test.yaspl`](tests/pack-stdlib-test.yaspl) | `:pack-stdlib-test` | Manifest parsing, validation, tie-breaking toposort, and cycle-rejection tests |
| [`tests/compiler-test.yaspl`](tests/compiler-test.yaspl) | `:compiler-test` | Unit tests for `module-summary`, `stdlib-loader`, and `compile-request->response` |
| [`tests/compiler-wasm-test.mjs`](tests/compiler-wasm-test.mjs) | `:compiler-wasm-test` | End-to-end `node:wasi` integration test driving `compiler.wasm` + `stdlib.bin` via `web/protocol.js` |
| [`tests/wasi-and-worker-test.mjs`](tests/wasi-and-worker-test.mjs) | `:wasi-and-worker-test` | Browser WASI sandbox and Web Worker lifecycle/cancellation tests over `node:worker_threads` |
| [`tests/static-site-and-examples-test.mjs`](tests/static-site-and-examples-test.mjs) | `:static-site-and-examples-test` | Verifies flat 10-file `static-site.tar`, relative URLs, and compiles/runs all 6 built-in examples |
| [`tests/server-test.mjs`](tests/server-test.mjs) | `:server-test` | End-to-end HTTP server test covering all 11 routes, headers, 404s, TCP resilience, and CLI validation |

---

## Building & Testing

```bash
# Run all live-runtime unit, WASI, static-site, and HTTP server tests
bazel test //tools/live-runtime/...

# Run Wasm-compatible live-runtime unit tests under wasm32_wasi
bazel test --platforms=//constraints/platforms:wasm32_wasi //tools/live-runtime/...

# Build the stdlib bundle, compiler.wasm, flat static-site tarball, and OCI image
bazel build //tools/live-runtime:stdlib-bundle //tools/live-runtime:compiler-wasm //tools/live-runtime:static-site //tools/live-runtime:live-runtime-image
```
