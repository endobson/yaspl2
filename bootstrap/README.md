# YASPL2 Racket Bootstrap Compiler

`bootstrap/` is the seed compiler that breaks the self-hosting cycle in YASPL2. Written in Racket (`@minimal_racket`, currently Racket CS), it compiles and runs the self-hosted YASPL compiler ([`libraries/compiler-main.yaspl`](../libraries/compiler-main.yaspl) and its transitive `yaspl_bootstrap_library` graph) inside Racket to emit the native `x86-64` bootstrap toolchain binaries:

- `//bootstrap:bootstrap_library_compiler` (entry module `library-compiler-main`)
- `//bootstrap:bootstrap_main_stub` (entry module `main-stub-main`)
- `//bootstrap:bootstrap_linker` (entry module `linker-main`)
- `//bootstrap:bootstrap_prim_language_library_compiler` (entry module `prim-language-library-compiler-main`)
- `//bootstrap:bootstrap_core_language_compiler` (entry module `core-language-compiler-main`)

> **Audience & goal:** This document explains the bootstrap pipeline, file/target ownership, subtle Racket module/hygiene invariants, and verification recipes for both human contributors and coding agents.

---

## High-Level Architecture

Bootstrapping happens in three stages across Bazel and Racket:

```text
1. Bazel Compile Time (for-syntax AOT .zo)
   //libraries:compiler_library_files (compiler.src.list + ~140 .yaspl files)
       │   (for_syntax_data + for_syntax_deps = [:compiler, :libraries])
       ▼
   compiler-racketized.rkt ──(phase 1: load-modules → racketize-modules)──▶ compiler-racketized_rkt.zo
       │                                                                    (140 compiler submods importing
       │                                                                     (submod "primitives.rkt" prim),
       │                                                                     shifted to phase 0)
       ▼
2. Bootstrap Binary Generation (gen_bootstrap_*)
   //bootstrap:bootstrapper (bootstrapper-main.rkt → bootstrap-compiler.rkt)
       │   loads precompiled main-fun from compiler-racketized_rkt.zo (zero YASPL compiler parsing!)
       │   passes --source-list <target>.src.list + runtime-sources.list + ABI (linux/osx)
       ▼
   run-compiled-program ──▶ native .o & executable (bootstrap_library_compiler, bootstrap_linker, ...)

3. Self-Hosted Toolchain Routing (prebuilt/BUILD)
   By default:               //prebuilt:* ──▶ prebuilt/saved/*        (fast incremental dev via ./scripts/prebuild-binaries.sh)
   --define yaspl_bootstrap=true: //prebuilt:* ──▶ //bootstrap:*      (full from-scratch bootstrap, used in CI)
```

Before [`compiler-racketized.rkt`](compiler-racketized.rkt), every `bootstrap_binary` genrule re-parsed, typechecked, racketized, and `eval-syntax`-compiled all ~140 compiler `.yaspl` modules on every invocation. Precompiling `//bootstrap:compiler-racketized` once at Bazel build time via `for_syntax_deps` and `for_syntax_data` turns each `bootstrapper` run into a single `run-compiled-program` call on the precompiled `main-fun` closure—and keeps `//libraries:compiler_library_files` out of `bootstrapper`'s runtime runfiles.

---

## Compilation Pipeline Inside Racket

### 1. Bazel Source & File-List Collection

- [`libraries/yaspl.bzl`](../libraries/yaspl.bzl):
  - `yaspl_bootstrap_library` wraps `yaspl_library` and adds `_bootstrap_inner`, generating `<name>.src` (`yaspl_srcs` producing `<name>.src.list`) and `<name>.srcs` (`filegroup` transitively gathering `.yaspl` sources).
  - `yaspl_bootstrap_binary` wraps `yaspl_binary` + `_bootstrap_inner` and exports `<name>_library_files` (`<name>.src` + `<name>.srcs`).
  - `//libraries:compiler_library_files` provides `libraries/compiler.src.list` and all ~140 `.yaspl` files needed by `compiler-main`.
- [`bootstrap/bootstrap.bzl`](bootstrap.bzl): `bootstrap_binary(name, source_files)` creates `gen_<name>`, running `//bootstrap:bootstrapper --source-list <target>.src.list --main <module>-main <linux|osx> <name>.o <name>`. Note the module name convention: `bootstrap_<foo_bar>` maps to `<foo-bar>-main`.

### 2. Reading & Parsing

- [`libraries.rkt`](libraries.rkt) (`load-modules`): Reads S-expressions from every `.yaspl` file path using Racket's `read` (so only a restricted bootstrap YASPL syntax is valid; see [Restricted Bootstrap YASPL Subset](#restricted-bootstrap-yaspl-subset)), parses each into a `module&` AST node via `parse-module`, topologically sorts them, and validates/typechecks each module in dependency order while accumulating `(hash mod-name module-signature)`.
- [`parser.rkt`](parser.rkt) (`parse-module`) and [`parser-structs.rkt`](parser-structs.rkt): Produce immutable AST structs (`module&`, `module-name&`, `exports&`, `partial-imports&`, `full-imports&`, `definition&`, `varargs-definition&`, `define-type&`, expressions, and patterns).

### 3. Topological Sort

- [`topo-sort.rkt`](topo-sort.rkt) (`topo-sort`): Sorts input modules deterministically by `mod-name<?` and runs an immutable DFS over `module&-imports` (skipping `(prim)` and sorting each module's dependency indices numerically) to emit dependencies before dependents. Rejects duplicate module names, missing imported modules, and dependency cycles.

### 4. Validation & Typechecking

- [`validator.rkt`](validator.rkt) (`check-module`, `construct-module-signature`):
  - `check-module` (`ensure-no-free-variables`) verifies all referenced variables are bound and rejects duplicate non-`_` pattern binders (`check-duplicate-bindings`).
  - `construct-module-signature` resolves local and imported types (`parse-type/env`), variant constructors/accessors, function signatures, `define/varargs` (`varargs-signature`), and pattern specs; typechecks all `definitions` (`type-check/block`, `type-check/env`, `unify-types` with explicit parametric type variables); runs pattern exhaustiveness and useless-clause checks (`check-patterns-complete/not-useless`); and returns the module's exported `module-signature`.

### 5. Racketization (YASPL AST → Hygienic Racket Syntax)

- [`racketize/module.rkt`](racketize/module.rkt) (`racketize-module`, `mod-name->racket-mod-name`):
  - Emits one `(module <mod-name> racket/base ...)` syntax object per YASPL module (e.g., `(yaspl parser)` → `yaspl_parser`).
  - **Hygienic identifiers & stack-trace names:** Binds every imported symbol, local binding, variant constructor/accessor, and top-level function via `generate-temporary` / `generate-temporaries`. Top-level definitions are wrapped as `(#%expression (syntax-property (lambda (...) ...) 'inferred-name name))` so Racket CS retains YASPL function names in `object-name` and stack traces.
  - **Deterministic emission:** Sorts `full-imports&` (`values` and `statics`) and `module&-definitions` keys with `symbol<?` so generated syntax and bytecode order are independent of Racket hash iteration order.
  - **Module import modes (`#:submodule-ref?` & `#:primitives-require-spec`):** When `#f` (used by dynamic `run-program`), non-`(prim)` imports reference top-level quoted modules `'<mod-name>`. When `#t` (used for AOT submodules), non-`(prim)` imports emit `#`(submod ".." #,(null-context rkt-name))` so `submod` retains its `racket/base` `require`-transformer binding while the module symbol carries no extra lexical scopes. `(prim)` always resolves to `#`(submod #,prims-require-spec #,(null-context 'prim))`, defaulting to `(file <primitives-path>)` dynamically or `(datum->syntax #f "primitives.rkt")` for AOT submodules.
  - **Variant helper isolation (`#:machine-structs-require-spec`):** Each generated module imports `make-variant-val`, `variant-val-variant-name`, and `variant-val-field-ref` through local `only-in` temporary identifiers and forwards `#:variant-name-id` and `#:variant-field-ref-id` explicitly into `racketize-pattern-match`.
- [`racketize/pattern.rkt`](racketize/pattern.rkt) (`racketize-pattern-match`):
  - Compiles patterns in **direct style** (`if` / `let`) rather than CPS closures.
  - Emits type-specialized checks: `bytes=?` for `bytes-pattern&`, `eqv?` for `byte-pattern&` (covering fixnums and 64-bit bignums), and `eq?` on `(variant-name-id val)` for `abstraction-pattern&`.
  - Skips field reads entirely for `ignore-pattern&` (`_`) and binds `variable-pattern&` directly to its `temp-env` identifier.
  - In `case&`, each clause wraps its fallback continuation in a thunk `(let ([fail (lambda () form)]) ...)` so nested disjunctions don't duplicate failure code; Racket CS `cp0` inlines away 0- and 1-use failure thunks automatically. In `match-def&`, `#'(error 'match)` is passed directly.

### 6. Primitives & Runtime Representation

- [`primitives.rkt`](primitives.rkt) (`define-primitives`, `primitive-module-signature`):
  - Defines both the type signatures (`primitive-module-signature`) and Racket implementations of `(prim)` in one table.
  - `define-primitives` emits a static `(module* prim #f ...)` submodule compiled directly into `primitives_rkt.zo`, prefixing internal bindings as `prim:<name>` + `rename-out` to avoid shadowing `racket/base` and importing `exit-parameter` and `error-sentinal` via `(only-in "machine-structs.rkt" ...)` (avoiding 3D syntax in `panic`).
- [`machine-structs.rkt`](machine-structs.rkt):
  - Defines the runtime variant macros (`make-variant-val`, `variant-val-variant-name`, `variant-val-field-ref`) backed by unboxed immutable vectors `#(tag field ...)`, avoiding wrapper struct allocation and extra field indirection.
  - Defines `error-sentinal` (`exn:fail` struct) and `exit-parameter` used to trap `(panic ...)` inside Racket.

### 7. Precompilation (`compiler-racketized`) vs. Dynamic Execution (`run-program`)

- **AOT precompilation path (used by `bootstrapper`):**
  - [`compiler-racketized.rkt`](compiler-racketized.rkt) (`define-racketized-compiler`): At phase 1 (`for-syntax`), reads `../libraries/compiler.src.list`, calls `load-modules`, generates the 140 compiler submodules via `racketize-modules` with `#:submodule-ref? #t`, `#:machine-structs-require-spec (datum->syntax #f "machine-structs.rkt")`, and `#:primitives-require-spec (datum->syntax #f "primitives.rkt")`, shifts every submodule to phase 0 via `(syntax-shift-phase-level mod -1)`, and exports `main-fun` from `(submod "." compiler-main)`.
  - [`bootstrapper-main.rkt`](bootstrapper-main.rkt) parses `--source-list`, `--main`, and positional args (`<os> <out.o> <out>`) and calls `run-bootstrap-compiler` in [`bootstrap-compiler.rkt`](bootstrap-compiler.rkt).
  - [`bootstrap-compiler.rkt`](bootstrap-compiler.rkt) reads `../libraries/yaspl/runtime/runtime-sources.list` and the target `.src.list`, then runs `(run-compiled-program main-fun ...)` directly with zero compile-time Racketization.
- **Dynamic evaluation path (used by tests):**
  - [`compiler.rkt`](compiler.rkt) exports `run-program`, `run-compiled-program`, `racketize-modules`, and `(struct-out program-result)`.
  - `run-program` creates an isolated `(make-empty-namespace)` per call (attaching `'racket/base`, `machine-structs.rkt`, and `(submod (file <primitives-path>) prim)`), `eval-syntax`-evaluates `racket-modules`, and delegates execution to `run-compiled-program`.
  - `run-compiled-program` merges `#"/binary-path"` + args into NUL-separated bytes, sets up in-memory `stdin`/`stdout`/`stderr` ports, installs an escape continuation via `let/ec` + `exit-parameter`, invokes `main-fun`, and returns a `program-result` (exit code `255` on `error-sentinal?`).

---

## File & Target Map

| File | Bazel Target (`//bootstrap...`) | Role |
| --- | --- | --- |
| [`bootstrap.bzl`](bootstrap.bzl) | — | `bootstrap_binary` Starlark macro (`gen_bootstrap_*` genrules) |
| [`BUILD`](BUILD) | `//bootstrap:gen_bootstrap_*`, `:bootstrapper`, `package_tests` | Defines Racket targets, `bootstrapper`, and the 5 `bootstrap_binary` genrules |
| [`bootstrapper-main.rkt`](bootstrapper-main.rkt) | `:bootstrapper-main`, `:bootstrapper` | CLI entry point parsing `--source-list`, `--main`, and compiler args |
| [`bootstrap-compiler.rkt`](bootstrap-compiler.rkt) | `:bootstrap-compiler` | Feeds runtime + target `.yaspl` paths into `compiler-racketized`'s `main-fun` |
| [`compiler-racketized.rkt`](compiler-racketized.rkt) | `:compiler-racketized` | Phase-1 macro precompiling all ~140 compiler modules to `.zo` (referencing `(submod "primitives.rkt" prim)`) |
| [`compiler.rkt`](compiler.rkt) | `:compiler` | Isolated `run-program`, `run-compiled-program`, and `racketize-modules` |
| [`libraries.rkt`](libraries.rkt) | `:libraries` | Reads `.yaspl` files, runs `parse-module`, `topo-sort`, and `validator` |
| [`parser.rkt`](parser.rkt) | `:parser` | S-expression parser for the bootstrap YASPL subset |
| [`parser-structs.rkt`](parser-structs.rkt) | `:parser-structs` | AST structs emitted by `parser.rkt` |
| [`topo-sort.rkt`](topo-sort.rkt) | `:topo-sort` | Deterministic DFS topological sort ignoring `(prim)` |
| [`validator.rkt`](validator.rkt) | `:validator` | Scope check, type inference/checking, pattern exhaustiveness, signatures |
| [`signature-structs.rkt`](signature-structs.rkt) | `:signature-structs` | Cross-module `module-signature` / `varargs-signature` structs |
| [`type-structs.rkt`](type-structs.rkt) | `:type-structs` | Internal type AST structs for `validator.rkt` |
| [`primitives.rkt`](primitives.rkt) | `:primitives` | `prim` signatures and static `(module* prim #f ...)` submodule (non-3D `#:error`) |
| [`machine-structs.rkt`](machine-structs.rkt) | `:machine-structs` | Runtime unboxed-vector variant macros, `error-sentinal`, `exit-parameter` |
| [`utils.rkt`](utils.rkt) | `:utils` | `hash-copy/immutable` helper |
| [`racketize/BUILD`](racketize/BUILD) | `//bootstrap/racketize:*` | Racketize library & test targets (all `x86_64`-guarded) |
| [`racketize/module.rkt`](racketize/module.rkt) | `//bootstrap/racketize:module` | Compiles validated `module&` ASTs into hygienic Racket modules |
| [`racketize/pattern.rkt`](racketize/pattern.rkt) | `//bootstrap/racketize:pattern` | Direct-style pattern-match syntax compiler |
| [`topo-sort-test.rkt`](topo-sort-test.rkt) | `:topo-sort-test_test` | Unit tests for `topo-sort` determinism, cycles, and errors |
| [`compiler-racketized-test.rkt`](compiler-racketized-test.rkt) | `:compiler-racketized-test_test` | Tests `'inferred-name`, `main-fun`, isolated `run-program`, `prim`, `run-compiled-program`, submodule `.zo` |
| [`racketize/pattern-test.rkt`](racketize/pattern-test.rkt) | `//bootstrap/racketize:pattern-test_test` | Syntax, runtime, and YASPL end-to-end tests for pattern matching |
| [`racketize/module-test.rkt`](racketize/module-test.rkt) | `//bootstrap/racketize:module-test_test` | Tests `symbol<?` hash-key sorting and `generate-temporary` hygiene |

---

## Key Design Invariants & Pitfalls

Keep these invariants intact when changing `bootstrap/`:

1. **Never serialize racketized modules via `syntax->datum` for AOT:**
   Keeping live syntax objects through `for-syntax` + `syntax-shift-phase-level` preserves `generate-temporary` macro scopes (so printed-name collisions like `a1` vs `a` cannot occur) and keeps `#%expression` + `'inferred-name` stack-trace metadata intact.
2. **Never embed 3D syntax in generated Racket code:**
   Compiled `.zo` bytecode cannot marshal live procedures, struct types, or parameters. In [`primitives.rkt`](primitives.rkt), the static `(module* prim #f ...)` submodule imports `exit-parameter` and `error-sentinal` from `"machine-structs.rkt"` directly via `only-in`, and generated modules import variant macros via `only-in` on `machine-structs-require-spec`.
3. **Avoid cross-phase relative `module-path-index` leaks & sandbox paths in AOT submodules:**
   When a phase-1 helper (`compiler.rkt`, `racketize/module.rkt`) constructs a phase-0 submodule for `compiler-racketized.rkt`:
   - Pass `(datum->syntax #f "machine-structs.rkt")` as `#:machine-structs-require-spec` and `(datum->syntax #f "primitives.rkt")` as `#:primitives-require-spec` (never an absolute `define-runtime-path` sandbox path, which breaks relocatability).
   - Reference imported variant bindings (`make-variant-val`, `variant-val-variant-name`, `variant-val-field-ref`) solely through local `only-in` temporary identifiers created inside the generated submodule—never from phase-1 lexical scope of `racketize/module.rkt` / `racketize/pattern.rkt` (otherwise Racket attaches the phase-1 module's `'|expanded module|` path index, failing at runtime when `.zo` runs without phase-1 dependencies).
   - Pass `#:variant-name-id` and `#:variant-field-ref-id` explicitly to `racketize-pattern-match` (they are required keyword arguments so callers cannot accidentally capture phase-1 bindings).
4. **Preserve `racket/base`'s `submod` binding in `quoted-mod-name`:**
   In [`racketize/module.rkt`](racketize/module.rkt), emit `#`(submod ".." #,(null-context rkt-name))` and `#`(submod #,prims-require-spec #,(null-context 'prim))` rather than stripping lexical context from `submod`; Racket's `require` matches `submod` by identifier binding (`free-identifier=?`), whereas `null-context` should only strip scopes from module name symbols.
5. **Keep `target_compatible_with = ["@platforms//cpu:x86_64"]` on every `bootstrap/` and `bootstrap/racketize/` target:**
   `@minimal_racket` only registers x86-64/host Racket toolchains, so omitting this constraint breaks wildcard builds under `--platforms=//constraints/platforms:wasm32_wasi`.
6. **Keep `//bootstrap:machine-structs` and `//bootstrap:primitives` in `//bootstrap/racketize:module`'s `deps`:**
   Even though `racketize/module.rkt` does not `require` `machine-structs.rkt` or `primitives.rkt` at phase 0, dynamic `eval-syntax` callers (`run-program`, `module-test`) rely on `machine-structs-path` (`define-runtime-path "../machine-structs.rkt"`) and `primitives-path` (`define-runtime-path "../primitives.rkt"`) being present in runfiles.
7. **Keep `run-program` namespaces isolated:**
   Always construct a fresh `(make-empty-namespace)` and `namespace-attach-module` `'racket/base`, `machine-structs-path`, and `prim-mod-path` (`(submod (file <primitives-path>) prim)`). Do **not** use `namespace-anchor->empty-namespace`, which shares the host module registry across calls and breaks when multiple tests define the same YASPL module name.

### Restricted Bootstrap YASPL Subset

Code reachable from `//bootstrap:all` is compiled by **both** the Racket bootstrapper and the self-hosted compiler. Check whether a `.yaspl` file is in the bootstrap graph via:

```bash
bazel query 'rdeps(//bootstrap:all, //path/to/pkg:file.yaspl) intersect //bootstrap:all'
```

If non-empty, keep the file compatible with these `bootstrap/` restrictions and semantic differences:

- **Unsupported syntax/features in `bootstrap/`:**
  - Type classes (`define-type-class`, `define-type-class-instance`, `#:constraints` clauses).
  - Export renaming in `(export ...)` (`parser.rkt` only accepts plain symbols).
  - Pattern destructuring in `define` or `lambda` parameter lists (`parser.rkt` only accepts plain symbols; use `case` or `match-define` inside the body instead, as pattern parameters in `lambda` fall through to application parsing and fail with unbound `lambda` / `:`).
  - Primitives outside [`primitives.rkt`](primitives.rkt) (no networking, `try-read-bytes`, threading, WASI primitives, etc.).
- **Semantic differences vs. native x86-64 YASPL:**
  - **Integer arithmetic:** `+`, `-`, `*`, `quotient`, `remainder`, `bitwise-and`, `bitwise-ior`, `logical-shift-left`, `logical-shift-right` run on Racket arbitrary-precision exact integers rather than wrapping 64-bit two's-complement machine words (`logical-shift-right` also uses arithmetic right shift).
  - **File paths:** `open-input-file`, `open-output-file`, `prim-delete-file`, `prim-make-directory`, and `set-file-or-directory-permissions` strip a trailing NUL byte via `(subbytes name 0 (sub1 (bytes-length name)))`.
  - **`panic`:** Invokes `exit-parameter` with an `error-sentinal` exception (reporting exit code `255` in `program-result`).
  - **`current-system-abi-int`:** Returns `1` on `'macosx` and `2` on `'unix`.

---

## Testing, Debugging & Inspection Recipes

### Fast Smoke Checks

```bash
bazel test --build_tests_only --nocache_test_results //bootstrap/... //libraries/os:compression-test_test
bazel build //bootstrap:bootstrapper
bazel build --platforms=//constraints/platforms:wasm32_wasi //bootstrap/...
./scripts/check-exhaustive-tests-and-binaries.sh
```

`check-exhaustive-tests-and-binaries.sh` should print only `//meta:lint-test` and `//meta:validate-ir-test`.

### Full Bootstrapped Verification

Required before submitting changes to `bootstrap/`, compiler/linker/IR passes, `libraries/yaspl.bzl`, or toolchain config (see [`../CONTRIBUTING.md`](../CONTRIBUTING.md)):

```bash
bazel test --keep_going --define yaspl_bootstrap=true //...
bazel build --define yaspl_bootstrap=true //:all_binaries
```

### Inspecting Racket CS Compilation & `.zo` Hygiene

- **View Racket CS `cp0` / schemify output** (useful when checking whether `racketize` idioms optimize cleanly):
  ```bash
  PLT_LINKLET_SHOW_CP0=1 bazel run @minimal_racket//linux/v9.3:bin/racket -- --no-user-path ...
  # Also: PLT_LINKLET_SHOW_SCHEMIFY=1
  ```
- **Verify `compiler-racketized_rkt.zo` portability and runfiles separation:**
  ```bash
  bazel build //bootstrap:bootstrapper
  # Check that compiler-racketized submodules import only relative "machine-structs.rkt", (submod "primitives.rkt" prim), and (submod ".." ...)
  bazel run @minimal_racket//linux/v9.3:bin/racket -- --no-user-path -e '
    (parameterize ([read-accept-compiled #t])
      (define c (call-with-input-file "bazel-bin/bootstrap/compiled/compiler-racketized_rkt.zo" read))
      (for ([sub (in-list (module-compiled-submodules c #t))])
        (printf "~s -> ~s\n" (module-compiled-name sub) (module-compiled-imports sub))))'

  # Verify compile-time compiler sources are NOT staged into bootstrapper runtime runfiles:
  ! grep -F 'compiler.src.list' bazel-bin/bootstrap/bootstrapper.runfiles_manifest
  ```
- **Updating `@minimal_racket`:** See [`../CONTRIBUTING.md`](../CONTRIBUTING.md#updating-the-minimal-racket-toolchain-minimal_racket).
