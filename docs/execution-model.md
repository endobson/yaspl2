# YASPL2 Execution Model

This document describes how YASPL2 programs represent values in memory, pass arguments, manage call stacks and tail calls, allocate memory, interact with OS/WASI runtimes, and differ semantically across execution backends. For the Racket bootstrap compiler internals, see [`../bootstrap/README.md`](../bootstrap/README.md).

---

## Execution Backends Overview

YASPL2 programs run under three distinct backends:

| Aspect | Native x86-64 (`linux-abi` / `osx-abi`) | WebAssembly (`wasm32_wasi`) | Racket Bootstrapper |
| --- | --- | --- | --- |
| **Machine word / value slot** | 64-bit GP register / 8B stack slot | WebAssembly `i64` (pointers in low 32 bits) | Racket tagged value |
| **Integers (`Int`)** | Wrapping 64-bit two's complement | Wrapping 64-bit two's complement (`i64`) | Arbitrary-precision exact integer |
| **0-field variants** | Static 8B `trivial-variant-tlo` in `.rodata` | Static 8B linear-memory singleton | Cached module-level `let` vector |
| **Multi-field variants** | `8 + 8 * N` byte heap object | `8 + 8 * N` byte linear-memory object | Immutable unboxed Racket vector |
| **Closures** | `16 + 8 * F` bytes; code ptr at `[+8]` | `16 + 8 * F` bytes; `table_idx` at `[+8]` | Native Racket `lambda` |
| **Heap / GC** | `mmap_anon` bump allocator (`%r15`); no GC | `memory.grow` bump allocator (`__yaspl_heap_ptr` global); no GC | Racket CS garbage collector |
| **Tail calls** | Direct `jmp` / `jmp *8(%r11)` | Wasm `return_call` / `return_call_indirect` | Native Racket tail recursion |
| **`current-system-abi-int`** | `1` (macOS), `2` (Linux) | `3` (Wasm/WASI) | `1` (`'macosx`), `2` (`'unix`) |

Experimental bare-metal `yasplos-abi` uses the same x86-64 object layout and calling convention as native x86-64, without OS syscall primitives.

---

## Kinds, Types, and Scalar Representations

The type system ([`libraries/types.yaspl`](../libraries/types.yaspl), [`libraries/prim-types.yaspl`](../libraries/prim-types.yaspl)) distinguishes values by **kind**:

- **Pointer / polymorphic values (`*` / `star-kind`):** Heap or static pointers to tagged objects (`Bytes`, ADTs/variants, closures, function types `->`). Polymorphic type variables default to `*`-kind, so every `*`-kinded value fits in a single 64-bit register, stack slot, Wasm `i64`, or variant field.
- **Unboxed primitives (`prim-kind TypeSize`):** Unboxed machine values with bit-width metadata `8`, `16`, `32`, or `64`:
  - Signed/unsigned narrow types: `U8`, `S8` (8-bit); `U16`, `S16` (16-bit); `U32`, `S32` (32-bit); `Int` (`S64`), `U64` (64-bit).
  - Non-variant handles/scalars: `Boolean` (`0` = `#f`, `1` = `#t`, logically negated via `xor 1`), `Void` (`0`), `FileDescriptor`, `MachPort`, `Pointer`.
  - Even narrow `TypeSize` values always occupy a full **64-bit** register/stack/Wasm-`i64`/variant-field slot rather than being packed sub-word.
- **Low-level memory arrays (`memory-kind`):** `Array` types used in `.prim` / `.core` code.

---

## Memory Layouts (Native x86-64 & WebAssembly)

All heap and static YASPL objects (`*`-kind values, `Bytes`, and closures) begin with an 8-byte tagged header word pointing to a **variant descriptor**.

### Variant Descriptors (24 bytes, 256-byte aligned)

```text
+0   : 8B pointer to variant name (Bytes object)
+8   : 8B Int — star_field_count (*-kind pointer fields)
+16  : 8B Int — i64_field_count (prim-kind scalar fields)
```

Every variant constructor emits a `variant-descriptor-constant` ([`source-to-intermediate-language.yaspl`](../libraries/source-to-intermediate-language.yaspl)) aligned to **256 bytes** (`const-fragment` alignment `8` = `2^8` in [`top-level-objects-to-x86-64.yaspl`](../libraries/yaspl/top-level-objects-to-x86-64.yaspl); `p2align = 8` (`2^8`) in [`intermediate-to-wasm.yaspl`](../libraries/yaspl/intermediate-to-wasm.yaspl), laid out by [`wasm-linker.yaspl`](../libraries/formats/wasm-linker.yaspl)).

Because the descriptor address's low 8 bits are guaranteed to be zero, the compiler encodes both the descriptor address and the 0-indexed variant tag (`tag : U8`, `0..255`) into a single 64-bit header word:

```text
header_word = descriptor_addr + tag
```

- **Tag extraction:** `lower-x86-64` reads the low byte at `[ptr + 0]` (`cmpb $tag, (%reg)`); Wasm loads the low tag byte directly at `[ptr + 0]` via `i32.load8_u` / `i64.load8_u`.
- **Runtime reflection:** `get-variant-name`, `get-variant-star-field-count`, and `get-variant-i64-field-count` dereference the descriptor. On Wasm ([`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl)), the header is masked with `-256` (`~0xFF`); on x86-64 ([`variant-descriptor.prim`](../libraries/yaspl/runtime/variant-descriptor.prim)), `yprim_untag_descriptor` currently masks with `-8` (assumes `tag < 8`, though descriptors are 256-byte aligned).

### Algebraic Data Types (Variants)

#### 0-Field Variants (Static Singletons)

Variants with zero fields (such as `(empty)`, `(nothing)`, `(equal-to)`, `(less-than)`, `(greater-than)`, or register enums) are **never heap-allocated** when constructed normally:

```text
trivial-variant-tlo / trivial-variant-constant (8 bytes, 8-byte aligned, read-only):
+0   : descriptor_addr + tag
```

1. [`source-to-intermediate-language.yaspl`](../libraries/source-to-intermediate-language.yaspl) emits a `trivial-variant-constant` and marks the constructor `zero-arg-constant-inlineable-function` in module signatures.
2. [`optimize-intermediate.yaspl`](../libraries/yaspl/optimize-intermediate.yaspl) inlines direct constructor calls (even across module boundaries) to `global-var-expr`, lowering to a single static pointer load (`lea ..._const(%rip), %reg` on x86-64; `i64.const <addr>` on Wasm).
3. Indirect first-class calls to the 0-arg constructor function also return the same static singleton pointer.

#### Multi-Field Variants (≥ 1 Field, GC-Ready Field Permutation)

```text
Heap-allocated variant (8 + 8 * N bytes, 8-byte aligned):
+0            : descriptor_addr + tag
+8            : * field 0        \
...                              | star_field_count pointer slots
+8 * S        : * field (S-1)    /
+8 * (S + 1)  : prim field 0     \
...                              | i64_field_count unboxed scalar slots
+8 * N        : prim field (P-1) /
```

During datatype expansion, [`compute-field-order`](../libraries/yaspl/conversions/expand-datatypes.yaspl) permutes source declaration field order so **all `*`-kind pointer fields precede all `prim`-kind scalar fields**, matching the counts in the descriptor so a future tracing GC can scan pointers without per-field bitmaps. Every field slot is 8 bytes regardless of whether its type is `U8`, `Boolean`, `Int`, or `*`.

### `Bytes`

```text
Bytes object (16 + align_up_8(len) bytes on heap, or 16 + len bytes in .rodata/static data):
+0            : &yprim_bytes_variant_descriptor (+ tag 0)
+8            : len (Int, number of valid data bytes)
+16 .. +16+len-1 : raw byte payload
```

- Byte literals compile to static `bytes-constant` / `bytes-tlo` entries ([`top-level-objects-to-x86-64.yaspl`](../libraries/yaspl/top-level-objects-to-x86-64.yaspl)).
- `(make-bytes len)` allocates `16 + len` (rounded up to 8 bytes) and zero-fills the payload (`rep stosb` on x86-64; guaranteed zero-initialized linear memory pages on Wasm).
- `bytes_variant_descriptor` reports `name = #"bytes"`, `star_field_count = 0`, `i64_field_count = 0` ([`prim-implementation.yaspl`](../libraries/prim-implementation.yaspl)).

### Closures and Devirtualization

Every YASPL function call in source syntax conceptually goes through a closure pointer, even for top-level functions:

```text
Trivial (0-free-variable) closure (static 16 bytes):
+0   : &yprim_trivial_closure_variant_descriptor
+8   : code address (x86-64) OR indirect function table index (Wasm)

Heap-allocated closure (16 + 8 * F bytes):
+0   : 0 (x86-64) OR &yprim_trivial_closure_variant_descriptor (Wasm)
+8   : code address (x86-64) OR indirect function table index (Wasm)
+16 + 8*i : captured free variable i (0 <= i < F)
```

- **Devirtualization:** [`optimize-intermediate.yaspl`](../libraries/yaspl/optimize-intermediate.yaspl) tracks `closure-constant` symbols (`known-functions` in module signatures) across `global-var-expr` and `let` bindings, rewriting `call-closure-expr` to a direct `call-function-expr` whenever the target function is statically known.

---

## Calling Conventions, Stack Frames, and Tail Calls

### Native x86-64

Register usage is defined in [`lower-x86-64.yaspl`](../libraries/prim-language/lower-x86-64.yaspl):

| Registers | Role | Notes |
| --- | --- | --- |
| `%rdi`, `%rsi`, `%rdx`, `%rcx`, `%r8`, `%r9` | First 6 call arguments | Matches System V order; extra args (≥ 7) spill below `%rsp` |
| `%rax` | Return value | Also scratch for `idivq` / `yprim_heap_allocate` input & output |
| `%r11` | Incoming closure pointer | Callee entry block loads free var `i` from `16+8*i(%r11)` |
| `%rbx`, `%r12`, `%r13` | Callee-saved temporaries | Saved/restored around every function via fresh virtual vars |
| `%rax`, `%rcx`, `%rdx`, `%rdi`, `%rsi`, `%r8`–`%r11` | Caller-saved temporaries | 12 allocatable registers total (`rax`–`rdx`, `rsi`, `rdi`, `r8`–`r13`) |
| `%rsp` | Stack pointer | Restored to `%rbp` on return/tail-call when modified |
| `%rbp` | Frame pointer | Linked list terminated by `0` at `_start` for `fill_stack` |
| `%r14` | Thread control block (TCB) | `[%r14+0]` holds current 2 MiB heap chunk limit |
| `%r15` | Heap bump pointer | Incremented monotonically on allocation |

#### Function Frames, Overflow Arguments, and Unbounded Tail Calls

1. **Prologue & Epilogue** ([`color-lowered-register-language.yaspl`](../libraries/prim-language/color-lowered-register-language.yaspl), [`simplify-assigned-register-language-x86-64.yaspl`](../libraries/prim-language/simplify-assigned-register-language-x86-64.yaspl), [`chained-register-language-to-x86-64.yaspl`](../libraries/prim-language/chained-register-language-to-x86-64.yaspl)):
   ```asm
   push %rbp
   mov  %rsp, %rbp
   sub  $(8 * frame_slots), %rsp   ; omitted when frame_slots == 0
   ```
   Here `frame_slots` covers spilled temporaries plus `max(0, max(own_args, max_tail_call_args) - 6)` slots for stack-passed overflow arguments. On return, if `%rsp` was never modified in the function body, the redundant `mov %rbp, %rsp` is stripped before `pop %rbp; ret`.
2. **Non-standard Overflow Argument Slots (>6 Arguments):**
   Unlike C's caller-pushed stack arguments above the return address, YASPL passes argument `6 + i` **below** `%rsp` directly into the callee's frame slot `[callee_rbp - 8 * (i + 1)]`:
   - **Non-tail call (`block-call`):** stores argument `6 + i` at `[%rsp - 8 * (3 + i)]` (skipping the 16 bytes that `call` + `push %rbp` will push), so after the callee pushes `%rbp`, those writes land cleanly at `[%rbp - 8 * (i + 1)]`.
   - **Tail call (`tail-call`):** resets `%rsp` to `%rbp`, stores overflow argument `6 + i` at `[%rsp - 8 * (1 + i)]` (safe because the frame allocated enough slots for `max_tail_call_args`), restores callee-saved registers, pops `%rbp`, and jumps (`jmp f` or `jmp *8(%r11)`). Because both `block-call` and `tail-call` write overflow arguments below `%rsp` (and `tail-call` resets `%rsp` before restoring callee-saved registers), writes past `%rsp - 128` fall outside the System V red zone under POSIX signals, and hardware interrupts on `yasplos` can clobber memory immediately below `%rsp`.
3. **Direct Self-Tail-Call Loop Conversion:** [`optimize-self-tail-calls`](../libraries/prim-language/simplify-register-language.yaspl) rewrites direct self tail-calls (with 0 free variables) into intra-function basic-block `jump`s back to the entry block, avoiding prologue/epilogue execution entirely.

### WebAssembly (`wasm32_wasi`)

- **Calling convention** ([`intermediate-to-wasm.yaspl`](../libraries/yaspl/intermediate-to-wasm.yaspl), [`wasm-codegen.yaspl`](../libraries/yaspl/wasm-codegen.yaspl), [`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl), [`wasm-linker.yaspl`](../libraries/formats/wasm-linker.yaspl)): Every YASPL function of source arity `N` has Wasm signature `(param i64 x N, param i64 clos_ptr) -> (result i64)`. Compiled module objects intern referenced closure types on demand via `TypeTable` in [`wasm-codegen.yaspl`](../libraries/yaspl/wasm-codegen.yaspl) (while [`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl) and [`wasm-main-stub.yaspl`](../libraries/yaspl/wasm-main-stub.yaspl) emit fixed WASI types `0..6` followed by closure types `7 + N` via `build-types-for-max-arity` in [`wasm-abi.yaspl`](../libraries/yaspl/wasm-abi.yaspl)), before linker type deduplication and assignment per linked executable.
  - Direct calls (`call-function-expr`) pass `0` for `clos_ptr` and emit `call` or `return_call`.
  - Indirect calls (`call-closure-expr`) pass `clos_ptr`, load `table_idx` from `[clos_ptr + 8]`, and emit `call_indirect` or `return_call_indirect`. The indirect function table starts at index `1` so slot `0` remains a null sentinel (`unreachable` / trap on invalid indirect call). (Emitted modules require the **WebAssembly Tail Calls** proposal.)
  - Functions with free variables load `[clos_ptr + 16 + 8*i]` into Wasm locals in their entry sequence.
- **`prim-language` calling convention** ([`prim-to-wasm.yaspl`](../libraries/prim-language/prim-to-wasm.yaspl)): Lowers structured `prim-language` directly to relocatable `WasmObject` `.o` files using a plain direct-call ABI `(param i64 x N) -> (result i64)` with raw unmangled function symbols, no `clos_ptr`, no `__indirect_function_table`, and no tail-call instructions.
- **`core-language` calling convention** ([`lower-to-wasm.yaspl`](../libraries/core-language/conversions/lower-to-wasm.yaspl)): Lowers structured `lifted-values-language` directly to relocatable `WasmObject` `.o` files matching YASPL's closure ABI `(param i64 x N, param i64 clos_ptr) -> (result i64)` (interned on demand via `TypeTable` in [`wasm-codegen.yaspl`](../libraries/yaspl/wasm-codegen.yaspl) before linker deduplication), emitting 16-byte trivial `closure-constant`s, 16-byte-header `bytes-constant`s, and aligned zero-initialized `.bss.*` `mutable-data-constant` segments so `.core` `.o` files link seamlessly alongside `.yaspl` `.o` files.

---

## Control Flow, Pattern Matching, and Join Points

1. **Pattern matrix compilation** ([`expand-patterns.yaspl`](../libraries/yaspl/conversions/expand-patterns.yaspl)):
   Source `case` expressions compile into nested `variant-case-expr`, `int-case-expr`, and `bytes-case-expr` nodes with `join-point-expr` / `join-expr` failure continuations (lowering to basic-block jumps on x86-64 and nested Wasm `block`/`br` depths).
2. **Variant tag dispatch:**
   - **x86-64** ([`chained-register-language-to-x86-64.yaspl`](../libraries/prim-language/chained-register-language-to-x86-64.yaspl)): emits `cmpb $tag, (%reg); jne fail`. The final exhaustive clause (when all tags are covered and there is no default) omits the tag check.
   - **Wasm** ([`intermediate-to-wasm.yaspl`](../libraries/yaspl/intermediate-to-wasm.yaspl)): loads the tag byte directly via `load8-u-i32-inst` / `load8-u-i64-inst` (without an explicit `& 255` mask). Uses `br_table` (via `load8-u-i32-inst`, subtracting `min-tag` when non-zero) when there are `>= 4` clauses; for 1 clause with a default uses `load8-u-i32-inst`; and for 2–3 clauses loads via `load8-u-i64-inst` into a local and cascades `if/else` comparisons (skipping the tag load on the final exhaustive clause in the 1–3 clause paths).
3. **`Bytes` literal matching (`bytes-case`):**
   - **x86-64** ([`intermediate-to-register.yaspl`](../libraries/yaspl/intermediate-to-register.yaspl)): compares `16 + literal_len` bytes starting at offset `+0` (descriptor pointer + 8B length + payload) via `repe cmpsb`. Comparing from `+0` avoids branching on length separately because mismatched lengths fail at byte `8..15`.
   - **Wasm** ([`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl)): invokes runtime helper `__yaspl_bytes_eq`, which fast-paths pointer equality (`a == b`), checks lengths at `[+8]`, and loops byte-by-byte at `[+16]`.
4. **Match failure / `halt`:** Emits `ud2` on x86-64 and `unreachable` on Wasm.

---

## Memory Allocation, Startup, and OS/WASI Boundaries

### Native x86-64 Runtime ([`x86-64-runtime.yaspl`](../libraries/yaspl/x86-64-runtime.yaspl))

1. **Heap initialization (`_start` / `start` -> `start_break`):**
   - Calls `initialize_heap` ([`initialize-heap.core`](../libraries/yaspl/runtime/initialize-heap.core)), which invokes `mmap_anon` to reserve one large anonymous `RWX` (`PROT_READ | PROT_WRITE | PROT_EXEC`) region: **4 GiB** (`#x800 * #x200000`) on Linux, **16 GiB** (`#x2000 * #x200000`) on macOS.
   - Sets `%r15 = heap_base` (bump pointer), reserves an 8-byte TCB slot on the stack holding `heap_base + 2 MiB`, and points `%r14` at that TCB slot.
2. **Allocator (`yprim_heap_allocate`):**
   - Uses a custom **register-preserving subroutine ABI** (all caller-saved registers stay intact; request size enters in `%rax`, allocated pointer returns in `%rax`):
     ```asm
     yprim_heap_allocate:
       xadd   %rax, %r15        ; rax = old_r15 (returned ptr), r15 = old_r15 + size
       cmp    %r15, (%r14)      ; still below current 2 MiB limit?
       jbe    yprim_heap_allocate_slow
       ret
     ```
   - On the slow path, `(%r14)` advances past `size` rounded up to a `2 MiB` boundary (`#x200000`) and jumps back to retry within the pre-mapped region. There is no garbage collector and no bounds trap if the initial `mmap_anon` reservation is exceeded.
3. **Startup and arguments:**
   - Walks the OS stack's NUL-terminated `argv` strings twice to pack them into a single NUL-delimited `Bytes` object (`argv[0]\0argv[1]\0...`).
   - Clears `%rbp = 0` (sentry for `fill_stack` in [`fill-stack.core`](../libraries/yaspl/runtime/fill-stack.core)), invokes `main(args, 0, 1, 2)` via its closure (`call *8(%r11)`), and issues an OS `exit` syscall (`0x3c` Linux / `0x2000001` macOS) with `%rax`.

### WebAssembly Runtime ([`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl), [`wasm-abi.yaspl`](../libraries/yaspl/wasm-abi.yaspl), [`wasm-main-stub.yaspl`](../libraries/yaspl/wasm-main-stub.yaspl), [`wasm-linker.yaspl`](../libraries/formats/wasm-linker.yaspl))

1. **Per-object compilation & linking pipeline:**
   - Each module is compiled by `library-compiler` ([`intermediate-to-wasm.yaspl`](../libraries/yaspl/intermediate-to-wasm.yaspl)) into a standalone relocatable WebAssembly `.o` file using standard `linking` v2 metadata and `reloc.CODE` / `reloc.DATA` sections ([`web-assembly-object.yaspl`](../libraries/formats/web-assembly-object.yaspl)).
   - `core_library` ([`lower-to-wasm.yaspl`](../libraries/core-language/conversions/lower-to-wasm.yaspl)) also compiles directly from structured `lifted-values-language` into Linking v2 relocatable `.o` files (bypassing `register-language`).
   - `//libraries/yaspl/runtime:wasm-runtime` ([`gen-wasm-runtime-main.yaspl`](../libraries/yaspl/runtime/gen-wasm-runtime-main.yaspl)) precompiles two shared relocatable `.o` objects via `yaspl_wasm_toolchain.runtime_objects`: the runtime `.o` ([`wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl): WASI Preview 1 I/O & FS imports, `__yaspl_alloc`/`__yaspl_bytes_eq`/`__yaspl_cstr_len`/`__yaspl_init_preopens`, mutable globals `__yaspl_heap_ptr`/`__yaspl_cwd_preopen_fd`/`__yaspl_root_preopen_fd`, and all 58 prim functions/closures) and the compiled `prim-intermediate-module` `.o` ([`prim-implementation.yaspl`](../libraries/prim-implementation.yaspl)).
   - `main-stub` ([`wasm-main-stub.yaspl`](../libraries/yaspl/wasm-main-stub.yaspl)) emits a small 1-function relocatable `_start` `.o` object importing `proc_exit`/`args_sizes_get`/`args_get`, `__yaspl_alloc`, `yprim_make_bytes`, and `__yaspl_heap_ptr`, initializing `__yaspl_heap_ptr = __heap_base`, and calling `main(args_bytes, 0, 1, 2, main_closure_addr)`.
   - `prim_library` and `prim_binary` ([`prim-to-wasm.yaspl`](../libraries/prim-language/prim-to-wasm.yaspl)) compile directly from structured `prim-language` into Linking v2 relocatable `.o` files (bypassing `register-language`). Standalone `prim_binary` modules synthesize a minimal exported `_start : () -> ()` calling WASI `args_sizes_get(0, 4)`, `main(argc)`, and `proc_exit`, and lower `exit-syscall` / `write-syscall` directly to `proc_exit` / `fd_write` via the `[0 .. 19]` scratch region (passing raw linear-memory addresses to `fd_write`, with no `+16` `Bytes` header). In [`prim-language.bzl`](../libraries/prim-language/prim-language.bzl), `prim_binary` links `.o` to `.wasm` (exposed via `--output_groups=wasm`) and emits a Node.js wrapper invoking [`wasi-runner.mjs`](../libraries/yaspl/wasi-runner.mjs) so `binary_test` executes it directly.
   - `linker` ([`wasm-linker.yaspl`](../libraries/formats/wasm-linker.yaspl), plus [`wasm-linker-types.yaspl`](../libraries/formats/wasm-linker-types.yaspl), [`wasm-linker-index.yaspl`](../libraries/formats/wasm-linker-index.yaspl), [`wasm-linker-gc.yaspl`](../libraries/formats/wasm-linker-gc.yaspl), [`wasm-linker-emit.yaspl`](../libraries/formats/wasm-linker-emit.yaspl)) performs relocation-driven symbol resolution and unreachable section/function/global/type GC across `.o` files (stripping unused filesystem WASI imports and preopen globals from non-filesystem binaries), omits the Table section when no indirect table slots are used and no object imports a table (and omits the Element section when empty), assigns deduplicated types and indirect call table slots (starting at index `1`, reserving slot `0` as a null sentinel), lays out initialized data segments from offset `1024` in descending `p2align` order followed by relocation-free all-zero (`.bss.*` or zero-only) segments in descending `p2align` order (omitting those zero-only segments from the Data section while still reserving their linear-memory addresses, and splitting active Data segments across alignment gaps `> 16` bytes), defines `__heap_base`, and emits the final `.wasm` binary.
2. **Linear memory map:**
   ```text
   [0 .. 19]             : WASI iovec / args_sizes_get / nwritten scratch (5 x 4B i32)
   [20 .. 31]            : WASI prestat struct and dir-name scratch (12 bytes)
   [1024 .. __heap_base) : Static constant data (Bytes, 256B-aligned descriptors,
                           trivial variants, trivial closures, and core-language .bss.*
                           mutable globals), laid out by wasm-linker
   [__heap_base ..)      : Monotonic 8-byte-aligned bump-allocated heap
   ```
3. **Allocator (`alloc`):**
   - Traps with `unreachable` if `size < 0`, `size > 4 GiB`, `heap_ptr >=u 4 GiB`, or `new_end >u 4 GiB` (preventing `alloc(0)` wraparound to address `0`), aligns `size` up to 8 bytes, advances mutable global `__yaspl_heap_ptr` (initialized in `_start` from `__heap_base`), and calls `memory.grow` as needed (trapping on OOM). No GC.
4. **Startup and WASI imports:**
   - Imports `fd_write`, `fd_read`, `proc_exit`, `args_sizes_get`, `args_get`, `fd_close`, `fd_prestat_get`, `fd_prestat_dir_name`, `path_open`, `path_unlink_file`, and `path_create_directory` from `wasi_snapshot_preview1`; `fd_prestat_get`, `fd_prestat_dir_name`, and the `path_*` imports are only retained in the linked binary when filesystem path primitives (and thus `__yaspl_init_preopens`) are reachable.
   - `_start` initializes `__yaspl_heap_ptr = __heap_base`, queries `args_sizes_get`/`args_get` to build the NUL-delimited `args` `Bytes`, calls `main(args_bytes, 0, 1, 2, main_closure_addr)`, and passes the returned `i64` exit code to `proc_exit`.
   - On first filesystem path resolution, `__yaspl_init_preopens` checks whether `__yaspl_cwd_preopen_fd` / `__yaspl_root_preopen_fd` still hold `-2` and discovers cwd (`"."`, `".\0"`, `"./"`, `"./\0"`) and root (`"/"`, `"/\0"`) preopen fds (setting `-1` when no matching preopen is provided).
   - Unsupported host primitives (`set_file_or_directory_permissions`, sockets, `ioctl`, `mmap_anon`, `read_memory`, `get_frame_pointer`, Mach IPC) trap with `unreachable`.

---

## Performance Implications, Backend Differences & Syntax Gotchas

### Performance Considerations

- **0-field singletons vs. multi-field allocations:** Returning `(empty)`, `(nothing)`, or `Ordering` constants has zero heap cost, whereas any ≥ 1-field variant (including temporary tuple wrappers in `(case (tuple2 x y) ...)`) permanently consumes `8 + 8 * N` bump-allocated heap bytes (24 bytes for `tuple2`). Avoid constructing temporary tuples inside tight loops.
- **Direct boolean helpers vs. `Ordering` dispatch:** When implementing equality predicates like `bytes=?` ([`bytes.yaspl`](../libraries/data/bytes.yaspl)), writing a direct boolean loop avoids checking length mismatch redundantly and avoids variant tag-load + `case` dispatch on `Ordering` (and matching 0-field variants currently still dereferences `[ptr + 0]` to read the tag byte).
- **Register pressure and stack arguments:** Keeping hot helpers at ≤ 6 arguments avoids spilling overflow arguments to the frame on x86-64; inside tight loops, precomputing loop-invariant bounds like `min-len` reduces register live ranges across iterations.
- **Closure allocation vs. known calls:** Non-capturing `lambda` expressions passed where the callee is statically known devirtualize in [`optimize-intermediate.yaspl`](../libraries/yaspl/optimize-intermediate.yaspl); capturing `lambda`s allocate `16 + 8 * F` bytes at each `create-closure-expr` evaluation.

### Cross-Backend Semantic Differences

| Operation | Native x86-64 | WebAssembly (`wasm32_wasi`) | Racket Bootstrapper |
| --- | --- | --- | --- |
| **Integer overflow** | Wraps 64-bit two's complement | Wraps 64-bit two's complement | Arbitrary-precision exact integers (never wraps) |
| **`logical-shift-right`** | Unsigned `shrq` | Unsigned `i64.shr_u` | Arithmetic shift on exact integers |
| **`bytes-ref` / `bytes-set!`** | **Unchecked** `[ptr + 16 + i]` | Traps cleanly via `unreachable` if out of bounds | Checked by Racket `bytes-ref` / `bytes-set!` |
| **Narrow integer casts** | `u8`/`s8`/`u16`/`s16`/`s32`/`*->s64` are identity `mov`s; `u32`/`u64`/`u64->s64` panic on `< 0` | Masks/sign-extends `u8`/`s8`/`u16`/`s16`/`s32`; `u32`/`u64`/`u64->s64` trap on `< 0` | Handled by Racket primitives (`bitwise-and`, range checks) |
| **`panic`** | Sets `%rbp`, points `%rdi` at byte payload (`+16`), executes `ud2` (no stderr output) | Writes message plus a trailing `\n` to fd `2` (`stderr`) via a two-iovec `fd_write`, then traps (`unreachable`) | Raises `error-sentinal` caught by `exit-parameter` (exit code `255`) |
| **`try-read-bytes`** | Returns negated Linux/macOS POSIX errno | Returns negated WASI Preview 1 errno | Unsupported in bootstrap subset |
| **Filesystem paths** | Expects NUL-terminated `Bytes` passed directly to syscalls | Computes length up to NUL via `__yaspl_cstr_len` (traps if empty); lazily initializes cwd (`"."`, `".\0"`, `"./"`, `"./\0"`) and root (`"/"`, `"/\0"`) WASI preopens via `__yaspl_init_preopens` (traps if missing), normalizes root-only paths (`"/"`, `"///"`) to `"."` under `root_preopen_fd`, and passes `O_CREAT | O_EXCL` for output files | Strips trailing NUL byte before passing to Racket path I/O |
| **`prim-language` `(pointer int8)` loads/stores** | Hardcodes 8-byte loads/stores ([`prim-to-register.yaspl`](../libraries/prim-language/prim-to-register.yaspl)) | 1-byte `i64.load8_u`/`i64.store8`, packed-safe `align=0` ([`prim-to-wasm.yaspl`](../libraries/prim-language/prim-to-wasm.yaspl)) | N/A |
| **`core-language` `U64` cmp/div (`>= 2^63`)** | Signed `setl`/`setle`/`setg`/`setge` & `idivq` ([`chained-register-language-to-x86-64.yaspl`](../libraries/prim-language/chained-register-language-to-x86-64.yaspl)) | Unsigned `i64.lt_u`/`le_u`/`gt_u`/`ge_u`/`div_u`/`rem_u` ([`lower-to-wasm.yaspl`](../libraries/core-language/conversions/lower-to-wasm.yaspl)) | N/A |
| **`core-language` `S8`/`S16`/`S32` deref** | Zero-extending `movzbq`/`movzwq`/`movd` ([`lower-to-register.yaspl`](../libraries/core-language/conversions/lower-to-register.yaspl)) | Sign-extending `i64.load8_s`/`load16_s`/`load32_s`, packed-safe `align=0` ([`lower-to-wasm.yaspl`](../libraries/core-language/conversions/lower-to-wasm.yaspl)) | N/A |

### Byte Literal Escapes (`.yaspl` Syntax)

Per [`lex-bytes`](../libraries/sexp-lexer.yaspl) and [`unescape-bytes*`](../libraries/byte-escapes.yaspl), `#"..."` literals support **only**:

- `\"` (double quote)
- `\\` (backslash)
- `\n` (newline, `0x0a`)
- `\r` (carriage return, `0x0d`)
- `\xNN` (exactly two hex digits, `0x00`–`0xff`)

Other C/Racket escapes such as `\0` or `\t` are rejected by the lexer — write `\x00` or `\x09` (or construct via `(bytes/1 (u8 ...))`).

---

## Source Map

| File | Responsibility |
| --- | --- |
| [`libraries/types.yaspl`](../libraries/types.yaspl), [`libraries/prim-types.yaspl`](../libraries/prim-types.yaspl) | Value kinds (`*`, `prim`, `memory`) and primitive types |
| [`libraries/yaspl/conversions/expand-datatypes.yaspl`](../libraries/yaspl/conversions/expand-datatypes.yaspl) | Variant tags and pointer-before-prim field ordering |
| [`libraries/yaspl/conversions/expand-patterns.yaspl`](../libraries/yaspl/conversions/expand-patterns.yaspl) | Pattern matrix compilation and `join-point` lowering |
| [`libraries/source-to-intermediate-language.yaspl`](../libraries/source-to-intermediate-language.yaspl) | Descriptors, `trivial-variant-constant`, `zero-arg-constant` metadata |
| [`libraries/yaspl/optimize-intermediate.yaspl`](../libraries/yaspl/optimize-intermediate.yaspl) | Devirtualization, 0-field singleton & accessor inlining |
| [`libraries/yaspl/intermediate-to-register.yaspl`](../libraries/yaspl/intermediate-to-register.yaspl) | Register-language lowering (`variant-allocate`, `bytes-case`, tail calls) |
| [`libraries/prim-language/lower-x86-64.yaspl`](../libraries/prim-language/lower-x86-64.yaspl) | x86-64 ABI, overflow stack slots, `yprim_heap_allocate` calls |
| [`libraries/prim-language/simplify-register-language.yaspl`](../libraries/prim-language/simplify-register-language.yaspl) | Constant folding, direct self-tail-call loop conversion |
| [`libraries/prim-language/color-lowered-register-language.yaspl`](../libraries/prim-language/color-lowered-register-language.yaspl), [`chained-register-language-to-x86-64.yaspl`](../libraries/prim-language/chained-register-language-to-x86-64.yaspl) | Prologue/epilogue, `cmpb` tag checks, `jmp` tail calls |
| [`libraries/yaspl/top-level-objects-to-x86-64.yaspl`](../libraries/yaspl/top-level-objects-to-x86-64.yaspl) | 256B-aligned descriptors, 8B static singletons, static `Bytes` & closures |
| [`libraries/yaspl/x86-64-runtime.yaspl`](../libraries/yaspl/x86-64-runtime.yaspl), [`runtime/initialize-heap.core`](../libraries/yaspl/runtime/initialize-heap.core), [`runtime/variant-descriptor.prim`](../libraries/yaspl/runtime/variant-descriptor.prim) | `_start`/`start`, `yprim_heap_allocate`, syscalls, descriptor reflection |
| [`libraries/yaspl/intermediate-to-wasm.yaspl`](../libraries/yaspl/intermediate-to-wasm.yaspl), [`libraries/yaspl/wasm-abi.yaspl`](../libraries/yaspl/wasm-abi.yaspl), [`libraries/yaspl/wasm-codegen.yaspl`](../libraries/yaspl/wasm-codegen.yaspl), [`libraries/yaspl/wasm-main-stub.yaspl`](../libraries/yaspl/wasm-main-stub.yaspl), [`libraries/yaspl/wasm-runtime.yaspl`](../libraries/yaspl/wasm-runtime.yaspl), [`runtime/gen-wasm-runtime-main.yaspl`](../libraries/yaspl/runtime/gen-wasm-runtime-main.yaspl) | Per-module relocatable Wasm lowering, shared Wasm ABI, shared codegen helpers (`TypeTable`, `EmitState`), `_start` stub, linear memory map, bump allocator, WASI Preview 1 runtime |
| [`libraries/formats/web-assembly-object.yaspl`](../libraries/formats/web-assembly-object.yaspl), [`libraries/formats/web-assembly-object-writer.yaspl`](../libraries/formats/web-assembly-object-writer.yaspl), [`libraries/formats/wasm-linker.yaspl`](../libraries/formats/wasm-linker.yaspl) ([`wasm-linker-types.yaspl`](../libraries/formats/wasm-linker-types.yaspl), [`wasm-linker-index.yaspl`](../libraries/formats/wasm-linker-index.yaspl), [`wasm-linker-gc.yaspl`](../libraries/formats/wasm-linker-gc.yaspl), [`wasm-linker-emit.yaspl`](../libraries/formats/wasm-linker-emit.yaspl)) | Relocatable Wasm `.o` serialization (`linking` v2 / `reloc.*`) and static Wasm linker |
| [`libraries/prim-language/prim-to-wasm.yaspl`](../libraries/prim-language/prim-to-wasm.yaspl) | Direct structured-AST → relocatable Wasm `.o` lowering for `prim-language` (plain ABI, WASI syscalls, standalone `_start`) |
| [`libraries/core-language/conversions/lower-to-wasm.yaspl`](../libraries/core-language/conversions/lower-to-wasm.yaspl) | Direct structured-AST → relocatable Wasm `.o` lowering for `core-language` (YASPL closure ABI) |
| [`libraries/sexp-lexer.yaspl`](../libraries/sexp-lexer.yaspl), [`libraries/byte-escapes.yaspl`](../libraries/byte-escapes.yaspl) | Byte literal escape syntax and parsing |
| [`bootstrap/README.md`](../bootstrap/README.md) | Racket bootstrapper architecture, invariants, and subset differences |
