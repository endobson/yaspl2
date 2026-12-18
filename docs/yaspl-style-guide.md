# YASPL2 Style & API Conventions

This guide documents YASPL2 module structure, API design conventions, and common syntax or type-system gotchas. For runtime value layouts and backend semantics, see [`execution-model.md`](execution-model.md); for bootstrap compiler restrictions, see [`../bootstrap/README.md`](../bootstrap/README.md); for build and pre-PR test tiers, see [`../CONTRIBUTING.md`](../CONTRIBUTING.md).

---

## Module Structure & Documentation

- **Keep `#:module` on line 1:** Every `.yaspl` file must begin on line 1 with `#:module (...)`; never place comments above the module header.
- **Module-level overview comments:** Place `;;` module overview comments after `(export ...)` (right before `(types ...)` or the first definition). Cover the module's purpose, design trade-offs vs. existing alternatives (for example, [`IndexTree`](../libraries/data/index-tree.yaspl) vs. `(Dict LiftedInt)`), usage modes, and time/space complexity.
- **Document invariants and functions:** Document data-type representation invariants (such as BST ordering, static balance, or cached counts) on `(define-type ...)` forms, and add concise `;;` docstrings above exported functions and non-trivial internal helpers.
- **Linter hygiene:** `//meta:lint-test` enforces strictly alphabetical `#:import` blocks, no unused imports/definitions/locals/`BUILD` dependencies, no trailing whitespace, and a single trailing newline at EOF (see [`../CONTRIBUTING.md#linting-ir-validation-and-target-registration`](../CONTRIBUTING.md#linting-ir-validation-and-target-registration)).

---

## API Design & Error Handling

- **Prefer fallible return types over panicking wrappers:** Expose `(Maybe ...)` or `(Either ...)` constructors and lookup operations (matching `rb-tree-add`, `assoc-list-add`, `sorted-list->index-tree`, `list-ref`, and `zip`), and let callers handle failures in their own way instead of exporting unsafe/panicking convenience wrappers. Omit a `maybe-` prefix when there is no panicking counterpart.
- **Avoid sentinel integers:** Prefer `(Maybe LiftedInt)` over negative or magic sentinel `Int` return values (including in internal helpers such as `sorted-list-length` in [`libraries/data/index-tree.yaspl`](../libraries/data/index-tree.yaspl)) when boxing occurs only once at the return boundary rather than per element.
- **Reuse standard-library helpers:** Check [`libraries/data/`](../libraries/data/BUILD) (`(list)`, `(bytes)`, `(maybe)`, `(either)`, `(data index-tree)`, etc.) before writing private helpers (for example, call `length` from [`libraries/data/list.yaspl`](../libraries/data/list.yaspl) rather than defining a local duplicate).
- **Tail recursion for large inputs:** Prefer tail-recursive helpers with unboxed accumulators (such as `sum` and `count` in [`libraries/data/list.yaspl`](../libraries/data/list.yaspl) and `sorted-list-length*` in [`libraries/data/index-tree.yaspl`](../libraries/data/index-tree.yaspl)) for $O(1)$ stack usage across both native x86-64 and Wasm. Note that Wasm and x86-64 share tail-call semantics, while non-tail-recursive library functions consume stack proportional to input length.
- **Value vs. pattern exports:** Check a module's `(export (#:types ...) (#:values ...) (#:patterns ...))` block before constructing values from another module—several modules intentionally export variant patterns for destructuring without exporting their constructors as values.

---

## YASPL Syntax & Type-System Gotchas

- **`let` bindings take a single untyped binding:** Both the self-hosted parser ([`libraries/yaspl/conversions/source-language-parser.yaspl`](../libraries/yaspl/conversions/source-language-parser.yaspl)) and the Racket bootstrap parser ([`bootstrap/parser.rkt`](../bootstrap/parser.rkt)) only accept `(let ([name expr]) body ...)`. Do not put multiple bindings or `: Type` annotations inside `let`; use `(ann Type expr)` or `match-define`.
- **`match-define` is valid only at block tops:** `(match-define pat expr)` and `(match-define pat : Type expr)` can appear only at the beginning of a block (`define`, `lambda`, `let`, `case` clause, or `cond` clause) followed by a final expression. They cannot appear inside `(begin ...)`, which parses expressions only.
- **`panic` requires a `*`-kinded (boxed) return type:** `panic` from `(prim)` has polymorphic type `[a] (Bytes -> a)` where type variable `a` has `*`-kind (boxed/pointer values only; see [`execution-model.md#kinds-types-and-scalar-representations`](execution-model.md#kinds-types-and-scalar-representations)). Consequently, `(panic ...)` cannot be used directly in an unboxed `prim-kind` return position (`Int`, `Void`, `Boolean`, `U8`, etc.).
- **`#"..."` bytes literals must be single-line:** The S-expression lexer ([`libraries/sexp-lexer.yaspl`](../libraries/sexp-lexer.yaspl)) rejects raw newlines (`#xA`) inside `#"..."` literals (`Unsupported character in bytes literal: #xA`). Use `\n` escapes or `(bytes-append (varargs list ...))` for multi-line byte strings.
- **Use `#x...` hexadecimal literals for bitmasks and bit-boundary constants:** YASPL ([`libraries/sexp-lexer.yaspl`](../libraries/sexp-lexer.yaspl)), `core-language` ([`libraries/core-language/lexer.yaspl`](../libraries/core-language/lexer.yaspl)), and the Racket bootstrapper ([`bootstrap/parser.rkt`](../bootstrap/parser.rkt)) all support lowercase `#x...` hexadecimal integer literals (`0-9`, `A-F`, `a-f`; non-negative only, so negate with `(- 0 #x...)`). Prefer `#x...` over long decimal literals for bitmasks, byte/opcode constants, and power-of-two or integer-width boundaries (such as `#x7FFFFFFFFFFFFFFF` instead of `9223372036854775807`).
- **Unconstrained polymorphic constructors need `(ann ...)`:** Passing a polymorphic constructor such as `(empty)` or `(make-dict bytes-cmp)` directly to another polymorphic function (for example, `dict-maybe-add-all`) fails in the Racket bootstrapper's type checker ([`bootstrap/validator.rkt`](../bootstrap/validator.rkt)) with `Attempting to use a type variable that wasn't constrained`, because argument types are inferred before unifying with the callee's parameter types. Wrap the constructor in `(ann Type expr)` (such as `(ann (Dict Bytes Type) (make-dict bytes-cmp))` or `(ann (List a) (empty))`).
- **Restricted bootstrap subset:** Modules reachable from `//bootstrap:all` (`yaspl_bootstrap_library` dependencies of the compiler or linker) are compiled by the Racket bootstrapper as well as the self-hosted compiler and must avoid unsupported features such as type classes and export renaming (see [`../bootstrap/README.md#restricted-bootstrap-yaspl-subset`](../bootstrap/README.md#restricted-bootstrap-yaspl-subset)).
