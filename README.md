# SRFI Draft: Concurrent One-Shot Delimited Continuations and Copy-on-Write Promotion

**Status:** Pre-submission draft (SRFI number to be assigned by the SRFI Editors upon submission)

**Dependencies:** [SRFI 226](https://srfi.schemers.org/srfi-226/) (Control Features), [SRFI 230](https://srfi.schemers.org/srfi-230/) (Atomic Operations)

## Overview

This pre-submission SRFI defines a small, orthogonal extension to SRFI 226 providing **atomic one-shot delimited continuations**, **copy-on-write (COW) promotion** to multi-shot continuations, **non-destructive precondition validation**, **zero-leak consumed-reference clearing**, and **SMP acquire/release memory-ordering guarantees**.

Modern Scheme runtimes implementing algebraic effect handlers and work-stealing fibers face a fundamental tension:

- Pure multi-shot delimited continuations (SRFI 226 / SRFI 248) force conservative stack copying or frame freezing, preventing O(1) in-place stack-segment reuse.
- Pure linear one-shot continuations (OCaml 5, WasmFX) recover O(1) stack switching but sacrifice Scheme's multi-shot expressiveness (backtracking, nondeterminism, probabilistic programming).
- Legacy `call/1cc` (Chez Scheme) is undelimited and specifies neither prompt/barrier interaction nor multi-core SMP linearizable consumption.

This proposal bridges all three: continuations captured as one-shot default to an atomic single-consumption lifecycle (`LIVE -> CONSUMED`) that permits zero-copy stack reclamation, while explicit `promote-one-shot-continuation!` transitions a live continuation atomically (`LIVE -> MULTISHOT`) into a concurrent multi-shot continuation.

## Core API

- `(call-with-one-shot-composable-continuation proc [prompt-tag])`
- `(call-with-one-shot-non-composable-continuation proc [prompt-tag])`
- `(call/1cc proc [prompt-tag])` (alias for `call-with-one-shot-non-composable-continuation`)
- `(one-shot-continuation? obj)`
- `(one-shot-continuation-consumed? obj)`
- `(one-shot-continuation-promoted? obj)`
- `(promote-one-shot-continuation! cont)`
- `(call-in-one-shot-continuation cont proc obj ...)`

## Repository Layout

- [`srfi-oneshot-continuations.html`](srfi-oneshot-continuations.html) — Full SRFI-format specification document.
- [`lib/srfi/oneshot-continuations.sld`](lib/srfi/oneshot-continuations.sld) & [`lib/srfi/oneshot-continuations.scm`](lib/srfi/oneshot-continuations.scm) — Portable R7RS reference implementation built strictly on `(srfi 226)` and `(srfi 230)`.
- [`tests/test-oneshot-continuations.scm`](tests/test-oneshot-continuations.scm) — Unit and multi-core SMP linearizability test suite.

## Running the Reference Implementation Tests

With any R7RS Scheme providing `(srfi 226)` and `(srfi 230)` (e.g., Gambit-SMP):

```sh
gsi -:~~lib=lib,p12 tests/test-oneshot-continuations.scm
```
