#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; Portable R6RS continuation cell registry.
;; Implementations that provide ephemeron hash tables (e.g., Chez Scheme)
;; override this library with an ephemeron-backed variant so unreachable
;; continuation wrappers are reclaimed automatically.
(library (srfi oneshot-continuations registry)
  (export make-continuation-registry)
  (import (rnrs))

  (define (make-continuation-registry)
    (make-eq-hashtable)))
