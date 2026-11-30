#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; Chez Scheme ephemeron-backed continuation cell registry.
;; Ensures that uninvoked one-shot continuation wrappers do not leak
;; registry entries or captured continuation state once unreachable.
(library (srfi oneshot-continuations registry)
  (export make-continuation-registry)
  (import (only (chezscheme) make-ephemeron-eq-hashtable))

  (define (make-continuation-registry)
    (make-ephemeron-eq-hashtable)))
