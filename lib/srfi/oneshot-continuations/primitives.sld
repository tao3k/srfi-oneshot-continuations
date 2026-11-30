; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations primitives)
  (import (scheme base)
          (only (srfi 226)
                continuation-prompt-available?)
          (srfi 230)
          (srfi oneshot-continuations conditions))
  (cond-expand
    (gambit
     (import (only (gambit)
                   make-table
                   table-ref
                   table-set!)))
    (else))
  (export
    %STATE-LIVE
    %STATE-CONSUMED
    %STATE-MULTISHOT
    %cell-state-box
    %cell-kind
    %cell-cont-box
    %cell-tag
    %lookup-cell
    %wrap-one-shot-continuation
    %acquire-continuation!)
  (include "primitives.scm"))
