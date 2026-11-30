;;; Portable R7RS Reference Implementation for Concurrent One-Shot Delimited
;;; Continuations and Copy-on-Write Promotion (built on SRFI 226 and SRFI 230).

(define-library (srfi oneshot-continuations)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 226)
                default-continuation-prompt-tag
                continuation-prompt-tag?
                continuation-prompt-available?
                call-with-composable-continuation
                call-with-non-composable-continuation
                call-in-continuation)
          (srfi 230))

  (cond-expand
    (gambit
     (import (only (gambit)
                   make-table
                   table-ref
                   table-set!)))
    (else))

  (export
    call-with-one-shot-composable-continuation
    call-with-one-shot-non-composable-continuation
    call/1cc
    one-shot-continuation?
    one-shot-continuation-consumed?
    one-shot-continuation-promoted?
    promote-one-shot-continuation!
    call-in-one-shot-continuation)

  (include "oneshot-continuations.scm"))
