; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations)
  (import (srfi oneshot-continuations conditions)
          (srfi oneshot-continuations continuations)
          (srfi oneshot-continuations inspection))
  (export
    ;; Conditions
    make-consumed-continuation-error
    consumed-continuation-error?
    consumed-continuation-error-message
    consumed-continuation-error-continuation

    ;; One-shot continuation capture & tail-position invocation
    call-with-one-shot-composable-continuation
    call-with-one-shot-non-composable-continuation
    call/1cc
    call-in-one-shot-continuation
    call-in-one-shot
    return-to-one-shot

    ;; Inspection & COW promotion
    one-shot-continuation?
    one-shot-composable-continuation?
    one-shot-non-composable-continuation?
    one-shot-continuation-state
    one-shot-continuation-consumed?
    one-shot-continuation-promoted?
    promote-one-shot-continuation!
    one-shot-continuation-marks
    one-shot-continuation-prompt-available?))
