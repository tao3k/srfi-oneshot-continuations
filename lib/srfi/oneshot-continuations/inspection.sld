; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations inspection)
  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 226)
                default-continuation-prompt-tag
                continuation-prompt-tag?
                continuation-prompt-available?
                continuation-marks
                call-with-continuation-prompt
                current-continuation-marks)
          (srfi 230)
          (srfi oneshot-continuations conditions)
          (srfi oneshot-continuations primitives))
  (export
    one-shot-continuation?
    one-shot-composable-continuation?
    one-shot-non-composable-continuation?
    one-shot-continuation-state
    one-shot-continuation-consumed?
    one-shot-continuation-promoted?
    promote-one-shot-continuation!
    one-shot-continuation-marks
    one-shot-continuation-prompt-available?)
  (include "inspection.scm"))
