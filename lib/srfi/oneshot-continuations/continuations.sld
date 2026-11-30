; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations continuations)
  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 226)
                default-continuation-prompt-tag
                continuation-prompt-tag?
                call-with-composable-continuation
                call-with-non-composable-continuation
                call-in-continuation)
          (srfi oneshot-continuations primitives))
  (export
    call-with-one-shot-composable-continuation
    call-with-one-shot-non-composable-continuation
    call/1cc
    call-in-one-shot-continuation
    call-in-one-shot
    return-to-one-shot)
  (include "continuations.scm"))
