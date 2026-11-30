; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations conditions)
  (import (scheme base)
          (scheme case-lambda))
  (export
    make-consumed-continuation-error
    consumed-continuation-error?
    consumed-continuation-error-message
    consumed-continuation-error-continuation)
  (include "conditions.scm"))
