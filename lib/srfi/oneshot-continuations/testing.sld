; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-library (srfi oneshot-continuations testing)
  (import (scheme base)
          (scheme write)
          (scheme process-context))
  (export
    test-begin
    test-end
    test-equal
    test-assert
    test-error
    test-consumed-error)
  (include "testing.scm"))
