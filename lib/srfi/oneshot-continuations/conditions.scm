; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define-record-type <consumed-continuation-error>
  (%make-consumed-continuation-error message continuation)
  consumed-continuation-error?
  (message      consumed-continuation-error-message)
  (continuation consumed-continuation-error-continuation))

(define make-consumed-continuation-error
  (case-lambda
    ((message)
     (make-consumed-continuation-error message #f))
    ((message continuation)
     (unless (string? message)
       (error "make-consumed-continuation-error: expected string" message))
     (%make-consumed-continuation-error message continuation))))
