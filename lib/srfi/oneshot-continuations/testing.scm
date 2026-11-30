; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define *suite-name* "")
(define *pass-count* 0)
(define *fail-count* 0)

(define (test-begin name)
  (set! *suite-name* name)
  (set! *pass-count* 0)
  (set! *fail-count* 0))

(define (test-end)
  (display "[") (display *suite-name*) (display "] ")
  (display *pass-count*) (display " passed, ")
  (display *fail-count*) (display " failed") (newline)
  (when (> *fail-count* 0)
    (exit 1)))

(define (test-equal name expected actual)
  (if (equal? expected actual)
      (set! *pass-count* (+ *pass-count* 1))
      (begin
        (set! *fail-count* (+ *fail-count* 1))
        (display "FAIL [") (display name) (display "]: expected ")
        (write expected) (display ", got ") (write actual) (newline))))

(define (test-assert name val)
  (test-equal name #t (if val #t #f)))

(define (test-error name thunk)
  (test-equal name #t
    (guard (e (#t #t))
      (thunk)
      #f)))

(define (test-consumed-error name pred thunk)
  (test-equal name #t
    (guard (e (#t (pred e)))
      (thunk)
      #f)))
