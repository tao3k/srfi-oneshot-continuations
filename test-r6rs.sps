#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; R6RS top-level test driver for (srfi oneshot-continuations).
;; Follows the R6RS test-program layout of SRFI 226 (tests.sps).

(import (rnrs)
        (srfi :226 control continuations)
        (srfi :226 control prompts)
        (srfi :226 control continuation-marks)
        (srfi oneshot-continuations))

(define pass-count 0)
(define fail-count 0)

(define (check-equal name expected actual)
  (if (equal? expected actual)
      (set! pass-count (+ pass-count 1))
      (begin
        (set! fail-count (+ fail-count 1))
        (display "FAIL: ") (display name)
        (display " expected=") (write expected)
        (display " actual=") (write actual) (newline))))

(define (check-raises-consumed name thunk)
  (guard (e [(consumed-continuation-error? e)
             (check-equal (string-append name " (&continuation)")
                          #t (continuation-violation? e))
             (check-equal (string-append name " (&violation)")
                          #t (violation? e))
             (set! pass-count (+ pass-count 1))]
            [else
             (set! fail-count (+ fail-count 1))
             (display "FAIL: ") (display name)
             (display " unexpected condition: ") (write e) (newline)])
    (thunk)
    (set! fail-count (+ fail-count 1))
    (display "FAIL: ") (display name) (display " did not raise\n")))

;; 1. Composable one-shot lifecycle and state transitions.
(let* ([tag (make-continuation-prompt-tag 'r6rs-comp)]
       [saved #f]
       [res (call-with-continuation-prompt
              (lambda ()
                (+ 10 (call-with-one-shot-composable-continuation
                        (lambda (k)
                          (set! saved k)
                          (k 32))
                        tag)))
              tag)])
  (check-equal "r6rs-comp/result" 42 res)
  (check-equal "r6rs-comp/predicate" #t (one-shot-continuation? saved))
  (check-equal "r6rs-comp/kind" #t (one-shot-composable-continuation? saved))
  (check-equal "r6rs-comp/not-noncomp" #f (one-shot-non-composable-continuation? saved))
  (check-equal "r6rs-comp/state-consumed" 'consumed (one-shot-continuation-state saved))
  (check-equal "r6rs-comp/consumed?" #t (one-shot-continuation-consumed? saved))
  (check-equal "r6rs-comp/not-promoted" #f (one-shot-continuation-promoted? saved))
  (check-raises-consumed "r6rs-comp/second-invoke" (lambda () (saved 1))))

;; 2. Non-composable one-shot with pre-CAS prompt check preservation.
(let* ([tag (make-continuation-prompt-tag 'r6rs-nc)]
       [saved #f])
  (call-with-continuation-prompt
    (lambda ()
      (call-with-one-shot-non-composable-continuation
        (lambda (k)
          (set! saved k)
          (abort-current-continuation tag (lambda () 'escaped)))
        tag))
    tag
    (lambda (th) (th)))
  (check-equal "r6rs-nc/live-before-invalid" 'live (one-shot-continuation-state saved))
  (guard (e [else (set! pass-count (+ pass-count 1))])
    (saved 'outside)
    (set! fail-count (+ fail-count 1)))
  (check-equal "r6rs-nc/preserved-live-after-invalid"
               'live (one-shot-continuation-state saved))
  (check-equal "r6rs-nc/still-invokable-under-prompt"
               'delivered
               (call-with-continuation-prompt
                 (lambda () (saved 'delivered))
                 tag))
  (check-equal "r6rs-nc/consumed-after-valid"
               'consumed (one-shot-continuation-state saved)))

;; 3. Promotion and idempotent multi-shot replay.
(let* ([tag (make-continuation-prompt-tag 'r6rs-promo)]
       [saved #f])
  (call-with-continuation-prompt
    (lambda ()
      (* 2 (call-with-one-shot-composable-continuation
             (lambda (k)
               (set! saved k)
               (abort-current-continuation tag (lambda () 'paused)))
             tag)))
    tag
    (lambda (th) (th)))
  (check-equal "r6rs-promo/state-live" 'live (one-shot-continuation-state saved))
  (let ([p1 (promote-one-shot-continuation! saved)]
        [p2 (promote-one-shot-continuation! saved)])
    (check-equal "r6rs-promo/idempotent-true-1" #t p1)
    (check-equal "r6rs-promo/idempotent-true-2" #t p2)
    (check-equal "r6rs-promo/state-promoted" 'promoted (one-shot-continuation-state saved))
    (check-equal "r6rs-promo/promoted?" #t (one-shot-continuation-promoted? saved))
    (check-equal "r6rs-promo/replay-1" 14 (saved 7))
    (check-equal "r6rs-promo/replay-2" 22 (saved 11))))

;; 4. call/1cc shorthand and condition accessors.
(let* ([tag (make-continuation-prompt-tag 'r6rs-1cc)]
       [saved #f])
  (check-equal "r6rs-1cc/escape"
               'done
               (call-with-continuation-prompt
                 (lambda ()
                   (call/1cc
                     (lambda (k)
                       (set! saved k)
                       (k 'done)
                       'unreachable)
                     tag))
                 tag))
  (let ([err (make-consumed-continuation-error "spent" saved)])
    (check-equal "r6rs-cond/pred" #t (consumed-continuation-error? err))
    (check-equal "r6rs-cond/msg" "spent" (consumed-continuation-error-message err))
    (check-equal "r6rs-cond/cont" #t (eq? saved (consumed-continuation-error-continuation err)))))

(display "[test-r6rs] ")
(display pass-count) (display " passed, ")
(display fail-count) (display " failed\n")
(unless (= fail-count 0)
  (exit 1))
