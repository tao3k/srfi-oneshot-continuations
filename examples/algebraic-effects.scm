; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; Example 2: Algebraic Effects with Opt-In Multi-Shot Promotion
;;
;; Demonstrates the core design principle of one-shot delimited continuations:
;; 1. Linear effects (State: get/put) run exclusively on the one-shot fast path
;;    without copying continuation frames.
;; 2. Nondeterministic effects (Amb: choose/fail) explicitly call
;;    `promote-one-shot-continuation!` only at choice points that actually
;;    require backtracking replay.

(import (scheme base)
        (scheme write)
        (only (srfi 226)
              make-continuation-prompt-tag
              call-with-continuation-prompt
              abort-current-continuation)
        (srfi oneshot-continuations))

;; --- 1. Linear State Effect (strictly one-shot) ---

(define state-tag (make-continuation-prompt-tag 'state))

(define (state-get)
  (call-with-one-shot-composable-continuation
    (lambda (k)
      (abort-current-continuation state-tag (list 'get k)))
    state-tag))

(define (state-put v)
  (call-with-one-shot-composable-continuation
    (lambda (k)
      (abort-current-continuation state-tag (list 'put v k)))
    state-tag))

(define (run-state init thunk)
  (let ((st init))
    (letrec ((step
              (lambda (action)
                (call-with-continuation-prompt
                  action
                  state-tag
                  (lambda (msg)
                    (case (car msg)
                      ((get)
                       (let ((k (cadr msg)))
                         (step (lambda () (k st)))))
                      ((put)
                       (let ((v (cadr msg))
                             (k (caddr msg)))
                         (set! st v)
                         (step (lambda () (k (if #f #f))))))))))))
      (let ((result (step thunk)))
        (cons result st)))))

;; --- 2. Nondeterministic Amb Effect (opt-in promotion) ---

(define amb-tag (make-continuation-prompt-tag 'amb))

(define (amb-choose choices)
  (call-with-one-shot-composable-continuation
    (lambda (k)
      (abort-current-continuation amb-tag (cons choices k)))
    amb-tag))

(define (amb-fail)
  (amb-choose '()))

(define (collect-all thunk)
  (letrec ((handle
            (lambda (req)
              (let ((choices (car req))
                    (k (cdr req)))
                (cond
                  ((null? choices) '())
                  ((null? (cdr choices))
                   ;; Single choice: keep on the one-shot fast path without promoting.
                   (call-with-continuation-prompt
                     (lambda () (k (car choices)))
                     amb-tag
                     handle))
                  (else
                   ;; Multiple branches: opt into multi-shot replay via promotion.
                   (promote-one-shot-continuation! k)
                   (let loop ((cs choices) (acc '()))
                     (if (null? cs)
                         acc
                         (loop (cdr cs)
                               (append acc
                                       (call-with-continuation-prompt
                                         (lambda () (k (car cs)))
                                         amb-tag
                                         handle)))))))))))
    (call-with-continuation-prompt
      (lambda () (list (thunk)))
      amb-tag
      handle)))

;; Verify State effect.
(let ((res (run-state 10
             (lambda ()
               (let ((a (state-get)))
                 (state-put (+ a 5))
                 (let ((b (state-get)))
                   (state-put (* b 2))
                   (list a b (state-get))))))))
  (unless (equal? res '((10 15 30) . 30))
    (display "FAIL: state result=") (write res) (newline)
    (exit 1)))

;; Verify Amb backtracking (Pythagorean triples with 1 <= a < b < c <= 15).
(let ((triples
        (collect-all
          (lambda ()
            (let* ((a (amb-choose '(3 5 6 8 9)))
                   (b (amb-choose '(4 8 12 15)))
                   (c (amb-choose '(5 10 13 15 17))))
              (if (and (< a b) (= (+ (* a a) (* b b)) (* c c)))
                  (list a b c)
                  (amb-fail)))))))
  (unless (equal? triples '((3 4 5) (5 12 13) (6 8 10) (8 15 17) (9 12 15)))
    (display "FAIL: amb triples=") (write triples) (newline)
    (exit 1))
  (display "[example:algebraic-effects] OK triples=")
  (write triples)
  (newline))
