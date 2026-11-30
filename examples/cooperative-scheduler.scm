; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; Example 1: Cooperative Round-Robin Scheduler
;;
;; Demonstrates lightweight user-space fibers built on one-shot composable
;; delimited continuations (`call-with-one-shot-composable-continuation`).
;; Each yield suspends the running task onto a FIFO queue and resumes the
;; next runnable continuation without paying multi-shot copy overhead.

(import (scheme base)
        (scheme write)
        (only (srfi 226)
              make-continuation-prompt-tag
              call-with-continuation-prompt
              abort-current-continuation)
        (srfi oneshot-continuations))

(define scheduler-tag (make-continuation-prompt-tag 'scheduler))

(define (make-queue) (cons '() '()))
(define (queue-empty? q) (null? (car q)))
(define (enqueue! q x)
  (let ((cell (cons x '())))
    (if (null? (car q))
        (begin (set-car! q cell) (set-cdr! q cell))
        (begin (set-cdr! (cdr q) cell) (set-cdr! q cell)))))
(define (dequeue! q)
  (let ((x (caar q)))
    (set-car! q (cdar q))
    (when (null? (car q)) (set-cdr! q '()))
    x))

(define ready-queue (make-queue))

(define (spawn thunk)
  (enqueue! ready-queue thunk))

(define (yield)
  (call-with-one-shot-composable-continuation
    (lambda (k)
      (enqueue! ready-queue (lambda () (k (if #f #f))))
      (abort-current-continuation scheduler-tag (lambda () 'yielded)))
    scheduler-tag))

(define (run-scheduler)
  (let loop ()
    (unless (queue-empty? ready-queue)
      (let ((task (dequeue! ready-queue)))
        (call-with-continuation-prompt
          task
          scheduler-tag
          (lambda (th) (th)))
        (loop)))))

;; Run three cooperative fibers and verify their deterministic interleaving.
(define trace '())
(define (record! evt) (set! trace (cons evt trace)))

(spawn (lambda ()
         (record! 'A1)
         (yield)
         (record! 'A2)
         (yield)
         (record! 'A3)))

(spawn (lambda ()
         (record! 'B1)
         (yield)
         (record! 'B2)))

(spawn (lambda ()
         (record! 'C1)
         (yield)
         (record! 'C2)))

(run-scheduler)

(let ((actual (reverse trace))
      (expected '(A1 B1 C1 A2 B2 C2 A3)))
  (unless (equal? actual expected)
    (display "FAIL: unexpected schedule trace: ")
    (write actual) (newline)
    (exit 1))
  (display "[example:cooperative-scheduler] OK trace=")
  (write actual)
  (newline))
