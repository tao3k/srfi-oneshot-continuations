; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;;; Reproducible microbenchmark comparing native Gambit-SMP one-shot delimited
;;; continuations against the portable SRFI 226 + SRFI 230 reference shim,
;;; both single-threaded and under multi-core SMP parallel load.

(import (scheme base)
        (scheme write)
        (scheme time)
        (prefix (srfi 226) nat-)
        (prefix (srfi oneshot-continuations) port-))

(define (run-bench name iters thunk)
  ;; Warmup
  (let w ((i 0))
    (when (< i 2000) (thunk) (w (+ i 1))))
  (let* ((t0 (current-jiffy))
         (jps (jiffies-per-second)))
    (let loop ((i 0))
      (when (< i iters)
        (thunk)
        (loop (+ i 1))))
    (let* ((dt (/ (exact->inexact (- (current-jiffy) t0)) (exact->inexact jps)))
           (ns-per-op (* (/ dt iters) 1e9))
           (mops (/ (/ iters dt) 1e6)))
      (display name)
      (display ": ")
      (display (round ns-per-op))
      (display " ns/op (")
      (display (/ (round (* mops 1000.0)) 1000.0))
      (display " Mops/s)")
      (newline))))

(define iters 100000)
(define tag (nat-make-continuation-prompt-tag 'bench))

(run-bench "native call/1cc capture+invoke" iters
  (lambda ()
    (nat-call-with-continuation-prompt
     (lambda ()
       (nat-call/1cc (lambda (k) (k 42)) tag))
     tag)))

(run-bench "native one-shot composable capture+invoke" iters
  (lambda ()
    (let ((saved #f))
      (nat-call-with-continuation-prompt
       (lambda ()
         (nat-call-with-one-shot-composable-continuation
          (lambda (k) (set! saved k) 0)
          tag))
       tag)
      (saved 42))))

(run-bench "native promote + 2x multishot replay" iters
  (lambda ()
    (let ((saved #f))
      (nat-call-with-continuation-prompt
       (lambda ()
         (nat-call-with-one-shot-composable-continuation
          (lambda (k) (set! saved k) 0)
          tag))
       tag)
      (nat-promote-one-shot-continuation! saved)
      (saved 1)
      (saved 2))))

(run-bench "portable SRFI 226+230 one-shot composable capture+invoke" iters
  (lambda ()
    (let ((saved #f))
      (nat-call-with-continuation-prompt
       (lambda ()
         (port-call-with-one-shot-composable-continuation
          (lambda (k) (set! saved k) 0)
          tag))
       tag)
      (saved 42))))

(cond-expand
  (gambit
   (let ((nthreads (##current-vm-processor-count)))
     (when (> nthreads 1)
       (let ((per-thr 25000))
         (define (run-smp-bench name make-worker)
           (let* ((t0 (current-jiffy))
                  (jps (jiffies-per-second))
                  (ths (let loop ((i 0) (acc '()))
                         (if (= i nthreads)
                             acc
                             (let ((th (make-thread (make-worker i))))
                               (thread-start! th)
                               (loop (+ i 1) (cons th acc)))))))
             (for-each thread-join! ths)
             (let* ((dt (/ (exact->inexact (- (current-jiffy) t0)) (exact->inexact jps)))
                    (total (* nthreads per-thr))
                    (mops (/ (/ total dt) 1e6)))
               (display name)
               (display " (")
               (display nthreads)
               (display " threads): ")
               (display (/ (round (* mops 1000.0)) 1000.0))
               (display " Mops/s aggregate")
               (newline))))
         (run-smp-bench "SMP native one-shot composable"
           (lambda (tid)
             (let ((t (nat-make-continuation-prompt-tag 'smp-nat)))
               (lambda ()
                 (let loop ((i 0))
                   (when (< i per-thr)
                     (let ((saved #f))
                       (nat-call-with-continuation-prompt
                        (lambda ()
                          (nat-call-with-one-shot-composable-continuation
                           (lambda (k) (set! saved k) 0)
                           t))
                        t)
                       (saved 42))
                     (loop (+ i 1))))))))
         (run-smp-bench "SMP portable SRFI 226+230 shim"
           (lambda (tid)
             (let ((t (nat-make-continuation-prompt-tag 'smp-port)))
               (lambda ()
                 (let loop ((i 0))
                   (when (< i per-thr)
                     (let ((saved #f))
                       (nat-call-with-continuation-prompt
                        (lambda ()
                          (port-call-with-one-shot-composable-continuation
                           (lambda (k) (set! saved k) 0)
                           t))
                        t)
                       (saved 42))
                     (loop (+ i 1))))))))))))
  (else #f))
