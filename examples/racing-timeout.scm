; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;; Example 3: Concurrent Completion vs. Cancellation Race
;;
;; Demonstrates SMP-safe racing on a single one-shot continuation shared
;; between a worker thread and a cancellation/timeout thread.
;; `consumed-continuation-error?` unambiguously distinguishes the thread
;; that lost the atomic CAS race from an ordinary exception raised inside
;; the resumed continuation body.

(import (scheme base)
        (scheme write)
        (only (srfi 226)
              make-continuation-prompt-tag
              call-with-continuation-prompt
              abort-current-continuation)
        (srfi 230)
        (srfi oneshot-continuations))

(cond-expand
  (gambit)
  (else (import (srfi 18))))

(define race-tag (make-continuation-prompt-tag 'race))

(define (run-race-round)
  (let ((saved-k #f)
        (start-gate (make-atomic-fxbox 0))
        (winner-box (make-atomic-box #f))
        (lost-count (make-atomic-fxbox 0))
        (body-err-count (make-atomic-fxbox 0)))
    ;; Capture a suspended one-shot composable continuation.
    (call-with-continuation-prompt
      (lambda ()
        (let ((outcome (call-with-one-shot-composable-continuation
                         (lambda (k)
                           (set! saved-k k)
                           (abort-current-continuation race-tag (lambda () 'suspended)))
                         race-tag)))
          (atomic-box-set! winner-box outcome (memory-order release))
          (when (eq? outcome 'timeout-error)
            (error "continuation body rejected timeout"))
          outcome))
      race-tag
      (lambda (th) (th)))

    (let* ((run-racer
            (lambda (payload)
              (make-thread
                (lambda ()
                  (let spin ()
                    (when (= (atomic-fxbox-ref start-gate (memory-order acquire)) 0)
                      (thread-yield!)
                      (spin)))
                  (guard (e ((consumed-continuation-error? e)
                             ;; Cleanly identified as losing the atomic race.
                             (atomic-fxbox-fetch-add! lost-count 1 (memory-order relaxed)))
                            (else
                             ;; Exception raised inside the resumed continuation body.
                             (atomic-fxbox-fetch-add! body-err-count 1 (memory-order relaxed))))
                    (saved-k payload))))))
           (t-worker (thread-start! (run-racer 'worker-ok)))
           (t-cancel (thread-start! (run-racer 'timeout-error))))
      (atomic-fxbox-set! start-gate 1 (memory-order release))
      (thread-join! t-worker)
      (thread-join! t-cancel)
      (let ((winner (atomic-box-ref winner-box (memory-order acquire)))
            (losses (atomic-fxbox-ref lost-count (memory-order acquire)))
            (body-errs (atomic-fxbox-ref body-err-count (memory-order acquire))))
        (unless (and (eq? (one-shot-continuation-state saved-k) 'consumed)
                     (= losses 1)
                     (or (and (eq? winner 'worker-ok) (= body-errs 0))
                         (and (eq? winner 'timeout-error) (= body-errs 1))))
          (display "FAIL: invariant violated winner=") (write winner)
          (display " losses=") (write losses)
          (display " body-errs=") (write body-errs) (newline)
          (exit 1))
        winner))))

(let loop ((i 0) (worker-wins 0) (cancel-wins 0))
  (if (= i 16)
      (begin
        (display "[example:racing-timeout] OK rounds=16 worker-wins=")
        (display worker-wins)
        (display " cancel-wins=")
        (display cancel-wins)
        (newline))
      (let ((w (run-race-round)))
        (if (eq? w 'worker-ok)
            (loop (+ i 1) (+ worker-wins 1) cancel-wins)
            (loop (+ i 1) worker-wins (+ cancel-wins 1))))))
