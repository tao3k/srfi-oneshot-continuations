; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;;; Multi-core SMP linearizability and GC stress tests:
;;;   1. N-thread atomic at-most-once consumption race
;;;   2. Concurrent promote-vs-invoke linearizability race
;;;   3. Cross-thread composable one-shot handoff + GC hammering

(import (scheme base)
        (except (srfi 226)
                call-with-one-shot-composable-continuation
                call-with-one-shot-non-composable-continuation
                call/1cc
                call-in-one-shot-continuation
                call-in-one-shot
                return-to-one-shot
                one-shot-continuation?
                one-shot-composable-continuation?
                one-shot-non-composable-continuation?
                one-shot-continuation-state
                one-shot-continuation-consumed?
                one-shot-continuation-promoted?
                promote-one-shot-continuation!
                one-shot-continuation-marks
                one-shot-continuation-prompt-available?
                make-consumed-continuation-error
                consumed-continuation-error?
                consumed-continuation-error-message
                consumed-continuation-error-continuation)
        (srfi 230)
        (srfi oneshot-continuations)
        (srfi oneshot-continuations testing))

(test-begin "test-threading")

(cond-expand
  (gambit
   (let ((nthreads (max 4 (##current-vm-processor-count))))
     ;; 1. N-thread racing consumption: exactly 1 succeeds; N-1 catch consumed-continuation-error?
     (let ((rounds 40)
           (all-exact? #t))
       (let rloop ((r 0))
         (when (< r rounds)
           (let ((t (make-continuation-prompt-tag 'smp-race))
                 (saved #f)
                 (wins (make-atomic-fxbox 0))
                 (cce  (make-atomic-fxbox 0))
                 (go   (make-atomic-fxbox 0)))
             (call-with-continuation-prompt
              (lambda ()
                (+ 1 (call-with-one-shot-composable-continuation
                      (lambda (k) (set! saved k) 0)
                      t)))
              t)
             (let ((ths
                    (let loop ((i 0) (acc '()))
                      (if (= i nthreads)
                          acc
                          (let ((th (make-thread
                                     (lambda ()
                                       (let wait ()
                                         (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                                           (wait)))
                                       (guard (e ((consumed-continuation-error? e)
                                                  (atomic-fxbox+/fetch! cce 1)))
                                         (when (= (saved 41) 42)
                                           (atomic-fxbox+/fetch! wins 1)))))))
                            (thread-start! th)
                            (loop (+ i 1) (cons th acc)))))))
               (atomic-fxbox+/fetch! go 1 (memory-order release))
               (for-each thread-join! ths))
             (unless (and (= (atomic-fxbox-ref wins) 1)
                          (= (atomic-fxbox-ref cce) (- nthreads 1))
                          (eq? (one-shot-continuation-state saved) 'consumed))
               (set! all-exact? #f))
             (rloop (+ r 1)))))
       (test-equal 'smp-at-most-once-race #t all-exact?))

     ;; 2. Concurrent promote vs. invoke linearizability:
     ;;    Either promote wins (all workers succeed, state=promoted)
     ;;    or 1 worker wins (promote raises consumed-continuation-error?, state=consumed).
     (let ((rounds 40)
           (all-linearizable? #t))
       (let rloop ((r 0))
         (when (< r rounds)
           (let ((t (make-continuation-prompt-tag 'smp-prom-race))
                 (saved #f)
                 (wins (make-atomic-fxbox 0))
                 (prom-ok (make-atomic-fxbox 0))
                 (prom-cce (make-atomic-fxbox 0))
                 (go (make-atomic-fxbox 0)))
             (call-with-continuation-prompt
              (lambda ()
                (* 3 (call-with-one-shot-composable-continuation
                      (lambda (k) (set! saved k) 0)
                      t)))
              t)
             (let* ((pt (make-thread
                         (lambda ()
                           (let wait ()
                             (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                               (wait)))
                           (guard (e ((consumed-continuation-error? e)
                                      (atomic-fxbox+/fetch! prom-cce 1)))
                             (when (promote-one-shot-continuation! saved)
                               (atomic-fxbox+/fetch! prom-ok 1))))))
                    (workers
                     (let loop ((i 0) (acc '()))
                       (if (= i (- nthreads 1))
                           acc
                           (let ((th (make-thread
                                      (lambda ()
                                        (let wait ()
                                          (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                                            (wait)))
                                        (guard (e ((consumed-continuation-error? e) #f))
                                          (when (= (saved 7) 21)
                                            (atomic-fxbox+/fetch! wins 1)))))))
                             (thread-start! th)
                             (loop (+ i 1) (cons th acc)))))))
               (thread-start! pt)
               (atomic-fxbox+/fetch! go 1 (memory-order release))
               (thread-join! pt)
               (for-each thread-join! workers))
             (let ((p-won (= (atomic-fxbox-ref prom-ok) 1))
                   (p-cce (= (atomic-fxbox-ref prom-cce) 1))
                   (w-cnt (atomic-fxbox-ref wins)))
               (unless (if p-won
                           (and (= w-cnt (- nthreads 1))
                                (not p-cce)
                                (eq? (one-shot-continuation-state saved) 'promoted))
                           (and (= w-cnt 1)
                                p-cce
                                (eq? (one-shot-continuation-state saved) 'consumed)))
                 (set! all-linearizable? #f)))
             (rloop (+ r 1)))))
       (test-equal 'smp-promote-vs-invoke-race #t all-linearizable?))

     ;; 3. Cross-thread promoted replay with per-thread parameterization & GC stress
     (let ((p (make-parameter 0))
           (saved #f)
           (iters 30))
       (parameterize ((p -999))
         (call-with-continuation-prompt
          (lambda ()
            (call-with-one-shot-composable-continuation (lambda (k) (set! saved k)))
            (p))))
       (promote-one-shot-continuation! saved)
       (let ((ths
              (let loop ((i 0) (acc '()))
                (if (= i nthreads)
                    acc
                    (let* ((tid (+ i 1))
                           (th (make-thread
                                (lambda ()
                                  (let iloop ((j 0) (ok? #t))
                                    (if (= j iters)
                                        ok?
                                        (let ((expected (+ (* tid 1000) j)))
                                          (when (= (modulo j 10) 0) (##gc))
                                          (let ((got (parameterize ((p expected)) (saved))))
                                            (iloop (+ j 1) (and ok? (= got expected)))))))))))
                      (thread-start! th)
                      (loop (+ i 1) (cons th acc)))))))
         (for-each (lambda (th) (test-equal 'smp-cross-thread-param #t (thread-join! th)))
                   ths))

     ;; 4. Concurrent read-only inspection (`one-shot-continuation-marks`,
     ;;    `one-shot-continuation-prompt-available?`, `one-shot-continuation-state`)
     ;;    racing against consumption (Invariant I6: total, non-throwing, zero torn state)
     (let ((rounds 40)
           (all-clean? #t))
       (let rloop ((r 0))
         (when (< r rounds)
           (let ((t (make-continuation-prompt-tag 'smp-inspect-race))
                 (saved #f)
                 (go (make-atomic-fxbox 0))
                 (bad (make-atomic-fxbox 0)))
             (call-with-continuation-prompt
              (lambda ()
                (with-continuation-mark 'trace-key 'live-mark
                  (begin
                    (call-with-one-shot-composable-continuation
                     (lambda (k) (set! saved k) 'cap)
                     t)
                    'resumed)))
              t)
             (let* ((consumer
                     (make-thread
                      (lambda ()
                        (let wait ()
                          (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                            (wait)))
                        (saved))))
                    (observers
                     (let loop ((i 0) (acc '()))
                       (if (= i (- nthreads 1))
                           acc
                           (let ((th (make-thread
                                      (lambda ()
                                        (let wait ()
                                          (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                                            (wait)))
                                        (guard (e (#t (atomic-fxbox+/fetch! bad 1)))
                                          (let* ((st (one-shot-continuation-state saved))
                                                 (ms (one-shot-continuation-marks saved t))
                                                 (mv (continuation-mark-set-first ms 'trace-key 'empty))
                                                 (pa (one-shot-continuation-prompt-available? t saved)))
                                            (unless (and (or (eq? st 'live) (eq? st 'consumed))
                                                         (or (eq? mv 'live-mark) (eq? mv 'empty))
                                                         (boolean? pa))
                                              (atomic-fxbox+/fetch! bad 1))))))))
                             (thread-start! th)
                             (loop (+ i 1) (cons th acc)))))))
               (thread-start! consumer)
               (atomic-fxbox+/fetch! go 1 (memory-order release))
               (thread-join! consumer)
               (for-each thread-join! observers))
             (unless (and (= (atomic-fxbox-ref bad) 0)
                          (eq? (one-shot-continuation-state saved) 'consumed)
                          (eq? (continuation-mark-set-first
                                (one-shot-continuation-marks saved t)
                                'trace-key 'empty)
                               'empty))
               (set! all-clean? #f))
             (rloop (+ r 1)))))
       (test-equal 'smp-concurrent-inspection-total #t all-clean?)))))
  (else
   (test-assert 'single-thread-fallback #t)))

(test-end)
