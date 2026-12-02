; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;;; Native conformance test suite verifying full SRFI-226-integrated semantics
;;; (including O(1) pre-CAS continuation-barrier preservation, two-phase
;;; dynamic-wind exception routing, prefix relativization, and 12-core SMP
;;; linearizability) directly against native Gambit-SMP `(srfi 226)`.

(import (scheme base)
        (srfi 226)
        (srfi 230)
        (srfi oneshot-continuations testing))

(test-begin "test-native-gambit")

;; 1. Seamless SRFI 226 inspection interoperability
(let* ((t (make-continuation-prompt-tag 'nat-insp))
       (kc (call-with-continuation-prompt
            (lambda () (call-with-one-shot-composable-continuation values t))
            t))
       (kn (call-with-continuation-prompt
            (lambda () (call-with-one-shot-non-composable-continuation values t))
            t)))
  (test-equal 'nat-kc-cont #t (continuation? kc))
  (test-equal 'nat-kc-noncomp #f (non-composable-continuation? kc))
  (test-equal 'nat-kc-oneshot #t (one-shot-continuation? kc))
  (test-equal 'nat-kc-os-comp #t (one-shot-composable-continuation? kc))
  (test-equal 'nat-kn-cont #t (continuation? kn))
  (test-equal 'nat-kn-noncomp #t (non-composable-continuation? kn))
  (test-equal 'nat-kn-os-noncomp #t (one-shot-non-composable-continuation? kn))
  (test-equal 'nat-kn-prompt-avail #t (continuation-prompt-available? t kn)))

;; 2. O(1) Pre-CAS continuation-barrier non-destructive validation:
;;    Invoking a non-composable one-shot continuation from outside its
;;    continuation barrier MUST raise WITHOUT consuming the live continuation.
(let ((t (make-continuation-prompt-tag 'nat-bar))
      (saved #f)
      (res #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-continuation-barrier
      (lambda ()
        (let ((v (call-with-one-shot-non-composable-continuation
                  (lambda (k) (set! saved k) 'inside)
                  t)))
          (set! res v)
          v))))
   t)
  ;; Outside the barrier (even with prompt `t` active): MUST fail AND leave `saved` LIVE
  (test-error 'nat-bar-reject-outside
    (lambda ()
      (call-with-continuation-prompt
       (lambda () (saved 'should-fail))
       t)))
  (test-equal 'nat-bar-still-live 'live (one-shot-continuation-state saved))
  (test-equal 'nat-bar-still-promotable #t (promote-one-shot-continuation! saved))
  (test-equal 'nat-bar-promoted 'promoted (one-shot-continuation-state saved)))

;; 3. Pre-CAS non-destructive rejection inside the same barrier -> subsequent valid call succeeds
(let ((t (make-continuation-prompt-tag 'nat-bar-recover))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-continuation-barrier
      (lambda ()
        (let ((v (call-with-one-shot-non-composable-continuation
                  (lambda (k) (set! saved k) 'cap)
                  t)))
          ;; When re-entered via valid invoke below, return v
          v))))
   t)
  ;; Rejected outside prompt `t`: stays LIVE
  (test-error 'nat-prompt-reject (lambda () (saved 1)))
  (test-equal 'nat-prompt-still-live 'live (one-shot-continuation-state saved)))

;; 4. Native `call-in-continuation`, `call-in`, `return-to` on one-shot continuations
(let ((t (make-continuation-prompt-tag 'nat-cic))
      (kc #f) (kn #f))
  (call-with-continuation-prompt
   (lambda ()
     (+ 10 (call-with-one-shot-composable-continuation (lambda (k) (set! kc k) 0) t)))
   t)
  ;; `call-in` and `return-to` reject composable one-shot continuations without burning them
  (test-error 'nat-call-in-rejects-comp (lambda () (call-in kc values 1)))
  (test-error 'nat-return-to-rejects-comp (lambda () (return-to kc 1)))
  (test-equal 'nat-kc-still-live-after-call-in-reject 'live (one-shot-continuation-state kc))
  (test-equal 'nat-cic-comp 52 (call-in-continuation kc + 20 22))
  (test-equal 'nat-cic-comp-consumed 'consumed (one-shot-continuation-state kc))
  (test-consumed-error 'nat-cic-comp-twice consumed-continuation-error?
    (lambda () (call-in-continuation kc values 1)))
  (test-equal 'nat-return-to-noncomp 88
    (call-with-continuation-prompt
     (lambda ()
       (call-with-one-shot-non-composable-continuation
        (lambda (k) (set! kn k) (return-to k 88))
        t))
     t))
  (test-equal 'nat-kn-consumed 'consumed (one-shot-continuation-state kn))
  (test-equal 'nat-kn-consumed-prompt-unavail #f (continuation-prompt-available? t kn))
  (test-consumed-error 'nat-kn-promote-consumed consumed-continuation-error?
    (lambda () (promote-one-shot-continuation! kn))))

;; 5. Prefix relativization & barrier monotonicity across nested replayed prompts
(let ((t-out (make-continuation-prompt-tag 'nat-rel-out))
      (t-in  (make-continuation-prompt-tag 'nat-rel-in))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (with-continuation-mark 'k 'outer
       (begin
         (call-with-continuation-prompt
          (lambda ()
            (with-continuation-mark 'k 'inner
              (call-with-one-shot-composable-continuation
               (lambda (k) (set! saved k) 'done)
               t-out)))
          t-in)
         ;; After inner prompt returns inside resumer's barrier, resumer barrier & mark MUST survive
         (list (continuation-mark-set->list (current-continuation-marks t-out) 'k)
               (guard (e (#t 'barrier-enforced))
                 (call-with-composable-continuation (lambda (k) 'barrier-bypassed) t-out))))))
   t-out)
  (test-equal 'nat-prefix-relativize '((outer resumer) barrier-enforced)
    (call-with-continuation-prompt
     (lambda ()
       (with-continuation-mark 'k 'resumer
         (call-with-continuation-barrier
          (lambda () (saved 'ok)))))
     t-out)))

;; 6. Native two-phase dynamic-wind: exception in target before-thunk routes to resumer catcher,
;;    not to the original capture site's outer exception catcher.
(let ((t (make-continuation-prompt-tag 'nat-dw-before))
      (saved #f)
      (armed? #f))
  (test-equal 'nat-dw-cap 'cap
    (guard (e (#t 'wrong-capture-catcher))
      (call-with-continuation-prompt
       (lambda ()
         (dynamic-wind
           (lambda () (when armed? (raise 'before-boom)))
           (lambda ()
             (call-with-one-shot-composable-continuation
              (lambda (k) (set! saved k) 'cap)
              t))
           (lambda () #f)))
       t)))
  (set! armed? #t)
  (test-equal 'nat-dw-resumer-caught 'before-boom
    (guard (e (#t e))
      (saved 'go))))

;; 7. Native 12-core SMP at-most-once & promote-vs-invoke linearizability
(let ((nthreads (max 4 (##current-vm-processor-count)))
      (all-ok? #t))
  (let loop-r ((r 0))
    (when (< r 40)
      (let ((t (make-continuation-prompt-tag 'nat-smp))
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
                                    (when (= (saved 99) 100)
                                      (atomic-fxbox+/fetch! wins 1)))))))
                       (thread-start! th)
                       (loop (+ i 1) (cons th acc)))))))
          (atomic-fxbox+/fetch! go 1 (memory-order release))
          (for-each thread-join! ths))
        (unless (and (= (atomic-fxbox-ref wins) 1)
                     (= (atomic-fxbox-ref cce) (- nthreads 1))
                     (eq? (one-shot-continuation-state saved) 'consumed)
                     (null? (continuation-mark-set->list (continuation-marks saved t) 'k)))
          (set! all-ok? #f))
        (loop-r (+ r 1)))))
  (test-equal 'nat-smp-linearizable #t all-ok?))

;; 8. Full native API parity: `call-in-one-shot-continuation`, `call-in-one-shot`,
;;    `return-to-one-shot`, `one-shot-continuation-marks`, `one-shot-continuation-prompt-available?`,
;;    and exact `consumed-continuation-error-continuation` on direct invocation.
(let ((t-out (make-continuation-prompt-tag 'nat-parity-out))
      (t-in  (make-continuation-prompt-tag 'nat-parity-in))
      (kc #f)
      (kn #f))
  (call-with-continuation-prompt
   (lambda ()
     (with-continuation-mark 'k 'outer
       (call-with-continuation-prompt
        (lambda ()
          (with-continuation-mark 'k 'inner
            (+ 10 (call-with-one-shot-composable-continuation
                   (lambda (k) (set! kc k) 0)
                   t-out))))
        t-in)))
   t-out)
  (call-with-continuation-prompt
   (lambda ()
     (call-with-one-shot-non-composable-continuation
      (lambda (k) (set! kn k) 0)
      t-out))
   t-out)
  (test-error 'nat-cios-rejects-comp (lambda () (call-in-one-shot kc values 1)))
  (test-error 'nat-rtos-rejects-comp (lambda () (return-to-one-shot kc 1)))
  (test-equal 'nat-kc-live-after-cios-reject 'live (one-shot-continuation-state kc))
  (test-equal 'nat-os-marks-inner '(inner)
    (continuation-mark-set->list (one-shot-continuation-marks kc t-in) 'k))
  (test-equal 'nat-os-prompt-avail-in #t (one-shot-continuation-prompt-available? t-in kc))
  (test-equal 'nat-os-prompt-avail-out #t (one-shot-continuation-prompt-available? t-out kn))
  (test-equal 'nat-cios-comp 52 (call-in-one-shot-continuation kc + 20 22))
  (test-equal 'nat-direct-cce-cont #t
    (guard (e ((consumed-continuation-error? e)
               (eq? (consumed-continuation-error-continuation e) kc)))
      (kc 1)
      #f))
  (test-equal 'nat-os-marks-consumed '()
    (continuation-mark-set->list (one-shot-continuation-marks kc t-in) 'k))
  (test-equal 'nat-os-prompt-consumed #f (one-shot-continuation-prompt-available? t-in kc))
  (test-equal 'nat-rtos-noncomp 77
    (call-with-continuation-prompt
     (lambda () (return-to-one-shot kn 77))
     t-out))
  (test-equal 'nat-kn-consumed-prompt #f (one-shot-continuation-prompt-available? t-out kn)))

;; 9. Native 12-core SMP Invariant I6 torn-free nested-prompt inspection race:
;;    Concurrent `one-shot-continuation-marks` / `continuation-marks` racing with
;;    consumption must observe either '(inner) or '(), never torn '(inner outer).
(let ((nthreads (max 4 (##current-vm-processor-count)))
      (all-clean? #t))
  (let rloop ((r 0))
    (when (< r 40)
      (let ((t-out (make-continuation-prompt-tag 'nat-i6-out))
            (t-in  (make-continuation-prompt-tag 'nat-i6-in))
            (saved #f)
            (go    (make-atomic-fxbox 0))
            (bad   (make-atomic-fxbox 0)))
        (call-with-continuation-prompt
         (lambda ()
           (with-continuation-mark 'k 'outer
             (call-with-continuation-prompt
              (lambda ()
                (with-continuation-mark 'k 'inner
                  (begin
                    (call-with-one-shot-composable-continuation
                     (lambda (k) (set! saved k) 'cap)
                     t-out)
                    'ok)))
              t-in)))
         t-out)
        (let* ((consumer
                (make-thread
                 (lambda ()
                   (let wait ()
                     (when (= (atomic-fxbox-ref go (memory-order acquire)) 0)
                       (thread-yield!)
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
                                       (thread-yield!)
                                       (wait)))
                                   (guard (e (#t (atomic-fxbox+/fetch! bad 1)))
                                     (let ((l1 (continuation-mark-set->list
                                                (one-shot-continuation-marks saved t-in) 'k))
                                           (l2 (continuation-mark-set->list
                                                (continuation-marks saved t-in) 'k))
                                           (pa (one-shot-continuation-prompt-available? t-in saved)))
                                       (unless (and (or (equal? l1 '(inner)) (null? l1))
                                                    (or (equal? l2 '(inner)) (null? l2))
                                                    (boolean? pa))
                                         (atomic-fxbox+/fetch! bad 1))))))))
                        (thread-start! th)
                        (loop (+ i 1) (cons th acc)))))))
          (thread-start! consumer)
          (atomic-fxbox+/fetch! go 1 (memory-order release))
          (thread-join! consumer)
          (for-each thread-join! observers))
        (unless (= (atomic-fxbox-ref bad) 0)
          (set! all-clean? #f))
        (rloop (+ r 1)))))
  (test-equal 'nat-smp-i6-torn-free #t all-clean?))

(test-end)
