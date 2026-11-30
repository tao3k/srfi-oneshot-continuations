;;;============================================================================
;;; Unit & Multi-Core SMP Linearizability Tests for
;;; (srfi oneshot-continuations) Portable Reference Implementation
;;;============================================================================

(import (scheme base)
        (scheme write)
        (only (srfi 226)
              make-continuation-prompt-tag
              call-with-continuation-prompt
              abort-current-continuation)
        (only (srfi 230)
              make-atomic-fxbox
              atomic-fxbox-ref
              atomic-fxbox+/fetch!)
        (srfi oneshot-continuations))

(define *tests* 0)
(define *failures* 0)

(define (check-equal name expected actual)
  (set! *tests* (+ *tests* 1))
  (unless (equal? expected actual)
    (set! *failures* (+ *failures* 1))
    (display "FAIL ") (display name)
    (display ": expected ") (write expected)
    (display ", got ") (write actual) (newline)))

(define (raises? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

;; 1. Basic one-shot composable continuation consumption & double-invoke rejection
(let ((t (make-continuation-prompt-tag 'basic-comp))
      (saved #f))
  (check-equal 'comp-capture 10
    (call-with-continuation-prompt
     (lambda ()
       (+ 1 (call-with-one-shot-composable-continuation
             (lambda (k)
               (set! saved k)
               9)
             t)))
     t))
  (check-equal 'comp-pred #t (one-shot-continuation? saved))
  (check-equal 'comp-not-consumed #f (one-shot-continuation-consumed? saved))
  (check-equal 'comp-not-promoted #f (one-shot-continuation-promoted? saved))
  (check-equal 'comp-first-invoke 42 (saved 41))
  (check-equal 'comp-consumed #t (one-shot-continuation-consumed? saved))
  (check-equal 'comp-second-reject #t (raises? (lambda () (saved 1))))
  (check-equal 'comp-promote-after-consume #t
    (raises? (lambda () (promote-one-shot-continuation! saved)))))

;; 2. COW Promotion: LIVE -> MULTISHOT idempotency & multi-shot replay
(let ((t (make-continuation-prompt-tag 'cow-promote))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (* 2 (call-with-one-shot-composable-continuation
           (lambda (k) (set! saved k) 0)
           t)))
   t)
  (check-equal 'promote-1 #t (promote-one-shot-continuation! saved))
  (check-equal 'promote-2 #t (promote-one-shot-continuation! saved))
  (check-equal 'promoted-pred #t (one-shot-continuation-promoted? saved))
  (check-equal 'promoted-not-consumed #f (one-shot-continuation-consumed? saved))
  (check-equal 'promoted-replay '(10 20 30) (list (saved 5) (saved 10) (saved 15))))

;; 3. Non-destructive pre-CAS validation for non-composable one-shot continuation
(let ((t (make-continuation-prompt-tag 'precheck))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (call/1cc (lambda (k) (set! saved k) 'init) t))
   t)
  ;; Outside prompt `t`: MUST raise WITHOUT consuming `saved`
  (check-equal 'precheck-reject #t (raises? (lambda () (saved 99))))
  (check-equal 'precheck-still-live #f (one-shot-continuation-consumed? saved))
  ;; Re-install prompt `t`: `saved` MUST still succeed once!
  (check-equal 'precheck-recover 99
    (call-with-continuation-prompt
     (lambda () (saved 99))
     t))
  (check-equal 'precheck-now-consumed #t (one-shot-continuation-consumed? saved)))

;; 4. `call-in-one-shot-continuation` with multiple arguments & zero/multi values
(let ((t (make-continuation-prompt-tag 'call-in))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (+ 100 (call-with-one-shot-composable-continuation
             (lambda (k) (set! saved k) 0)
             t)))
   t)
  (check-equal 'call-in-args 142 (call-in-one-shot-continuation saved + 20 22))
  (check-equal 'call-in-consumed #t (one-shot-continuation-consumed? saved)))

;; 5. Parameterization isolation across composable one-shot continuation
(let ((p (make-parameter 1))
      (saved #f))
  (parameterize ((p 2))
    (call-with-continuation-prompt
     (lambda ()
       (call-with-one-shot-composable-continuation (lambda (k) (set! saved k)))
       (p))))
  (promote-one-shot-continuation! saved)
  (check-equal 'param-delim '(1 3)
    (list (saved) (parameterize ((p 3)) (saved)))))

;; 6. Multi-core SMP linearizability tests (on Gambit threads)
(cond-expand
  (gambit
   (let ((nthreads (max 4 (##current-vm-processor-count))))
     ;; 6a. N threads racing to consume the same LIVE one-shot continuation:
     ;;     EXACTLY 1 thread must succeed; all other N-1 must raise.
     (let ((rounds 40)
           (all-exact? #t))
       (let rloop ((r 0))
         (when (< r rounds)
           (let ((t (make-continuation-prompt-tag 'race))
                 (saved #f)
                 (wins (make-atomic-fxbox 0))
                 (errs (make-atomic-fxbox 0))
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
                                         (when (= (atomic-fxbox-ref go) 0) (wait)))
                                       (guard (e (#t (atomic-fxbox+/fetch! errs 1)))
                                         (let ((v (saved 41)))
                                           (when (= v 42)
                                             (atomic-fxbox+/fetch! wins 1))))))))
                            (thread-start! th)
                            (loop (+ i 1) (cons th acc)))))))
               (atomic-fxbox+/fetch! go 1)
               (for-each thread-join! ths))
             (unless (and (= (atomic-fxbox-ref wins) 1)
                          (= (atomic-fxbox-ref errs) (- nthreads 1))
                          (one-shot-continuation-consumed? saved))
               (set! all-exact? #f))
             (rloop (+ r 1)))))
       (check-equal 'smp-at-most-once-race #t all-exact?))

     ;; 6b. Concurrent promote vs. invoke linearizability:
     ;;     Either promote wins (all invocations succeed) or 1 invoke wins (promote raises).
     (let ((rounds 40)
           (all-linearizable? #t))
       (let rloop ((r 0))
         (when (< r rounds)
           (let ((t (make-continuation-prompt-tag 'prom-race))
                 (saved #f)
                 (wins (make-atomic-fxbox 0))
                 (prom-ok (make-atomic-fxbox 0))
                 (go (make-atomic-fxbox 0)))
             (call-with-continuation-prompt
              (lambda ()
                (* 3 (call-with-one-shot-composable-continuation
                      (lambda (k) (set! saved k) 0)
                      t)))
              t)
             (let* ((pt (make-thread
                         (lambda ()
                           (let wait () (when (= (atomic-fxbox-ref go) 0) (wait)))
                           (guard (e (#t #f))
                             (when (promote-one-shot-continuation! saved)
                               (atomic-fxbox+/fetch! prom-ok 1))))))
                    (workers
                     (let loop ((i 0) (acc '()))
                       (if (= i (- nthreads 1))
                           acc
                           (let ((th (make-thread
                                      (lambda ()
                                        (let wait () (when (= (atomic-fxbox-ref go) 0) (wait)))
                                        (guard (e (#t #f))
                                          (when (= (saved 7) 21)
                                            (atomic-fxbox+/fetch! wins 1)))))))
                             (thread-start! th)
                             (loop (+ i 1) (cons th acc)))))))
               (thread-start! pt)
               (atomic-fxbox+/fetch! go 1)
               (thread-join! pt)
               (for-each thread-join! workers))
             (let ((p-won (= (atomic-fxbox-ref prom-ok) 1))
                   (w-cnt (atomic-fxbox-ref wins)))
               (unless (if p-won
                           (and (= w-cnt (- nthreads 1))
                                (one-shot-continuation-promoted? saved))
                           (and (= w-cnt 1)
                                (one-shot-continuation-consumed? saved)))
                 (set! all-linearizable? #f)))
             (rloop (+ r 1)))))
       (check-equal 'smp-promote-vs-invoke-race #t all-linearizable?))))
  (else))

(display "=== ") (display *tests*) (display " tests, ")
(display *failures*) (display " failures ===") (newline)
(when (> *failures* 0)
  (exit 1))
