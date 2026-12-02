; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;;; Control-flow semantics tests: multiple values, dynamic-wind, exception
;;; isolation, parameterization delimiting, marks, and opt-in multi-shot amb.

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
        (srfi oneshot-continuations)
        (srfi oneshot-continuations testing))

(test-begin "test-semantics")

;; 1. Zero, single, and multiple argument/value delivery
(let ((tag (make-continuation-prompt-tag 'mv))
      (k0 #f) (k3 #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-values
      (lambda () (call-with-one-shot-composable-continuation (lambda (k) (set! k0 k) (values)) tag))
      list))
   tag)
  (call-with-continuation-prompt
   (lambda ()
     (call-with-values
      (lambda () (call-with-one-shot-composable-continuation (lambda (k) (set! k3 k) (values 0)) tag))
      list))
   tag)
  (test-equal 'mv-0 '() (k0))
  (test-equal 'mv-3 '(a b c) (k3 'a 'b 'c)))

;; 2. Application exception inside resumed body is NOT misclassified as consumed-continuation-error?
(let ((tag (make-continuation-prompt-tag 'exn-distinguish))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (let ((v (call-with-one-shot-composable-continuation
               (lambda (k) (set! saved k) 'init)
               tag)))
       (when (eq? v 'boom) (raise 'app-error))
       v))
   tag)
  (test-equal 'exn-not-consumed-err '(app-error #f #t)
    (guard (e (#t (list e
                        (consumed-continuation-error? e)
                        (one-shot-continuation-consumed? saved))))
      (saved 'boom))))

;; 3. dynamic-wind ordering across one-shot composable replay
(let ((tag (make-continuation-prompt-tag 'dw-order))
      (log '())
      (saved #f))
  (define (record! x) (set! log (cons x log)))
  (call-with-continuation-prompt
   (lambda ()
     (dynamic-wind
       (lambda () (record! 'enter))
       (lambda ()
         (let ((v (call-with-one-shot-composable-continuation
                   (lambda (k) (set! saved k) 'captured)
                   tag)))
           (record! v)
           v))
       (lambda () (record! 'exit))))
   tag)
  (test-equal 'dw-first '(enter captured exit) (reverse log))
  (set! log '())
  (test-equal 'dw-replay-res 'resumed (saved 'resumed))
  (test-equal 'dw-replay-log '(enter resumed exit) (reverse log)))

;; 4. Parameterization delimiting across one-shot composable & promoted continuations
(let ((p (make-parameter 1))
      (q (make-parameter 10))
      (saved #f))
  (parameterize ((p 2))
    (call-with-continuation-prompt
     (lambda ()
       (parameterize ((q 20))
         (call-with-one-shot-composable-continuation (lambda (k) (set! saved k)))
         (list (p) (q))))))
  (promote-one-shot-continuation! saved)
  (test-equal 'param-delim '((1 20) (3 20))
    (list (saved) (parameterize ((p 3)) (saved)))))

;; 5. Resumer marks preserved across one-shot composable replay
(let ((tag (make-continuation-prompt-tag 'resumer-marks))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (with-continuation-mark 'm 'captured
       (begin
         (call-with-one-shot-composable-continuation
          (lambda (k) (set! saved k))
          tag)
         (continuation-mark-set->list (current-continuation-marks) 'm))))
   tag)
  (test-equal 'marks-rebased '(captured resumer)
    (with-continuation-mark 'm 'resumer
      (saved))))

;; 6. Opt-in multi-shot backtracking (`amb`) built over one-shot capture + COW promotion
(let ((tag (make-continuation-prompt-tag 'amb)))
  (define (choose xs)
    (call-with-one-shot-composable-continuation
     (lambda (k)
       (promote-one-shot-continuation! k)
       (abort-current-continuation
        tag
        (lambda ()
          (apply append
                 (map (lambda (x)
                        (call-with-continuation-prompt
                         (lambda () (k x))
                         tag))
                      xs)))))
     tag))
  (test-equal 'amb-product '(11 21 12 22)
    (call-with-continuation-prompt
     (lambda ()
       (let ((a (choose '(1 2)))
             (b (choose '(10 20))))
         (list (+ a b))))
     tag)))

;; 7. Exception inside call-in-one-shot-continuation proc leaves k irreversibly consumed
(let ((tag (make-continuation-prompt-tag 'cic-exn))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (+ 1 (call-with-one-shot-composable-continuation
           (lambda (k) (set! saved k) 0)
           tag)))
   tag)
  (test-equal 'cic-proc-boom '(proc-boom #f consumed)
    (guard (e (#t (list e
                        (consumed-continuation-error? e)
                        (one-shot-continuation-state saved))))
      (call-in-one-shot-continuation saved (lambda () (raise 'proc-boom)))))
  (test-assert 'cic-still-consumed
    (guard (e ((consumed-continuation-error? e) #t) (else #f))
      (saved 5)
      #f)))

;; 8. Abandoning a live one-shot continuation captured inside dynamic-wind does NOT re-run after-thunk
(let ((tag (make-continuation-prompt-tag 'dw-abandon))
      (after-count 0)
      (abandoned #f))
  (call-with-continuation-prompt
   (lambda ()
     (dynamic-wind
       (lambda () #f)
       (lambda ()
         (call-with-one-shot-composable-continuation
          (lambda (k) (set! abandoned k) 'left-live)
          tag))
       (lambda () (set! after-count (+ after-count 1)))))
   tag)
  (test-equal 'dw-abandon-live 'live (one-shot-continuation-state abandoned))
  (set! abandoned #f)
  (test-equal 'dw-abandon-after-once 1 after-count))

;; 9. Composable one-shot capture across a continuation barrier raises at capture time
(let ((tag (make-continuation-prompt-tag 'bar-capture)))
  (test-assert 'comp-capture-blocked-by-barrier
    (call-with-continuation-prompt
     (lambda ()
       (guard (e (#t #t))
         (call-with-continuation-barrier
          (lambda ()
            (call-with-one-shot-composable-continuation
             (lambda (k) (k 1))
             tag)))
         #f))
     tag)))

;; 10. Multiple values (0 and 3) through non-composable one-shot & return-to-one-shot
(let ((tag (make-continuation-prompt-tag 'nc-mv))
      (k0 #f) (k3 #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-values
      (lambda ()
        (call-with-one-shot-non-composable-continuation
         (lambda (k) (set! k0 k) (values))
         tag))
      list))
   tag)
  (call-with-continuation-prompt
   (lambda ()
     (call-with-values
      (lambda ()
        (call-with-one-shot-non-composable-continuation
         (lambda (k) (set! k3 k) (values 0))
         tag))
      list))
   tag)
  (test-equal 'nc-mv-0 '()
    (call-with-continuation-prompt (lambda () (return-to-one-shot k0)) tag))
  (test-equal 'nc-mv-3 '(x y z)
    (call-with-continuation-prompt (lambda () (return-to-one-shot k3 'x 'y 'z)) tag)))

(test-end)
