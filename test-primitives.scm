; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

;;; Unit tests for conditions, atomic three-state lifecycle, non-destructive
;;; pre-CAS validation, predicates, and inspection.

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

(test-begin "test-primitives")

;; 1. Consumed-continuation error condition object
(let ((err1 (make-consumed-continuation-error "consumed"))
      (err2 (make-consumed-continuation-error "consumed-k" 'dummy-k)))
  (test-assert 'cce-pred-1 (consumed-continuation-error? err1))
  (test-assert 'cce-pred-2 (consumed-continuation-error? err2))
  (test-equal  'cce-pred-false #f (consumed-continuation-error? 'not-err))
  (test-equal  'cce-msg-1 "consumed" (consumed-continuation-error-message err1))
  (test-equal  'cce-cont-1 #f (consumed-continuation-error-continuation err1))
  (test-equal  'cce-msg-2 "consumed-k" (consumed-continuation-error-message err2))
  (test-equal  'cce-cont-2 'dummy-k (consumed-continuation-error-continuation err2))
  (test-error  'cce-bad-msg (lambda () (make-consumed-continuation-error 123))))

;; 2. Composable one-shot lifecycle: live -> consumed, condition identity
(let ((tag (make-continuation-prompt-tag 'comp-life))
      (saved #f))
  (test-equal 'comp-capture 10
    (call-with-continuation-prompt
     (lambda ()
       (+ 1 (call-with-one-shot-composable-continuation
             (lambda (k) (set! saved k) 9)
             tag)))
     tag))
  (test-equal 'comp-pred #t (one-shot-continuation? saved))
  (test-equal 'comp-kind-comp #t (one-shot-composable-continuation? saved))
  (test-equal 'comp-kind-noncomp #f (one-shot-non-composable-continuation? saved))
  (test-equal 'comp-state-live 'live (one-shot-continuation-state saved))
  (test-equal 'comp-not-consumed #f (one-shot-continuation-consumed? saved))
  (test-equal 'comp-not-promoted #f (one-shot-continuation-promoted? saved))
  (test-equal 'comp-non-cont-state #f (one-shot-continuation-state values))
  (test-equal 'comp-first-invoke 42 (saved 41))
  (test-equal 'comp-state-consumed 'consumed (one-shot-continuation-state saved))
  (test-equal 'comp-consumed-pred #t (one-shot-continuation-consumed? saved))
  (test-equal 'comp-not-promoted-after-consume #f (one-shot-continuation-promoted? saved))
  ;; Second invocation raises consumed-continuation-error carrying `saved`
  (test-equal 'comp-second-err-obj #t
    (guard (e (#t (and (consumed-continuation-error? e)
                       (eq? (consumed-continuation-error-continuation e) saved))))
      (saved 1)
      #f))
  ;; Promoting a consumed continuation raises consumed-continuation-error
  (test-consumed-error 'comp-promote-consumed consumed-continuation-error?
    (lambda () (promote-one-shot-continuation! saved)))
  ;; Inspecting marks of a consumed continuation returns an empty mark set (space-safe cleared)
  (test-equal 'comp-marks-consumed-empty '()
    (continuation-mark-set->list (one-shot-continuation-marks saved tag) 'k tag)))

;; 3. COW Promotion: live -> promoted (idempotent) & concurrent multi-shot replay
(let ((tag (make-continuation-prompt-tag 'promote-life))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (* 2 (call-with-one-shot-composable-continuation
           (lambda (k) (set! saved k) 0)
           tag)))
   tag)
  (test-equal 'promote-1 #t (promote-one-shot-continuation! saved))
  (test-equal 'promote-2 #t (promote-one-shot-continuation! saved))
  (test-equal 'promote-state 'promoted (one-shot-continuation-state saved))
  (test-equal 'promote-pred #t (one-shot-continuation-promoted? saved))
  (test-equal 'promote-still-oneshot #t (one-shot-continuation? saved))
  (test-equal 'promote-replay '(10 20 30) (list (saved 5) (saved 10) (saved 15)))
  (test-equal 'promote-state-unchanged 'promoted (one-shot-continuation-state saved)))

;; 4. Non-composable one-shot capture, alias `call/1cc`, and non-destructive pre-CAS validation
(let ((t1 (make-continuation-prompt-tag 'nc-1))
      (t2 (make-continuation-prompt-tag 'nc-2))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-continuation-prompt
      (lambda ()
        (call-with-one-shot-non-composable-continuation
         (lambda (k) (set! saved k) 'init)
         t1))
      t2))
   t1)
  (test-equal 'nc-kind #t (one-shot-non-composable-continuation? saved))
  (test-equal 'nc-not-comp #f (one-shot-composable-continuation? saved))
  (test-equal 'nc-prompt-t1 #t (one-shot-continuation-prompt-available? t1 saved))
  (test-equal 'nc-prompt-t2 #t (one-shot-continuation-prompt-available? t2 saved))
  ;; Invoking outside `t1` MUST raise WITHOUT consuming `saved`
  (test-error 'nc-outside-reject (lambda () (saved 99)))
  (test-equal 'nc-still-live 'live (one-shot-continuation-state saved))
  ;; Reinstalling `t1` lets `saved` succeed once
  (test-equal 'nc-recover 99
    (call-with-continuation-prompt (lambda () (saved 99)) t1))
  (test-equal 'nc-now-consumed 'consumed (one-shot-continuation-state saved))
  (test-equal 'nc-consumed-prompt-t1 #f (one-shot-continuation-prompt-available? t1 saved))
  (test-equal 'nc-consumed-prompt-t2 #f (one-shot-continuation-prompt-available? t2 saved))
  ;; `call/1cc` alias & `call-in-one-shot` / `return-to-one-shot`
  (test-equal 'call1cc-return-to 77
    (call-with-continuation-prompt
     (lambda ()
       (call/1cc (lambda (k) (return-to-one-shot k 77)) t1))
     t1))
  (test-equal 'call1cc-call-in 42
    (call-with-continuation-prompt
     (lambda ()
       (call/1cc (lambda (k) (call-in-one-shot k + 20 22)) t1))
     t1)))

;; 5. `call-in-one-shot` rejects composable one-shot continuations
(let ((tag (make-continuation-prompt-tag 'reject-comp))
      (kc #f))
  (call-with-continuation-prompt
   (lambda ()
     (call-with-one-shot-composable-continuation (lambda (k) (set! kc k) 0) tag))
   tag)
  (test-error 'call-in-rejects-comp (lambda () (call-in-one-shot kc values 1)))
  (test-error 'return-to-rejects-comp (lambda () (return-to-one-shot kc 1)))
  (test-equal 'rejected-still-live 'live (one-shot-continuation-state kc))
  ;; `call-in-one-shot-continuation` accepts composable one-shot continuations
  (test-equal 'call-in-cont-ok 42 (call-in-one-shot-continuation kc + 20 22))
  (test-equal 'call-in-cont-consumed 'consumed (one-shot-continuation-state kc)))

;; 6. Barrier blocks composable one-shot capture
(let ((tag (make-continuation-prompt-tag 'bar-cap)))
  (test-error 'barrier-blocks-comp-capture
    (lambda ()
      (call-with-continuation-prompt
       (lambda ()
         (call-with-continuation-barrier
          (lambda ()
            (call-with-one-shot-composable-continuation (lambda (k) k) tag))))
       tag))))

;; 7. Live mark inspection on captured one-shot continuation
(let ((tag (make-continuation-prompt-tag 'live-marks))
      (saved #f))
  (call-with-continuation-prompt
   (lambda ()
     (with-continuation-mark 'k 'outer
       (call-with-one-shot-composable-continuation
        (lambda (k) (set! saved k) 'done)
        tag)))
   tag)
  (test-equal 'live-marks-list '(outer)
    (continuation-mark-set->list (one-shot-continuation-marks saved tag) 'k tag)))

(test-end)
