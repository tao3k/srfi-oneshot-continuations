; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(define %STATE-LIVE      0)
(define %STATE-CONSUMED  1)
(define %STATE-MULTISHOT 2)

;; Atomic three-state continuation cell:
;;   state-box : SRFI 230 atomic-fxbox (0 = LIVE, 1 = CONSUMED, 2 = MULTISHOT)
;;   kind      : 'composable or 'noncomp
;;   cont-box  : SRFI 230 atomic-box holding underlying SRFI 226 continuation
;;               (cleared to #f upon LIVE -> CONSUMED for GC space safety)
;;   tag       : delimiting prompt tag (for 'noncomp; #f for 'composable)
(define-record-type <one-shot-cell>
  (%make-one-shot-cell state-box kind cont-box tag)
  %one-shot-cell?
  (state-box %cell-state-box)
  (kind      %cell-kind)
  (cont-box  %cell-cont-box)
  (tag       %cell-tag))

;; Thread-safe mapping from wrapper procedure -> <one-shot-cell>.
;; Uses a weak-key eq? table where available so GC reclaims abandoned closures.
(define %registry-lock (make-atomic-flag))

(define (%with-registry-lock thunk)
  (let spin ()
    (if (atomic-flag-test-and-set! %registry-lock (memory-order acquire))
        (spin)))
  (guard (ex (#t
              (atomic-flag-clear! %registry-lock (memory-order release))
              (raise ex)))
    (let ((res (thunk)))
      (atomic-flag-clear! %registry-lock (memory-order release))
      res)))

(cond-expand
  (gambit
   (define %registry (make-table test: eq? weak-keys: #t))
   (define (%register-cell! proc cell)
     (%with-registry-lock (lambda () (table-set! %registry proc cell))))
   (define (%lookup-cell proc)
     (if (procedure? proc)
         (%with-registry-lock (lambda () (table-ref %registry proc #f)))
         #f)))
  (else
   (define %registry '())
   (define (%register-cell! proc cell)
     (%with-registry-lock
      (lambda () (set! %registry (cons (cons proc cell) %registry)))))
   (define (%lookup-cell proc)
     (if (procedure? proc)
         (%with-registry-lock
          (lambda ()
            (let ((hit (assq proc %registry)))
              (and hit (cdr hit)))))
         #f))))

;; Non-destructive precondition check prior to LIVE -> CONSUMED CAS.
(define (%precheck-invocation! cell)
  (when (eq? (%cell-kind cell) 'noncomp)
    (let ((tag (%cell-tag cell)))
      (unless (continuation-prompt-available? tag)
        (error "one-shot non-composable continuation: target prompt not active" tag)))))

;; Acquire the underlying SRFI 226 continuation according to the 3-state
;; atomic lifecycle. On LIVE -> CONSUMED, immediately clears `cont-box` to #f
;; so retaining `wrapper` cannot pin captured stack frames or marks.
(define (%acquire-continuation! cell wrapper)
  (let* ((sbox (%cell-state-box cell))
         (st0  (atomic-fxbox-ref sbox (memory-order acquire))))
    (cond
      ((= st0 %STATE-CONSUMED)
       (raise (make-consumed-continuation-error
               "one-shot continuation already consumed"
               wrapper)))
      ((= st0 %STATE-MULTISHOT)
       (atomic-box-ref (%cell-cont-box cell) (memory-order acquire)))
      (else
       (%precheck-invocation! cell)
       (let ((prev (atomic-fxbox-compare-and-swap!
                    sbox %STATE-LIVE %STATE-CONSUMED
                    (memory-order acquire-release))))
         (cond
           ((= prev %STATE-LIVE)
            (let* ((cbox (%cell-cont-box cell))
                   (k    (atomic-box-ref cbox (memory-order acquire))))
              (atomic-box-set! cbox #f (memory-order release))
              k))
           ((= prev %STATE-MULTISHOT)
            (atomic-box-ref (%cell-cont-box cell) (memory-order acquire)))
           (else
            (raise (make-consumed-continuation-error
                    "one-shot continuation already consumed"
                    wrapper)))))))))

(define (%wrap-one-shot-continuation kind raw-k tag)
  (let* ((cell (%make-one-shot-cell
                (make-atomic-fxbox %STATE-LIVE)
                kind
                (make-atomic-box raw-k)
                tag))
         (wrapper #f))
    (set! wrapper
          (lambda args
            (let ((k (%acquire-continuation! cell wrapper)))
              (apply k args))))
    (%register-cell! wrapper cell)
    wrapper))
