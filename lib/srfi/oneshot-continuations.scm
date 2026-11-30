;;;============================================================================
;;; Portable Reference Implementation: Concurrent One-Shot Delimited
;;; Continuations and Copy-on-Write Promotion (SRFI 226 + SRFI 230)
;;;============================================================================

(define %STATE-LIVE      0)
(define %STATE-CONSUMED  1)
(define %STATE-MULTISHOT 2)

;; Atomic cell layout:
;;   state-box : SRFI 230 atomic-fxbox (0=LIVE, 1=CONSUMED, 2=MULTISHOT)
;;   kind      : 'composable or 'noncomp
;;   cont-box  : SRFI 230 atomic-box holding underlying SRFI 226 continuation
;;               (cleared to #f upon LIVE -> CONSUMED for space safety)
;;   tag       : delimiting prompt-tag (for 'noncomp; #f for 'composable)
(define-record-type <one-shot-cell>
  (%make-one-shot-cell state-box kind cont-box tag)
  %one-shot-cell?
  (state-box %cell-state-box)
  (kind      %cell-kind)
  (cont-box  %cell-cont-box)
  (tag       %cell-tag))

;; Thread-safe mapping from wrapper procedure -> <one-shot-cell>.
;; Uses a weak-key eq? table where available (e.g. Gambit) so GC reclaims
;; abandoned continuation closures with zero leak.
(define %registry-lock (make-atomic-flag))

(define (%with-registry-lock thunk)
  (let spin ()
    (if (atomic-flag-test-and-set! %registry-lock (memory-order acquire))
        (spin)))
  (let ((res (thunk)))
    (atomic-flag-clear! %registry-lock (memory-order release))
    res))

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
     (%with-registry-lock (lambda () (set! %registry (cons (cons proc cell) %registry)))))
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

;; Acquire underlying continuation according to the 3-state atomic lifecycle.
;; Returns the underlying SRFI 226 continuation procedure on success.
(define (%acquire-continuation! cell)
  (let* ((sbox (%cell-state-box cell))
         (st0  (atomic-fxbox-ref sbox (memory-order acquire))))
    (cond
      ((= st0 %STATE-CONSUMED)
       (error "one-shot continuation already consumed"))
      ((= st0 %STATE-MULTISHOT)
       (atomic-box-ref (%cell-cont-box cell) (memory-order acquire)))
      (else
       (%precheck-invocation! cell)
       (let ((prev (atomic-fxbox-compare-and-swap!
                    sbox %STATE-LIVE %STATE-CONSUMED
                    (memory-order acquire-release))))
         (cond
           ((= prev %STATE-LIVE)
            ;; Exclusive one-shot winner: read continuation and immediately clear
            ;; heap reference so retaining the consumed closure cannot pin stack frames.
            (let* ((cbox (%cell-cont-box cell))
                   (k    (atomic-box-ref cbox (memory-order acquire))))
              (atomic-box-set! cbox #f (memory-order release))
              k))
           ((= prev %STATE-MULTISHOT)
            ;; Concurrent promotion linearized first: share continuation without clearing.
            (atomic-box-ref (%cell-cont-box cell) (memory-order acquire)))
           (else
            (error "one-shot continuation already consumed"))))))))

(define (%wrap-one-shot-continuation kind raw-k tag)
  (let* ((cell (%make-one-shot-cell
                (make-atomic-fxbox %STATE-LIVE)
                kind
                (make-atomic-box raw-k)
                tag))
         (wrapper
          (lambda args
            (let ((k (%acquire-continuation! cell)))
              (apply k args)))))
    (%register-cell! wrapper cell)
    wrapper))

(define call-with-one-shot-composable-continuation
  (case-lambda
    ((proc)
     (call-with-one-shot-composable-continuation
      proc (default-continuation-prompt-tag)))
    ((proc tag)
     (unless (procedure? proc)
       (error "call-with-one-shot-composable-continuation: expected procedure" proc))
     (unless (continuation-prompt-tag? tag)
       (error "call-with-one-shot-composable-continuation: expected continuation-prompt-tag" tag))
     (call-with-composable-continuation
      (lambda (raw-k)
        (proc (%wrap-one-shot-continuation 'composable raw-k #f)))
      tag))))

(define call-with-one-shot-non-composable-continuation
  (case-lambda
    ((proc)
     (call-with-one-shot-non-composable-continuation
      proc (default-continuation-prompt-tag)))
    ((proc tag)
     (unless (procedure? proc)
       (error "call-with-one-shot-non-composable-continuation: expected procedure" proc))
     (unless (continuation-prompt-tag? tag)
       (error "call-with-one-shot-non-composable-continuation: expected continuation-prompt-tag" tag))
     (call-with-non-composable-continuation
      (lambda (raw-k)
        (proc (%wrap-one-shot-continuation 'noncomp raw-k tag)))
      tag))))

(define call/1cc call-with-one-shot-non-composable-continuation)

(define (one-shot-continuation? obj)
  (if (%lookup-cell obj) #t #f))

(define (one-shot-continuation-consumed? obj)
  (let ((cell (%lookup-cell obj)))
    (and cell
         (= (atomic-fxbox-ref (%cell-state-box cell) (memory-order acquire))
            %STATE-CONSUMED))))

(define (one-shot-continuation-promoted? obj)
  (let ((cell (%lookup-cell obj)))
    (and cell
         (= (atomic-fxbox-ref (%cell-state-box cell) (memory-order acquire))
            %STATE-MULTISHOT))))

(define (promote-one-shot-continuation! obj)
  (let ((cell (%lookup-cell obj)))
    (unless cell
      (error "promote-one-shot-continuation!: expected one-shot continuation" obj))
    (let ((prev (atomic-fxbox-compare-and-swap!
                 (%cell-state-box cell)
                 %STATE-LIVE
                 %STATE-MULTISHOT
                 (memory-order acquire-release))))
      (cond
        ((or (= prev %STATE-LIVE) (= prev %STATE-MULTISHOT)) #t)
        (else
         (error "promote-one-shot-continuation!: cannot promote consumed continuation" obj))))))

(define (call-in-one-shot-continuation cont proc . args)
  (unless (procedure? proc)
    (error "call-in-one-shot-continuation: expected procedure" proc))
  (let ((cell (%lookup-cell cont)))
    (unless cell
      (error "call-in-one-shot-continuation: expected one-shot continuation" cont))
    (let ((k (%acquire-continuation! cell)))
      (apply call-in-continuation k proc args))))
