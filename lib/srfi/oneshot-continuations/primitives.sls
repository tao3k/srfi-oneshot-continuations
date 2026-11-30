#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(library (srfi oneshot-continuations primitives)
  (export
    %STATE-LIVE
    %STATE-CONSUMED
    %STATE-MULTISHOT
    %cell-state-box
    %cell-kind
    %cell-cont-box
    %cell-tag
    %lookup-cell
    %wrap-one-shot-continuation
    %acquire-continuation!)
  (import
    (rnrs)
    (only (srfi :226 control prompts)
          continuation-prompt-available?)
    (srfi :230 atomic)
    (srfi oneshot-continuations conditions)
    (srfi oneshot-continuations registry))

  (define %STATE-LIVE      0)
  (define %STATE-CONSUMED  1)
  (define %STATE-MULTISHOT 2)

  (define-record-type (%one-shot-cell %make-one-shot-cell %one-shot-cell?)
    (fields
      (immutable state-box %cell-state-box)
      (immutable kind      %cell-kind)
      (immutable cont-box  %cell-cont-box)
      (immutable tag       %cell-tag)))

  (define %registry-lock (make-atomic-flag))
  (define %registry (make-continuation-registry))

  (define (%with-registry-lock thunk)
    (let spin ()
      (when (atomic-flag-test-and-set! %registry-lock (memory-order acquire))
        (spin)))
    (guard (ex [#t
                (atomic-flag-clear! %registry-lock (memory-order release))
                (raise ex)])
      (let ([res (thunk)])
        (atomic-flag-clear! %registry-lock (memory-order release))
        res)))

  (define (%register-cell! proc cell)
    (%with-registry-lock
      (lambda () (hashtable-set! %registry proc cell))))

  (define (%lookup-cell proc)
    (if (procedure? proc)
        (%with-registry-lock
          (lambda () (hashtable-ref %registry proc #f)))
        #f))

  (define (%precheck-invocation! cell)
    (when (eq? (%cell-kind cell) 'noncomp)
      (let ([tag (%cell-tag cell)])
        (unless (continuation-prompt-available? tag)
          (assertion-violation 'invoke-one-shot-continuation
                               "target prompt is not active" tag)))))

  (define (%acquire-continuation! cell wrapper)
    (let* ([sbox (%cell-state-box cell)]
           [st0  (atomic-fxbox-ref sbox (memory-order acquire))])
      (cond
        [(= st0 %STATE-CONSUMED)
         (raise (make-consumed-continuation-error
                  "one-shot continuation already consumed"
                  wrapper))]
        [(= st0 %STATE-MULTISHOT)
         (atomic-box-ref (%cell-cont-box cell) (memory-order acquire))]
        [else
         (%precheck-invocation! cell)
         (let ([prev (atomic-fxbox-compare-and-swap!
                       sbox %STATE-LIVE %STATE-CONSUMED
                       (memory-order acquire-release))])
           (cond
             [(= prev %STATE-LIVE)
              (let* ([cbox (%cell-cont-box cell)]
                     [k    (atomic-box-ref cbox (memory-order acquire))])
                (atomic-box-set! cbox #f (memory-order release))
                k)]
             [(= prev %STATE-MULTISHOT)
              (atomic-box-ref (%cell-cont-box cell) (memory-order acquire))]
             [else
              (raise (make-consumed-continuation-error
                       "one-shot continuation already consumed"
                       wrapper))]))])))

  (define (%wrap-one-shot-continuation kind raw-k tag)
    (let* ([cell (%make-one-shot-cell
                   (make-atomic-fxbox %STATE-LIVE)
                   kind
                   (make-atomic-box raw-k)
                   tag)]
           [wrapper #f])
      (set! wrapper
            (lambda args
              (let ([k (%acquire-continuation! cell wrapper)])
                (apply k args))))
      (%register-cell! wrapper cell)
      wrapper)))
