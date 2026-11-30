#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(library (srfi oneshot-continuations inspection)
  (export
    one-shot-continuation?
    one-shot-composable-continuation?
    one-shot-non-composable-continuation?
    one-shot-continuation-state
    one-shot-continuation-consumed?
    one-shot-continuation-promoted?
    promote-one-shot-continuation!
    one-shot-continuation-marks
    one-shot-continuation-prompt-available?)
  (import
    (rnrs)
    (only (srfi :226 control prompts)
          default-continuation-prompt-tag
          continuation-prompt-tag?
          call-with-continuation-prompt)
    (only (srfi :226 control continuations)
          continuation-prompt-available?)
    (only (srfi :226 control continuation-marks)
          continuation-marks
          current-continuation-marks)
    (srfi :230 atomic)
    (srfi oneshot-continuations conditions)
    (srfi oneshot-continuations primitives))

  (define (one-shot-continuation? obj)
    (if (%lookup-cell obj) #t #f))

  (define (one-shot-composable-continuation? obj)
    (let ([cell (%lookup-cell obj)])
      (and cell (eq? (%cell-kind cell) 'composable))))

  (define (one-shot-non-composable-continuation? obj)
    (let ([cell (%lookup-cell obj)])
      (and cell (eq? (%cell-kind cell) 'noncomp))))

  (define (one-shot-continuation-state obj)
    (let ([cell (%lookup-cell obj)])
      (if (not cell)
          #f
          (let ([st (atomic-fxbox-ref (%cell-state-box cell) (memory-order acquire))])
            (cond
              [(= st %STATE-LIVE)      'live]
              [(= st %STATE-CONSUMED)  'consumed]
              [(= st %STATE-MULTISHOT) 'promoted]
              [else #f])))))

  (define (one-shot-continuation-consumed? obj)
    (eq? (one-shot-continuation-state obj) 'consumed))

  (define (one-shot-continuation-promoted? obj)
    (eq? (one-shot-continuation-state obj) 'promoted))

  (define (promote-one-shot-continuation! obj)
    (let ([cell (%lookup-cell obj)])
      (unless cell
        (assertion-violation 'promote-one-shot-continuation!
                             "expected one-shot continuation" obj))
      (let ([prev (atomic-fxbox-compare-and-swap!
                    (%cell-state-box cell)
                    %STATE-LIVE
                    %STATE-MULTISHOT
                    (memory-order acquire-release))])
        (cond
          [(or (= prev %STATE-LIVE) (= prev %STATE-MULTISHOT)) #t]
          [else
           (raise (make-consumed-continuation-error
                    "promote-one-shot-continuation!: cannot promote consumed continuation"
                    obj))]))))

  (define %empty-mark-set
    (let ([t (default-continuation-prompt-tag)])
      (call-with-continuation-prompt
        (lambda () (current-continuation-marks t))
        t)))

  (define one-shot-continuation-marks
    (case-lambda
      [(cont)
       (one-shot-continuation-marks cont (default-continuation-prompt-tag))]
      [(cont tag)
       (unless (continuation-prompt-tag? tag)
         (assertion-violation 'one-shot-continuation-marks
                              "expected continuation-prompt-tag" tag))
       (let ([cell (%lookup-cell cont)])
         (unless cell
           (assertion-violation 'one-shot-continuation-marks
                                "expected one-shot continuation" cont))
         (let ([st (atomic-fxbox-ref (%cell-state-box cell) (memory-order acquire))])
           (if (= st %STATE-CONSUMED)
               %empty-mark-set
               (let ([k (atomic-box-ref (%cell-cont-box cell) (memory-order acquire))])
                 (if (not k)
                     %empty-mark-set
                     (continuation-marks k tag))))))]))

  (define (one-shot-continuation-prompt-available? tag cont)
    (unless (continuation-prompt-tag? tag)
      (assertion-violation 'one-shot-continuation-prompt-available?
                           "expected continuation-prompt-tag" tag))
    (let ([cell (%lookup-cell cont)])
      (unless cell
        (assertion-violation 'one-shot-continuation-prompt-available?
                             "expected one-shot continuation" cont))
      (if (and (eq? (%cell-kind cell) 'noncomp)
               (eq? (%cell-tag cell) tag))
          #t
          (let ([st (atomic-fxbox-ref (%cell-state-box cell) (memory-order acquire))])
            (if (= st %STATE-CONSUMED)
                #f
                (let ([k (atomic-box-ref (%cell-cont-box cell) (memory-order acquire))])
                  (and k (continuation-prompt-available? tag k)))))))))
