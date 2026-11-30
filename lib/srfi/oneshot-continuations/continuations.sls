#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(library (srfi oneshot-continuations continuations)
  (export
    call-with-one-shot-composable-continuation
    call-with-one-shot-non-composable-continuation
    call/1cc
    call-in-one-shot-continuation
    call-in-one-shot
    return-to-one-shot)
  (import
    (rnrs)
    (only (srfi :226 control prompts)
          default-continuation-prompt-tag
          continuation-prompt-tag?)
    (only (srfi :226 control continuations)
          call-with-composable-continuation
          call-with-non-composable-continuation
          call-in-continuation)
    (srfi oneshot-continuations primitives))

  (define call-with-one-shot-composable-continuation
    (case-lambda
      [(proc)
       (call-with-one-shot-composable-continuation
         proc (default-continuation-prompt-tag))]
      [(proc tag)
       (unless (procedure? proc)
         (assertion-violation 'call-with-one-shot-composable-continuation
                              "expected procedure" proc))
       (unless (continuation-prompt-tag? tag)
         (assertion-violation 'call-with-one-shot-composable-continuation
                              "expected continuation-prompt-tag" tag))
       (call-with-composable-continuation
         (lambda (raw-k)
           (proc (%wrap-one-shot-continuation 'composable raw-k #f)))
         tag)]))

  (define call-with-one-shot-non-composable-continuation
    (case-lambda
      [(proc)
       (call-with-one-shot-non-composable-continuation
         proc (default-continuation-prompt-tag))]
      [(proc tag)
       (unless (procedure? proc)
         (assertion-violation 'call-with-one-shot-non-composable-continuation
                              "expected procedure" proc))
       (unless (continuation-prompt-tag? tag)
         (assertion-violation 'call-with-one-shot-non-composable-continuation
                              "expected continuation-prompt-tag" tag))
       (call-with-non-composable-continuation
         (lambda (raw-k)
           (proc (%wrap-one-shot-continuation 'noncomp raw-k tag)))
         tag)]))

  (define call/1cc call-with-one-shot-non-composable-continuation)

  (define (call-in-one-shot-continuation cont proc . args)
    (unless (procedure? proc)
      (assertion-violation 'call-in-one-shot-continuation
                           "expected procedure" proc))
    (let ([cell (%lookup-cell cont)])
      (unless cell
        (assertion-violation 'call-in-one-shot-continuation
                             "expected one-shot continuation" cont))
      (let ([k (%acquire-continuation! cell cont)])
        (apply call-in-continuation k proc args))))

  (define (call-in-one-shot cont proc . args)
    (unless (procedure? proc)
      (assertion-violation 'call-in-one-shot
                           "expected procedure" proc))
    (let ([cell (%lookup-cell cont)])
      (unless (and cell (eq? (%cell-kind cell) 'noncomp))
        (assertion-violation 'call-in-one-shot
                             "expected non-composable one-shot continuation" cont))
      (let ([k (%acquire-continuation! cell cont)])
        (apply call-in-continuation k proc args))))

  (define (return-to-one-shot cont . args)
    (apply call-in-one-shot cont values args)))
