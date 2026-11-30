; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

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

(define (call-in-one-shot-continuation cont proc . args)
  (unless (procedure? proc)
    (error "call-in-one-shot-continuation: expected procedure" proc))
  (let ((cell (%lookup-cell cont)))
    (unless cell
      (error "call-in-one-shot-continuation: expected one-shot continuation" cont))
    (let ((k (%acquire-continuation! cell cont)))
      (apply call-in-continuation k proc args))))

(define (call-in-one-shot cont proc . args)
  (unless (procedure? proc)
    (error "call-in-one-shot: expected procedure" proc))
  (let ((cell (%lookup-cell cont)))
    (unless (and cell (eq? (%cell-kind cell) 'noncomp))
      (error "call-in-one-shot: expected non-composable one-shot continuation" cont))
    (let ((k (%acquire-continuation! cell cont)))
      (apply call-in-continuation k proc args))))

(define (return-to-one-shot cont . args)
  (apply call-in-one-shot cont values args))
