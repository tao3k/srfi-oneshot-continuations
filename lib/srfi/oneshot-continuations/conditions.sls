#!r6rs
; SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
; SPDX-License-Identifier: MIT

(library (srfi oneshot-continuations conditions)
  (export
    &consumed-continuation
    make-consumed-continuation-error
    consumed-continuation-error?
    consumed-continuation-error-message
    consumed-continuation-error-continuation)
  (import
    (rnrs)
    (only (srfi :226 control prompts)
          &continuation
          default-continuation-prompt-tag))

  (define-condition-type &consumed-continuation &continuation
    %make-consumed-continuation
    %consumed-continuation?
    (continuation %consumed-continuation-continuation))

  (define make-consumed-continuation-error
    (case-lambda
      [(message)
       (make-consumed-continuation-error message #f)]
      [(message continuation)
       (unless (string? message)
         (assertion-violation 'make-consumed-continuation-error
                              "expected string message" message))
       (condition
         (make-message-condition message)
         (%make-consumed-continuation (default-continuation-prompt-tag)
                                      continuation))]))

  (define (consumed-continuation-error? obj)
    (%consumed-continuation? obj))

  (define (consumed-continuation-error-message err)
    (unless (%consumed-continuation? err)
      (assertion-violation 'consumed-continuation-error-message
                           "expected consumed-continuation-error" err))
    (if (message-condition? err)
        (condition-message err)
        ""))

  (define (consumed-continuation-error-continuation err)
    (unless (%consumed-continuation? err)
      (assertion-violation 'consumed-continuation-error-continuation
                           "expected consumed-continuation-error" err))
    (%consumed-continuation-continuation err)))
