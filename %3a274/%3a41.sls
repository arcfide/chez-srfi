;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; Modifications for R6RS by D. Guthrie, Glasgow, 2026
#!r6rs
(library (srfi :274 :41)
  (export list->stream)
  (import (rnrs base (6))
          (only (rnrs control (6)) case-lambda when unless)
          (rename (srfi :41)
                  (list->stream s41:list->stream))
          ;;
          (srfi private include))
  (include/resolve ("srfi" "%3a274") "internal.scm")

  (define list->stream
    (case-lambda
     [(lst)
      (s41:list->stream lst)]
     [(lst start)
      (check-args 'list->stream lst start)
      (s41:list->stream (list-tail lst start))]
     [(lst start end)
      (check-args 'list->stream lst start end)
      (letrec ([loop
                (stream-lambda (lst start)
                               (if (= start end)
                                   stream-null
                                   (stream-cons (car lst)
                                                (loop (cdr lst)
                                                      (+ start 1)))))])
        (loop (list-tail lst start)
              start))])))
