;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; Modifications for R6RS by D. Guthrie, Glasgow, 2026
#!r6rs
(library (srfi :274 :158)
  (export list->generator)
  (import (rnrs base (6))
          (only (rnrs control (6)) case-lambda when unless)
          (only (rnrs io simple (6)) eof-object)
          (rename (srfi :158)
                  (list->generator s158:list->generator))
          ;;
          (srfi private include))
  (include/resolve ("srfi" "%3a274") "internal.scm")

  (define list->generator
    (case-lambda
     [(lst)
      (s158:list->generator lst)]
     [(lst start)
      (check-args 'list->generator lst start)
      (s158:list->generator (list-tail lst start))]
     [(lst start end)
      (check-args 'list->generator lst start end)
      (let ([lst (list-tail lst start)])
        (lambda ()
          (if (= start end)
              (eof-object)
              (let ([el (car lst)])
                (set! lst (cdr lst))
                (set! start (+ start 1))
                el))))])))
