;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; Modifications for R6RS by D. Guthrie, Glasgow, 2026
#!r6rs
(library (srfi :274 :134)
  (export list->ideque)
  (import (rnrs base (6))
          (only (rnrs control (6)) case-lambda when unless)
          (rename (srfi :134)
                  (list->ideque s134:list->ideque))
          ;;
          (srfi private include))
  (include/resolve ("srfi" "%3a274") "internal.scm")

  (define list->ideque
    (case-lambda
     [(lst)
      (s134:list->ideque lst)]
     [(lst start)
      (check-args 'list->idque lst start)
      (s134:list->ideque (list-tail lst start))]
     [(lst start end)
      (check-args 'list->idque lst start end)
      (ideque-unfold (lambda (seed)
                       (= (vector-ref seed 1) end))
                     (lambda (seed)
                       (car (vector-ref seed 0)))
                     (lambda (seed)
                       (vector (cdr (vector-ref seed 0))
                               (+ 1 (vector-ref seed 1))))
                     (vector (list-tail lst start)
                             start))])))
