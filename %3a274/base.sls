;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; Modifications for R6RS by D. Guthrie, Glasgow, 2026
#!r6rs
(library (srfi :274 base)
  (export list-copy
          list->string
          list->vector)
  (import (rename (rnrs base (6))
                  (list->string r6rs:list->string)
                  (list->vector r6rs:list->vector))
          (only (rnrs control (6))
                case-lambda do when unless)
          (only (rnrs arithmetic fixnums (6))
                fixnum? fxnegative? fx<=? fx=? fx+ fx-)
          (rnrs mutable-pairs (6))
          (rnrs mutable-strings (6))
          (only (rename (srfi :1 lists)
                        (list-copy s1:list-copy))
                make-list
                s1:list-copy)
          ;;
          (srfi private include))
  (include/resolve ("srfi" "%3a274") "internal.scm")

  (define list-copy
    (case-lambda
     [(lst)
      (s1:list-copy lst)]
     [(lst start)
      (check-args 'list-copy lst start)
      (s1:list-copy (list-tail lst start))]
     [(lst start end)
      (check-args 'list-copy lst start end)
      (let ([returned (make-list (- end start))])
        (do ([head returned (cdr head)]
             [i 0 (+ i 1)]
             [lst (list-tail lst start) (cdr lst)])
            ((null? head) returned)
          (set-car! head (car lst))))]))

  (define list->string
    (case-lambda
     [(lst)
      (r6rs:list->string lst)]
     [(lst start)
      (check-args 'list->string lst start)
      (r6rs:list->string (list-tail lst start))]
     [(lst start end)
      (check-args 'list->string lst start end)
      (do ([returned (make-string (fx- end start))]
           [i 0 (fx+ i 1)]
           [lst (list-tail lst start) (cdr lst)])
          ((fx=? i (fx- end start))
           returned)
        (if (char? (car lst))
            (string-set! returned i (car lst))
            (assertion-violation 'list->string "not a character" (car lst))))]))

  (define list->vector
    (case-lambda
     [(lst)
      (r6rs:list->vector lst)]
     [(lst start)
      (check-args 'list->vector lst start)
      (r6rs:list->vector (list-tail lst start))]
     [(lst start end)
      (check-args 'list->vector lst start end)
      (do ([returned (make-vector (fx- end start))]
           [i 0 (fx+ i 1)]
           [lst (list-tail lst start) (cdr lst)])
          ((fx=? i (fx- end start))
           returned)
        (vector-set! returned i (car lst)))]))

  ;;;
  ); library
