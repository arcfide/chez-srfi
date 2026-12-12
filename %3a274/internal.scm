;;; SPDX-License-Identifier: MIT
#!r6rs

(define (nonnegative? x)
  (and (integer? x)
       (not (negative? x))))

(define check-args
  (case-lambda
   [(who lst start)
    (unless (nonnegative? start)
      (assertion-violation 'list-copy "start was not a non-negative integer" start))]
   [(who lst start end)
    (check-args who lst start)
    (unless (nonnegative? end)
      (assertion-violation 'list-copy "end was not a non-negative integer" end))
    (unless (<= start end)
      (assertion-violation 'list-copy "start preceeded end" start end))]))
