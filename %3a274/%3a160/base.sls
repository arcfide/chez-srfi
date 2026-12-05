;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; Modifications for R6RS by D. Guthrie, Glasgow, 2026
#!r6rs
(library (srfi :274 :160 base)
  (export list->u8vector list->u16vector list->u32vector list->u64vector
          list->s8vector list->s16vector list->s32vector list->s64vector
          list->f32vector list->f64vector
          list->c64vector list->c128vector)
  (import (rnrs base (6))
          (rnrs arithmetic fixnums (6))
          (rnrs arithmetic flonums (6))
          (only (rnrs control (6)) case-lambda when unless)
          (prefix
           (only (srfi :160 base)
                 list->u8vector list->u16vector list->u32vector list->u64vector
                 list->s8vector list->s16vector list->s32vector list->s64vector
                 list->f32vector list->f64vector
                 list->c64vector list->c128vector)
           s160:)
          (except (srfi :160 u8)  list->u8vector)
          (except (srfi :160 u16) list->u16vector)
          (except (srfi :160 u32) list->u32vector)
          (except (srfi :160 u64) list->u64vector)
          (except (srfi :160 s8)  list->s8vector)
          (except (srfi :160 s16) list->s16vector)
          (except (srfi :160 s32) list->s32vector)
          (except (srfi :160 s64) list->s64vector)
          (except (srfi :160 f32) list->f32vector)
          (except (srfi :160 f64) list->f64vector)
          (except (srfi :160 c64)  list->c64vector)
          (except (srfi :160 c128) list->c128vector)
          ;;
          (srfi private include))
  (include/resolve ("srfi" "%3a274") "internal.scm")

  (define (converter who basic unfold -)
    (case-lambda
     [(lst)
      (basic lst)]
     [(lst start)
      (check-args who lst start)
      (basic (list-tail lst start))]
     [(lst start end)
      (check-args who lst start end)
      (unfold
       (lambda (_ seed)
         (values (car seed) (cdr seed)))
       (- end start)
       (list-tail lst start))]))

  (define list->u8vector
    (converter 'list->u8vector s160:list->u8vector u8vector-unfold fx-))
  (define list->u16vector
    (converter 'list->u16vector s160:list->u16vector u16vector-unfold fx-))
  (define list->u32vector
    (converter 'list->u32vector s160:list->u32vector u32vector-unfold fx-))
  (define list->u64vector
    (converter 'list->u64vector s160:list->u64vector u64vector-unfold -))

  (define list->s8vector
    (converter 'list->s8vector s160:list->s8vector s8vector-unfold fx-))
  (define list->s16vector
    (converter 'list->s16vector s160:list->s16vector s16vector-unfold fx-))
  (define list->s32vector
    (converter 'list->s32vector s160:list->s32vector s32vector-unfold fx-))
  (define list->s64vector
    (converter 'list->s64vector s160:list->s64vector s64vector-unfold -))

  (define list->f32vector
    (converter 'list->f32vector s160:list->f32vector f32vector-unfold fl-))
  (define list->f64vector
    (converter 'list->f64vector s160:list->f64vector f64vector-unfold fl-))

  (define list->c64vector
    (converter 'list->c64vector s160:list->c64vector c64vector-unfold -))
  (define list->c128vector
    (converter 'list->c128vector s160:list->c128vector c128vector-unfold -))

  ;;;
  ); library
