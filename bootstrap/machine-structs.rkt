#lang racket/base

(provide (all-defined-out))

(struct error-sentinal exn:fail () #:transparent)

;; Variants are represented at runtime as unboxed immutable vectors `#(variant-name field ...)`,
;; avoiding a wrapper struct allocation and an extra pointer indirection on field access.
(define-syntax-rule (make-variant-val variant-name field ...)
  (vector-immutable variant-name field ...))

(define-syntax-rule (variant-val-variant-name v)
  (vector-ref v 0))

(define-syntax-rule (variant-val-field-ref v index)
  (vector-ref v (add1 index)))

;; Used in the compiled code to implement panic
(define exit-parameter (make-parameter #f))
