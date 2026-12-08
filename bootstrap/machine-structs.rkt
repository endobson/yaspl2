#lang racket/base

(provide (all-defined-out))

(struct function-val (args env-box body) #:transparent)

(struct error-sentinal exn:fail () #:transparent)

;; Variants are represented at runtime as unboxed immutable vectors `#(variant-name field ...)`,
;; avoiding a wrapper struct allocation and an extra pointer indirection on field access.
(define-syntax-rule (make-variant-val variant-name field ...)
  (vector-immutable variant-name field ...))

(define-syntax-rule (variant-val-variant-name v)
  (vector-ref v 0))

(define-syntax-rule (variant-val-field-ref v index)
  (vector-ref v (add1 index)))
(struct variant-constructor-val (variant-name fields) #:transparent)
(struct field-accessor-val (variant-name field-name) #:transparent)

(struct full-name (module-name main-name) #:transparent)

;; Used in the compiled code to implement panic
(define exit-parameter (make-parameter #f))
