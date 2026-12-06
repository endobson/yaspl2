#lang racket/base

(require
  "../machine-structs.rkt"
  "../parser-structs.rkt"
  racket/syntax
  racket/match)

(provide racketize-pattern-match)

;; Pattern (Hash Symbol Symbol) (Hash Symbol Identifier) Identifier Syntax Syntax -> Syntax
;; Compiles a pattern match against `val` in direct style, evaluating `succ` with pattern
;; variables bound to their corresponding identifiers in `temp-env` on success, or `fail` on
;; failure. Callers passing a non-trivial `fail` expression should bind it in a thunk so nested
;; failure branches do not duplicate code.
(define (racketize-pattern-match p pat-env temp-env val fail succ)
  (match p
    [(bytes-pattern& bytes)
     #`(if (bytes=? #,val #,bytes)
           #,succ
           #,fail)]
    [(byte-pattern& byte)
     #`(if (eqv? #,val #,byte)
           #,succ
           #,fail)]
    [(variable-pattern& var)
     (define var-temp (hash-ref temp-env var))
     #`(let ([#,var-temp #,val])
         #,succ)]
    [(ignore-pattern&)
     succ]
    [(abstraction-pattern& pattern-binding pats)
     #`(if (eq? (variant-val-variant-name #,val) '#,(hash-ref pat-env pattern-binding))
           #,(for/fold ([succ succ]) ([pat (in-list pats)] [index (in-naturals)])
               (match pat
                 [(ignore-pattern&) succ]
                 [(variable-pattern& var)
                  (define var-temp (hash-ref temp-env var))
                  #`(let ([#,var-temp (vector-ref (variant-val-fields #,val) '#,index)])
                      #,succ)]
                 [_
                  (define field-temp (generate-temporary 'field))
                  #`(let ([#,field-temp (vector-ref (variant-val-fields #,val) '#,index)])
                      #,(racketize-pattern-match pat pat-env temp-env field-temp fail succ))]))
           #,fail)]))
