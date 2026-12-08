#lang racket/base

(require
  "../parser-structs.rkt"
  racket/match)

(provide
  racketize-pattern-match
  current-fresh-id-counter
  fresh-id
  fresh-ids)

(define current-fresh-id-counter (make-parameter (box 0)))

(define (fresh-id [base 'g])
  (define b (current-fresh-id-counter))
  (define n (add1 (unbox b)))
  (set-box! b n)
  (datum->syntax #f (string->symbol (format "y~a_~a" n base))))

(define (fresh-ids bases)
  (for/list ([b (in-list bases)])
    (fresh-id (if (symbol? b) b 'g))))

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
     #`(if (eq? (vector-ref #,val 0) '#,(hash-ref pat-env pattern-binding))
           #,(for/fold ([succ succ]) ([pat (in-list pats)] [index (in-naturals)])
               (define field-idx (add1 index))
               (match pat
                 [(ignore-pattern&) succ]
                 [(variable-pattern& var)
                  (define var-temp (hash-ref temp-env var))
                  #`(let ([#,var-temp (vector-ref #,val #,field-idx)])
                      #,succ)]
                 [_
                  (define field-temp (fresh-id 'field))
                  #`(let ([#,field-temp (vector-ref #,val #,field-idx)])
                      #,(racketize-pattern-match pat pat-env temp-env field-temp fail succ))]))
           #,fail)]))
