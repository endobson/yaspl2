#lang racket/base

(require
  "module.rkt"
  "../parser-structs.rkt"
  "../signature-structs.rkt"
  "../type-structs.rkt"
  racket/list
  racket/match)

(define (check-equal! label actual expected)
  (unless (equal? actual expected)
    (error 'module-test "~a: expected ~s, got ~s" label expected actual)))

(define-namespace-anchor test-anchor)

(define (extract-require-forms mod-stx)
  (match (syntax->list mod-stx)
    [(list _mod _name _lang req-stx _body-stxs ...)
     (cdr (syntax->list req-stx))]))

(define (extract-define-inferred-names mod-stx)
  (match (syntax->list mod-stx)
    [(list _mod _name _lang _req-stx body-stxs ...)
     (for/list ([form (in-list body-stxs)]
                #:when (eq? (syntax-e (car (syntax->list form))) 'define))
       (match (syntax->list form)
         [(list _def _id expr-stx)
          (match (syntax->list expr-stx)
            [(list _#%exp lam-stx)
             (syntax-property lam-stx 'inferred-name)])]))]))

(define (make-sorted-test-module def-names)
  (define empty-block (block& '() (byte& 1)))
  (define defs
    (for/hash ([name (in-list def-names)])
      (values name (definition& (fun-pre-type '() '() (var-pre-type 'Int)) '() empty-block))))
  (module&
    (module-name& '(sort-test))
    (list (full-imports& (module-name& '(dep-mod))))
    (exports& '() '() '() '())
    '()
    defs
    (hash)))

(define (make-dep-signature val-names static-specs)
  (define fn-ty (fun-ty '() '() (int-ty)))
  (define vals
    (for/hash ([name (in-list val-names)])
      (values name fn-ty)))
  (define statics
    (for/hash ([spec (in-list static-specs)])
      (match-define (list s-name cons-mod cons-name empty-mod empty-name) spec)
      (values s-name
              (varargs-signature '() (int-ty) (int-ty)
                                 (module-name& cons-mod) cons-name
                                 (module-name& empty-mod) empty-name))))
  (hash (module-name& '(dep-mod))
        (module-signature (module-name& '(dep-mod)) vals (hash) (hash) statics)))

(module+ main
  ;; 1. Full-import values, full-import statics, and top-level definitions are sorted by symbol<?
  ;;    independent of hash construction order.
  (let* ([static-specs
          (list
            (list 'z-varargs '(c1) 'a-cons '(e1) 'a-empty)
            (list 'a-varargs '(c2) 'z-cons '(e2) 'z-empty)
            (list 'm-varargs '(c3) 'm-cons '(e3) 'm-empty))]
         [sigs-a (make-dep-signature '(z-val a-val m-val) static-specs)]
         [sigs-b (make-dep-signature '(m-val z-val a-val) (reverse static-specs))]
         [mod-a (make-sorted-test-module '(z-fn a-fn m-fn b-fn))]
         [mod-b (make-sorted-test-module '(b-fn m-fn z-fn a-fn))]
         [stx-a (racketize-module mod-a sigs-a)]
         [stx-b (racketize-module mod-b sigs-b)])
    (define reqs-a (map syntax->datum (extract-require-forms stx-a)))
    (define reqs-b (map syntax->datum (extract-require-forms stx-b)))

    ;; Index 0 is machine-structs, index 1 is full-import of dep-mod values,
    ;; indices 2..7 are the 3 sorted varargs pairs (cons + empty).
    (check-equal! "full-imports& values sorted"
                  (map car (cddr (list-ref reqs-a 1)))
                  '(a-val m-val z-val))
    (check-equal! "full-imports& values order independent of hash insertion"
                  (map car (cddr (list-ref reqs-b 1)))
                  '(a-val m-val z-val))

    (check-equal! "full-imports& statics sorted by static name"
                  (map (lambda (form) (car (caddr form))) (drop reqs-a 2))
                  '(z-cons z-empty m-cons m-empty a-cons a-empty))
    (check-equal! "full-imports& statics order independent of hash insertion"
                  (map (lambda (form) (car (caddr form))) (drop reqs-b 2))
                  '(z-cons z-empty m-cons m-empty a-cons a-empty))

    (check-equal! "definitions sorted by symbol<?"
                  (extract-define-inferred-names stx-a)
                  '(a-fn b-fn m-fn z-fn))
    (check-equal! "definitions order independent of hash insertion"
                  (extract-define-inferred-names stx-b)
                  '(a-fn b-fn m-fn z-fn)))

  ;; 2. Hygienic generate-temporary bindings do not collide across similar names (a1 vs a).
  (let ()
    (define fn-ty (fun-pre-type '() (list (var-pre-type 'Int)) (var-pre-type 'Int)))
    (define pair-type
      (define-type& 'Pair '()
        (list (variant& 'pair (list (variant-field& 'fst (var-pre-type 'Int))
                                    (variant-field& 'snd (var-pre-type 'Int)))))))
    (define defs
      (hash
        'a1 (definition& fn-ty '(x) (block& '() (variable& 'x)))
        'a (definition& fn-ty '(x)
                        (block& '()
                                (let& 'a1 (byte& 100)
                                      (block& '() (variable& 'a1)))))
        'compute (definition& (fun-pre-type '() '() (var-pre-type 'Pair))
                              '()
                              (block& '()
                                      (app& (variable& 'pair)
                                            (list (app& (variable& 'a1) (list (byte& 7)))
                                                  (app& (variable& 'a) (list (byte& 9)))))))))
    (define hygiene-mod
      (module&
        (module-name& '(hygiene-check))
        '()
        (exports& '()
                  (list (export& 'a1 'a1)
                        (export& 'a 'a)
                        (export& 'compute 'compute))
                  '()
                  '())
        (list pair-type)
        defs
        (hash)))
    (define stx (racketize-module hygiene-mod (hash)))
    (define ns (make-empty-namespace))
    (namespace-attach-module (namespace-anchor->namespace test-anchor) 'racket/base ns)
    (parameterize ([current-namespace ns])
      (namespace-require 'racket/base))
    (eval-syntax stx ns)
    (define compute-fn
      (eval '(begin (require (only-in 'hygiene-check compute)) compute) ns))
    (check-equal! "hygienic generated bindings evaluate cleanly"
                  (compute-fn)
                  (vector-immutable 'pair 7 100))))
