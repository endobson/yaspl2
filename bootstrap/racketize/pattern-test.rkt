#lang racket/base

(require
  "pattern.rkt"
  "../compiler.rkt"
  "../libraries.rkt"
  "../machine-structs.rkt"
  "../parser-structs.rkt"
  racket/file
  racket/runtime-path
  racket/syntax)

(define-runtime-path machine-structs-path "../machine-structs.rkt")
(define-namespace-anchor test-anchor)

(define (check-equal! label actual expected)
  (unless (equal? actual expected)
    (error 'pattern-test "~a: expected ~s, got ~s" label expected actual)))

(define (count-symbol-in-datum sym datum)
  (let loop ([d datum])
    (cond
      [(eq? d sym) 1]
      [(pair? d) (+ (loop (car d)) (loop (cdr d)))]
      [else 0])))

(define (eval-pattern-match pat pat-env vars val fail-thunk succ-proc)
  (define temp-env
    (for/hash ([v (in-list vars)])
      (values v (generate-temporary v))))
  (define val-id (generate-temporary 'val))
  (define fail-id (generate-temporary 'fail))
  (define match-stx
    (racketize-pattern-match
      pat pat-env temp-env val-id
      #`(#,fail-id)
      #`(succ-fn #,@(for/list ([v (in-list vars)]) (hash-ref temp-env v)))
      #:variant-name-id #'variant-val-variant-name
      #:variant-field-ref-id #'variant-val-field-ref))
  (define ns (make-empty-namespace))
  (define host-ns (namespace-anchor->namespace test-anchor))
  (namespace-attach-module host-ns 'racket/base ns)
  (namespace-attach-module host-ns machine-structs-path ns)
  (parameterize ([current-namespace ns])
    (namespace-require 'racket/base))
  (eval-syntax
    #`(module pat-unit racket/base
        (require (only-in (file #,(path->string machine-structs-path))
                   variant-val-variant-name
                   variant-val-field-ref))
        (provide run-match)
        (define (run-match #,val-id fail-fn succ-fn)
          (let ([#,fail-id (lambda () (fail-fn))])
            #,match-stx)))
    ns)
  (define run-match
    (eval '(begin (require (only-in 'pat-unit run-match)) run-match) ns))
  (run-match val fail-thunk succ-proc))

(define (load-sources sources)
  (define tmp-dir (make-temporary-directory "pattern-test-~a"))
  (dynamic-wind
    void
    (lambda ()
      (define paths
        (for/list ([entry (in-list sources)])
          (define p (build-path tmp-dir (car entry)))
          (call-with-output-file p #:exists 'replace
            (lambda (out) (display (cdr entry) out)))
          p))
      (load-modules paths))
    (lambda ()
      (delete-directory/files tmp-dir))))

(define match-define-source
  #<<YASPL
#:module (test-match-define)
#:import {
  (prim)
}
(export
  (#:values run-match-define-tests))
(types
  (define-type Pair
    (pair [fst : Int] [snd : Bytes]))
  (define-type Wrap
    (wrap [inner : Pair])))

(define (make-pair-once [counter : (Array Int)] [a : Int] [b : Bytes]) : Pair
  (begin
    (array-set! counter 0 (+ (array-ref counter 0) 1))
    (pair a b)))

(define (run-match-define-tests [stdout : OutputPort]) : Int
  (match-define v (+ 10 5))
  (match-define _ 999)
  (let ([c (make-array 1 0)])
    (match-define (pair a _) (make-pair-once c 20 #"ignored"))
    (match-define (wrap (pair b s)) (wrap (pair 7 #"ok")))
    (let ([p (pair 12 #"xy")])
      (let ([total (+ v (+ a (+ b (+ (array-ref c 0) (+ (pair-fst p) (bytes-length (pair-snd p)))))))])
        (if (and (= total 57) (= (write-bytes s stdout 0 2) 2)) 0 1)))))
YASPL
  )

(define case-matching-source
  #<<YASPL
#:module (test-case-matching)
#:import {
  (prim)
}
(export
  (#:values run-case-matching-tests))
(types
  (define-type Boxed
    (empty-box)
    (leaf [v : Int])
    (branch [left : Boxed] [right : Boxed])))

(define (classify-box [b : Boxed]) : Int
  (case b
    [(branch (leaf 42) (branch (leaf x) (empty-box))) (+ 100 x)]
    [(branch (leaf x) _) (+ 200 x)]
    [(leaf 7) 300]
    [(leaf x) (+ 400 x)]
    [(empty-box) 500]
    [_ 600]))

(define (classify-int [n : Int]) : Int
  (case n
    [0 1]
    [42 2]
    [-7 3]
    [4611686018427387904 4]
    [_ 5]))

(define (classify-bytes [b : Bytes]) : Int
  (case b
    [#"" 10]
    [#"ok" 20]
    [#"hi" 30]
    [_ 40]))

(define (nested-case [b1 : Boxed] [b2 : Boxed]) : Int
  (case b1
    [(leaf x)
     (case b2
       [(leaf y) (+ x y)]
       [(empty-box) (+ x 1000)]
       [_ 0])]
    [(empty-box) 2000]
    [_ 3000]))

(define (count-scrutinee) : Int
  (let ([c (make-array 1 0)])
    (case (begin (array-set! c 0 (+ (array-ref c 0) 1)) (leaf 99))
      [(leaf 1) 10]
      [(leaf 2) 20]
      [(leaf 3) 30]
      [(leaf 99) (array-ref c 0)]
      [_ 99])))

(define (run-case-matching-tests) : Int
  (let ([dyn-hi (make-bytes 2)])
    (begin
      (bytes-set! dyn-hi 0 (u8 104))
      (bytes-set! dyn-hi 1 (u8 105))
      (let ([s1 (+ (+ (+ (classify-box (branch (leaf 42) (branch (leaf 5) (empty-box))))
                         (classify-box (branch (leaf 42) (branch (empty-box) (empty-box)))))
                      (+ (classify-box (leaf 7))
                         (classify-box (leaf 11))))
                   (+ (classify-box (empty-box))
                      (classify-box (branch (empty-box) (empty-box)))))])
        (let ([s2 (+ (+ (classify-int 0) (classify-int 42))
                     (+ (classify-int -7)
                        (+ (classify-int 4611686018427387904)
                           (classify-int 4611686018427387903))))])
          (let ([s3 (+ (+ (classify-bytes #"") (classify-bytes #"ok"))
                       (+ (classify-bytes dyn-hi) (classify-bytes #"other")))])
            (let ([s4 (+ (+ (nested-case (leaf 8) (leaf 9))
                            (nested-case (leaf 8) (empty-box)))
                         (+ (nested-case (empty-box) (leaf 1))
                            (count-scrutinee)))])
              (let ([sum (+ (+ s1 s2) (+ s3 s4))])
                (if (= sum 5299) 0 1)))))))))
YASPL
  )

(define cross-module-provider-source
  #<<YASPL
#:module (test-pat-provider)
#:import {
  (prim)
}
(export
  (#:types Boxed Pair)
  (#:values box-a box-b make-pair)
  (#:patterns box-a box-b make-pair))
(types
  (define-type Boxed
    (box-a [v : Int])
    (box-b [v : Int]))
  (define-type Pair
    (make-pair [fst : Int] [snd : Int])))
YASPL
  )

(define main-test-source
  #<<YASPL
#:module (test-pat-main)
#:import {
  (prim)
  (test-match-define)
  (test-case-matching)
  [(test-pat-provider)
   (#:types Boxed Pair)
   (#:values box-a box-b make-pair)
   (#:patterns [box-a local-a] box-b [make-pair local-pair])]
}
(export
  (#:values main))
(types)

(define (eval-boxed [b : Boxed]) : Int
  (case b
    [(local-a x) (+ x 10)]
    [(box-b y) (+ y 20)]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define (local-pair x y) (make-pair 3 4))
  (let ([r1 (run-match-define-tests stdout)])
    (let ([r2 (run-case-matching-tests)])
      (let ([sum (+ (+ x y) (+ (eval-boxed (box-a 5)) (eval-boxed (box-b 6))))])
        (if (and (= r1 0) (and (= r2 0) (= sum 48))) 0 1)))))
YASPL
  )

(module+ main
  ;; 1. Syntax generation invariants for racketize-pattern-match
  (let ([val-id #'val]
        [x-id #'x_bound])
    (define ignore-stx
      (racketize-pattern-match
        (ignore-pattern&) (hash) (hash) val-id #'fail-expr #'succ-expr
        #:variant-name-id #'variant-val-variant-name
        #:variant-field-ref-id #'variant-val-field-ref))
    (check-equal! "ignore-pattern emits succ directly" (syntax->datum ignore-stx) 'succ-expr)

    (define bytes-stx
      (racketize-pattern-match
        (bytes-pattern& #"abc") (hash) (hash) val-id #'fail-expr #'succ-expr
        #:variant-name-id #'variant-val-variant-name
        #:variant-field-ref-id #'variant-val-field-ref))
    (check-equal! "bytes-pattern uses bytes=?" (count-symbol-in-datum 'bytes=? (syntax->datum bytes-stx)) 1)
    (check-equal! "bytes-pattern avoids equal?" (count-symbol-in-datum 'equal? (syntax->datum bytes-stx)) 0)

    (define byte-stx
      (racketize-pattern-match
        (byte-pattern& 42) (hash) (hash) val-id #'fail-expr #'succ-expr
        #:variant-name-id #'variant-val-variant-name
        #:variant-field-ref-id #'variant-val-field-ref))
    (check-equal! "byte-pattern uses eqv?" (count-symbol-in-datum 'eqv? (syntax->datum byte-stx)) 1)
    (check-equal! "byte-pattern avoids equal?" (count-symbol-in-datum 'equal? (syntax->datum byte-stx)) 0)

    (define all-ignored-stx
      (racketize-pattern-match
        (abstraction-pattern& 'pair (list (ignore-pattern&) (ignore-pattern&)))
        (hash 'pair 'pair)
        (hash)
        val-id
        #'fail-expr
        #'succ-expr
        #:variant-name-id #'variant-val-variant-name
        #:variant-field-ref-id #'variant-val-field-ref))
    (define all-ignored-datum (syntax->datum all-ignored-stx))
    (check-equal! "abstraction tag check uses eq?" (count-symbol-in-datum 'eq? all-ignored-datum) 1)
    (check-equal! "abstraction tag check avoids equal?" (count-symbol-in-datum 'equal? all-ignored-datum) 0)
    (check-equal! "ignored fields emit zero variant-val-field-refs"
                  (count-symbol-in-datum 'variant-val-field-ref all-ignored-datum)
                  0)

    (define var-and-ignore-stx
      (racketize-pattern-match
        (abstraction-pattern& 'pair (list (variable-pattern& 'x) (ignore-pattern&)))
        (hash 'pair 'pair)
        (hash 'x x-id)
        val-id
        #'fail-expr
        #'succ-expr
        #:variant-name-id #'variant-val-variant-name
        #:variant-field-ref-id #'variant-val-field-ref))
    (define var-and-ignore-datum (syntax->datum var-and-ignore-stx))
    (check-equal! "partial ignore emits only non-ignored variant-val-field-ref"
                  (count-symbol-in-datum 'variant-val-field-ref var-and-ignore-datum)
                  1)
    (check-equal! "variable field binds directly without extra let"
                  var-and-ignore-datum
                  '(if (eq? (variant-val-variant-name val) 'pair)
                       (let ([x_bound (variant-val-field-ref val 0)])
                         succ-expr)
                       fail-expr)))

  ;; 2. Direct runtime tests of racketize-pattern-match
  ;; 2a. ignore-pattern& and variable-pattern&
  (let ([fails 0])
    (check-equal! "eval ignore match"
                  (eval-pattern-match (ignore-pattern&) (hash) '() 'anything
                                      (lambda () (set! fails (+ fails 1)) 'failed)
                                      (lambda () 'ok))
                  'ok)
    (check-equal! "eval ignore fail count" fails 0))

  (let ([fails 0])
    (check-equal! "eval variable match"
                  (eval-pattern-match (variable-pattern& 'v) (hash) '(v) 123
                                      (lambda () (set! fails (+ fails 1)) 'failed)
                                      (lambda (v) (+ v 1)))
                  124)
    (check-equal! "eval variable fail count" fails 0))

  ;; 2b. byte-pattern& with fixnums and 64-bit bignums
  (for ([target (in-list (list 0 42 -7 4611686018427387904 -4611686018427387905))]
        [mismatch (in-list (list 1 43 -8 4611686018427387905 -4611686018427387904))])
    (let ([fails 0])
      (check-equal! (format "eval byte match ~a" target)
                    (eval-pattern-match (byte-pattern& target) (hash) '() target
                                        (lambda () (set! fails (+ fails 1)) 'failed)
                                        (lambda () 'matched))
                    'matched)
      (check-equal! (format "eval byte match fail count ~a" target) fails 0))
    (let ([fails 0])
      (check-equal! (format "eval byte mismatch ~a" target)
                    (eval-pattern-match (byte-pattern& target) (hash) '() mismatch
                                        (lambda () (set! fails (+ fails 1)) 'failed)
                                        (lambda () 'matched))
                    'failed)
      (check-equal! (format "eval byte mismatch fail count ~a" target) fails 1)))

  ;; 2c. bytes-pattern& with immutable and mutable bytes
  (for ([target (in-list (list #"" #"abc"))]
        [probe (in-list (list (bytes) (bytes 97 98 99)))]
        [mismatch (in-list (list #"x" #"abd"))])
    (let ([fails 0])
      (check-equal! (format "eval bytes match ~s" target)
                    (eval-pattern-match (bytes-pattern& target) (hash) '() probe
                                        (lambda () (set! fails (+ fails 1)) 'failed)
                                        (lambda () 'matched))
                    'matched)
      (check-equal! (format "eval bytes match fail count ~s" target) fails 0))
    (let ([fails 0])
      (check-equal! (format "eval bytes mismatch ~s" target)
                    (eval-pattern-match (bytes-pattern& target) (hash) '() mismatch
                                        (lambda () (set! fails (+ fails 1)) 'failed)
                                        (lambda () 'matched))
                    'failed)
      (check-equal! (format "eval bytes mismatch fail count ~s" target) fails 1)))

  ;; 2d. abstraction-pattern& (0-field, ignored field skips field ref, nested match, pattern rename)
  (let ([fails 0])
    (check-equal! "eval 0-field match"
                  (eval-pattern-match (abstraction-pattern& 'empty-box '())
                                      (hash 'empty-box 'empty-box)
                                      '()
                                      (make-variant-val 'empty-box)
                                      (lambda () (set! fails (+ fails 1)) 'failed)
                                      (lambda () 'matched))
                  'matched)
    (check-equal! "eval 0-field tag mismatch"
                  (eval-pattern-match (abstraction-pattern& 'empty-box '())
                                      (hash 'empty-box 'empty-box)
                                      '()
                                      (make-variant-val 'other)
                                      (lambda () (set! fails (+ fails 1)) 'failed)
                                      (lambda () 'matched))
                  'failed)
    (check-equal! "eval 0-field mismatch fail count" fails 1))

  ;; Dynamically verify ignore-pattern& skips field ref (second field omitted from test value)
  (check-equal! "eval ignored field does not read field"
                (eval-pattern-match
                  (abstraction-pattern& 'pair (list (variable-pattern& 'x) (ignore-pattern&)))
                  (hash 'pair 'pair)
                  '(x)
                  (make-variant-val 'pair 10)
                  (lambda () 'failed)
                  (lambda (x) x))
                10)

  ;; Deeply nested abstraction + literal pattern: verify exact fail count on match and mismatches
  (let ([nested-pat
         (abstraction-pattern&
           'branch
           (list (abstraction-pattern& 'leaf (list (byte-pattern& 42)))
                 (abstraction-pattern&
                   'branch
                   (list (abstraction-pattern& 'leaf (list (variable-pattern& 'x)))
                         (abstraction-pattern& 'empty-box '())))))]
        [pat-env (hash 'branch 'branch 'leaf 'leaf 'empty-box 'empty-box)])
    (let ([fails 0])
      (check-equal! "eval nested abstraction match"
                    (eval-pattern-match
                      nested-pat pat-env '(x)
                      (make-variant-val 'branch
                                        (make-variant-val 'leaf 42)
                                        (make-variant-val 'branch
                                                          (make-variant-val 'leaf 7)
                                                          (make-variant-val 'empty-box)))
                      (lambda () (set! fails (+ fails 1)) 'failed)
                      (lambda (x) x))
                    7)
      (check-equal! "eval nested match fail count" fails 0))

    (for ([bad-case
           (in-list
             (list
               (cons "outer tag mismatch" (make-variant-val 'leaf 42))
               (cons "inner literal mismatch"
                     (make-variant-val 'branch
                                       (make-variant-val 'leaf 99)
                                       (make-variant-val 'branch
                                                         (make-variant-val 'leaf 7)
                                                         (make-variant-val 'empty-box))))
               (cons "nested inner tag mismatch"
                     (make-variant-val 'branch
                                       (make-variant-val 'leaf 42)
                                       (make-variant-val 'branch
                                                         (make-variant-val 'empty-box)
                                                         (make-variant-val 'empty-box))))))])
      (let ([fails 0])
        (check-equal! (car bad-case)
                      (eval-pattern-match
                        nested-pat pat-env '(x) (cdr bad-case)
                        (lambda () (set! fails (+ fails 1)) 'failed)
                        (lambda (x) x))
                      'failed)
        (check-equal! (format "~a fail count" (car bad-case)) fails 1))))

  ;; Pattern renaming via pat-env
  (check-equal! "eval renamed pattern matches exported tag"
                (eval-pattern-match
                  (abstraction-pattern& 'local-leaf (list (variable-pattern& 'x)))
                  (hash 'local-leaf 'exported-leaf)
                  '(x)
                  (make-variant-val 'exported-leaf 55)
                  (lambda () 'failed)
                  (lambda (x) x))
                55)
  (check-equal! "eval renamed pattern rejects local tag symbol"
                (eval-pattern-match
                  (abstraction-pattern& 'local-leaf (list (variable-pattern& 'x)))
                  (hash 'local-leaf 'exported-leaf)
                  '(x)
                  (make-variant-val 'local-leaf 55)
                  (lambda () 'failed)
                  (lambda (x) x))
                'failed)

  ;; 2e. variant-val runtime helpers (encapsulated representation in machine-structs.rkt)
  (let ([v0 (make-variant-val 'empty)]
        [v1 (make-variant-val 'single 42)]
        [v2 (make-variant-val 'pair 'left 'right)])
    (check-equal! "0-field variant tag" (variant-val-variant-name v0) 'empty)
    (check-equal! "1-field variant tag" (variant-val-variant-name v1) 'single)
    (check-equal! "1-field variant field 0" (variant-val-field-ref v1 0) 42)
    (check-equal! "2-field variant tag" (variant-val-variant-name v2) 'pair)
    (check-equal! "2-field variant field 0" (variant-val-field-ref v2 0) 'left)
    (check-equal! "2-field variant field 1" (variant-val-field-ref v2 1) 'right)
    (for ([idx (in-list '(0 1))]
          [expected (in-list '(left right))])
      (check-equal! (format "2-field variant dynamic index ~a" idx)
                    (variant-val-field-ref v2 idx)
                    expected)))

  ;; 3. End-to-end YASPL tests via load-modules + run-program
  (let-values ([(modules signatures)
                (load-sources (list (cons "match-define.yaspl" match-define-source)
                                    (cons "case-matching.yaspl" case-matching-source)
                                    (cons "provider.yaspl" cross-module-provider-source)
                                    (cons "main.yaspl" main-test-source)))])
    (define res (run-program modules signatures (module-name& '(test-pat-main)) 'main #:stdin #""))
    (check-equal! "YASPL end-to-end exit code" (program-result-exit-code res) 0)
    (check-equal! "YASPL end-to-end stdout" (program-result-stdout res) #"ok")))
