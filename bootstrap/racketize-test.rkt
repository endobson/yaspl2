#lang racket/base

(require
  "compiler.rkt"
  "libraries.rkt"
  "machine-structs.rkt"
  "parser-structs.rkt"
  "primitives.rkt"
  racket/file
  racket/runtime-path)

(define-runtime-path machine-structs-path "machine-structs.rkt")

(define (check-equal! label actual expected)
  (unless (equal? actual expected)
    (error 'racketize-test "~a: expected ~s, got ~s" label expected actual)))

(define (load-sources sources)
  (define tmp-dir (make-temporary-directory "racketize-test-~a"))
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

(define panic-source
  #<<YASPL
#:module (test-panic)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (panic #"expected-boom"))
YASPL
  )

(define patterns-source
  #<<YASPL
#:module (test-patterns)
#:import {
  (prim)
}
(export
  (#:values main))
(types
  (define-type Pair
    (pair [fst : Int] [snd : Bytes]))
  (define-type Boxed
    (empty-box)
    (leaf [v : Int])
    (branch [left : Boxed] [right : Boxed])))

(define (classify [b : Boxed] [n : Int] [tag : Bytes]) : Int
  (case b
    [(branch (leaf 42) (branch (leaf _) (empty-box))) 10]
    [(leaf 7) 20]
    [(empty-box)
     (case n
       [1 30]
       [_ (case tag
            [#"ok" 31]
            [_ 32])])]
    [_ 40]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define (pair x y) (pair 11 #"hi"))
  (let ([sum (+ x
                (+ (pair-fst (pair 1 #""))
                   (+ (classify (branch (leaf 42) (branch (leaf 99) (empty-box))) 0 #"")
                      (+ (classify (leaf 7) 0 #"")
                         (+ (classify (empty-box) 1 #"")
                            (+ (classify (empty-box) 2 #"ok")
                               (+ (classify (empty-box) 2 #"no")
                                  (classify (branch (empty-box) (empty-box)) 0 #""))))))))])
    (if (and (= (write-bytes y stdout 0 2) 2) (= sum 175)) 0 1)))
YASPL
  )

(define collision-lib-source
  #<<YASPL
#:module (test-lib)
#:import {
  (prim)
}
(export
  (#:types Wrap)
  (#:values wrap wrap-a1 wrap-a a1 a v1 v val1 val fail1 fail field1 field g1 g)
  (#:patterns wrap))
(types
  (define-type Wrap
    (wrap [a1 : Int] [a : Int])))

(define (a1 [x : Int]) : Int (+ x 1))
(define (a [x : Int]) : Int (+ x 2))
(define (v1 [x : Int]) : Int (+ x 3))
(define (v [x : Int]) : Int (+ x 4))
(define (val1 [x : Int]) : Int (+ x 5))
(define (val [x : Int]) : Int (+ x 6))
(define (fail1 [x : Int]) : Int (+ x 7))
(define (fail [x : Int]) : Int (+ x 8))
(define (field1 [x : Int]) : Int (+ x 9))
(define (field [x : Int]) : Int (+ x 10))
(define (g1 [x : Int]) : Int (+ x 11))
(define (g [x : Int]) : Int (+ x 12))
YASPL
  )

(define collision-main-source
  #<<YASPL
#:module (test-main)
#:import {
  (prim)
  (test-lib)
}
(export
  (#:values main))
(types
  (define-type Choice
    (c-none)
    (c-pair [first : Wrap] [second : Int])))

(define (eval-choice [c : Choice]) : Int
  (case c
    [(c-pair (wrap 1 2) 3) 100]
    [(c-pair (wrap x y) z) (+ (+ x y) z)]
    [(c-none) 0]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([buf (make-bytes 1)])
    (let ([n (read-bytes buf stdin 0 1)])
      (if (and (= n 1) (= (u8->s64 (bytes-ref buf 0)) 112))
          (panic #"aot-boom")
          (let ([w (wrap (a1 0) (a 0))])
            (let ([val (+ (wrap-a1 w)
                          (+ (wrap-a w)
                             (+ (v1 0)
                                (+ (v 0)
                                   (+ (val1 0)
                                      (+ (val 0)
                                         (+ (fail1 0)
                                            (+ (fail 0)
                                               (+ (field1 0)
                                                  (+ (field 0)
                                                     (+ (g1 0)
                                                        (+ (g 0)
                                                           (+ (eval-choice (c-pair (wrap 1 2) 3))
                                                              (+ (eval-choice (c-pair (wrap 4 5) 6))
                                                                 (eval-choice (c-none))))))))))))))))])
              (if (and (= (write-bytes #"ok" stdout 0 2) 2) (= val 193)) 0 1)))))))
YASPL
  )

(define-namespace-anchor test-anchor)

(define (render-aot-bundle modules signatures)
  (define racket-modules (racketize-modules modules signatures #:submodule-ref? #t))
  (define bundle-datum
    `(module aot-bundle racket/base
       ,(make-prim-module-datum `(file ,(path->string machine-structs-path)))
       ,@(map syntax->datum racket-modules)
       (require (only-in (submod "." test-main) [main main-fun]))
       (provide main-fun)))
  (define out (open-output-string))
  (write bundle-datum out)
  (get-output-string out))

(module+ main
  ;; 1. run-program handles panic cleanly without 3D syntax namespace mismatch
  (let-values ([(modules signatures) (load-sources (list (cons "panic.yaspl" panic-source)))])
    (define res (run-program modules signatures (module-name& '(test-panic)) 'main #:stdin #""))
    (check-equal! "run-program panic exit code" (program-result-exit-code res) 255)
    (check-equal! "run-program panic error-sentinal?" (error-sentinal? (program-result-error-info res)) #t)
    (check-equal! "run-program panic message"
                  (exn-message (program-result-error-info res))
                  "expected-boom"))

  ;; 2. run-program handles unboxed immutable variants, accessors, match-define, and nested case clauses
  (let-values ([(modules signatures) (load-sources (list (cons "patterns.yaspl" patterns-source)))])
    (define res (run-program modules signatures (module-name& '(test-patterns)) 'main #:stdin #""))
    (check-equal! "run-program patterns exit code" (program-result-exit-code res) 0)
    (check-equal! "run-program patterns stdout" (program-result-stdout res) #"hi"))

  ;; 3. syntax->datum write/read round-trip + identifier collision safety + AOT panic
  (let-values ([(modules signatures)
                (load-sources (list (cons "lib.yaspl" collision-lib-source)
                                    (cons "main.yaspl" collision-main-source)))])
    (define serialized (render-aot-bundle modules signatures))
    (define ns (make-empty-namespace))
    (define host-ns (namespace-anchor->namespace test-anchor))
    (namespace-attach-module host-ns 'racket/base ns)
    (namespace-attach-module host-ns machine-structs-path ns)
    (parameterize ([current-namespace ns])
      (namespace-require 'racket/base))
    (eval (read (open-input-string serialized)) ns)
    (define main-fun
      (eval '(begin (require (only-in 'aot-bundle main-fun)) main-fun) ns))

    (define ok-res (run-compiled-program main-fun #:stdin #"g"))
    (check-equal! "AOT round-trip exit code" (program-result-exit-code ok-res) 0)
    (check-equal! "AOT round-trip stdout" (program-result-stdout ok-res) #"ok")

    (define panic-res (run-compiled-program main-fun #:stdin #"p"))
    (check-equal! "AOT panic exit code" (program-result-exit-code panic-res) 255)
    (check-equal! "AOT panic error-sentinal?" (error-sentinal? (program-result-error-info panic-res)) #t)
    (check-equal! "AOT panic message"
                  (exn-message (program-result-error-info panic-res))
                  "aot-boom")

    ;; 4. Determinism regardless of input module ordering
    (define reversed-serialized (render-aot-bundle (reverse modules) signatures))
    (check-equal! "deterministic racketize-modules output" reversed-serialized serialized)))
