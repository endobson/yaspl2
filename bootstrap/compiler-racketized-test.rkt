#lang racket/base

(require
  "compiler.rkt"
  "compiler-racketized.rkt"
  "libraries.rkt"
  "machine-structs.rkt"
  "parser-structs.rkt"
  "primitives.rkt"
  racket/file
  racket/runtime-path)

(define-runtime-path machine-structs-path "machine-structs.rkt")
(define-namespace-anchor test-anchor)

(define (check-equal! label actual expected)
  (unless (equal? actual expected)
    (error 'compiler-racketized-test "~a: expected ~s, got ~s" label expected actual)))

(define (load-sources sources)
  (define tmp-dir (make-temporary-directory "compiler-racketized-test-~a"))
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

(define (make-dup-source n)
  (format #<<YASPL
#:module (test-dup)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  ~a)
YASPL
          n))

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
          (panic #"submod-boom")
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

(define (compile-submodule-bundle modules signatures)
  (define ms-spec #`(file #,(path->string machine-structs-path)))
  (define prim-mod (make-prim-module-syntax ms-spec))
  (define racket-modules
    (racketize-modules modules signatures
                       #:submodule-ref? #t
                       #:machine-structs-require-spec ms-spec))
  (define bundle-stx
    #`(module test-bundle racket/base
        #,prim-mod
        #,@racket-modules
        (require (only-in (submod "." test-main) [main compiled-main]))
        (provide compiled-main)))

  (define compile-ns (make-empty-namespace))
  (define host-ns (namespace-anchor->namespace test-anchor))
  (namespace-attach-module host-ns 'racket/base compile-ns)
  (namespace-attach-module host-ns machine-structs-path compile-ns)
  (parameterize ([current-namespace compile-ns])
    (namespace-require 'racket/base)
    (define compiled (compile-syntax (namespace-syntax-introduce bundle-stx)))
    (define out (open-output-bytes))
    (write compiled out)
    (get-output-bytes out)))

(module+ main
  ;; 1. Precompiled compiler-racketized preserves inferred-name on main-fun
  (check-equal! "precompiled compiler main-fun object-name" (object-name main-fun) 'main)

  ;; 2. run-compiled-program executes precompiled compiler-racketized main-fun cleanly
  (let ([res (run-compiled-program main-fun #:stdin #"" #:args '())])
    (check-equal! "precompiled compiler missing-args exit code" (program-result-exit-code res) 1)
    (check-equal! "precompiled compiler missing-args error-info" (program-result-error-info res) #f)
    (check-equal! "precompiled compiler missing-args stdout" (program-result-stdout res) #"")
    (check-equal! "precompiled compiler missing-args stderr"
                  (program-result-stderr res)
                  #"No abi supplied.\n"))

  ;; 3. run-program handles panic cleanly without 3D syntax namespace mismatch
  (let-values ([(modules signatures) (load-sources (list (cons "panic.yaspl" panic-source)))])
    (define res (run-program modules signatures (module-name& '(test-panic)) 'main #:stdin #""))
    (check-equal! "run-program panic exit code" (program-result-exit-code res) 255)
    (check-equal! "run-program panic error-sentinal?" (error-sentinal? (program-result-error-info res)) #t)
    (check-equal! "run-program panic message"
                  (exn-message (program-result-error-info res))
                  "expected-boom"))

  ;; 4. run-program isolates namespaces across repeated invocations with identical module names
  (let-values ([(mods1 sigs1) (load-sources (list (cons "dup1.yaspl" (make-dup-source 11))))]
               [(mods2 sigs2) (load-sources (list (cons "dup2.yaspl" (make-dup-source 22))))])
    (define res1 (run-program mods1 sigs1 (module-name& '(test-dup)) 'main #:stdin #""))
    (define res2 (run-program mods2 sigs2 (module-name& '(test-dup)) 'main #:stdin #""))
    (check-equal! "first isolated run-program exit code" (program-result-exit-code res1) 11)
    (check-equal! "second isolated run-program exit code" (program-result-exit-code res2) 22))

  ;; 5. Hygienic submodule-ref? bytecode round-trip handles colliding names, preserves
  ;;    inferred-name, and handles panic cleanly
  (let-values ([(modules signatures)
                (load-sources (list (cons "lib.yaspl" collision-lib-source)
                                    (cons "main.yaspl" collision-main-source)))])
    (define zo-bytes (compile-submodule-bundle modules signatures))
    (define run-ns (make-empty-namespace))
    (define host-ns (namespace-anchor->namespace test-anchor))
    (namespace-attach-module host-ns 'racket/base run-ns)
    (namespace-attach-module host-ns machine-structs-path run-ns)
    (parameterize ([current-namespace run-ns]
                   [read-accept-compiled #t])
      (namespace-require 'racket/base)
      (eval (read (open-input-bytes zo-bytes)) run-ns))
    (define loaded-main
      (eval '(begin (require (only-in 'test-bundle compiled-main)) compiled-main) run-ns))

    (check-equal! "submodule-ref compiled-main object-name" (object-name loaded-main) 'main)

    (define ok-res (run-compiled-program loaded-main #:stdin #"g"))
    (check-equal! "submodule-ref ok exit code" (program-result-exit-code ok-res) 0)
    (check-equal! "submodule-ref ok stdout" (program-result-stdout ok-res) #"ok")

    (define panic-res (run-compiled-program loaded-main #:stdin #"p"))
    (check-equal! "submodule-ref panic exit code" (program-result-exit-code panic-res) 255)
    (check-equal! "submodule-ref panic error-sentinal?" (error-sentinal? (program-result-error-info panic-res)) #t)
    (check-equal! "submodule-ref panic message"
                  (exn-message (program-result-error-info panic-res))
                  "submod-boom")))
