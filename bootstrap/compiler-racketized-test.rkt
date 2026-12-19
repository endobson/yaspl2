#lang racket/base

(require
  "compiler.rkt"
  "compiler-racketized.rkt"
  "libraries.rkt"
  "machine-structs.rkt"
  "parser-structs.rkt"
  (only-in (submod "primitives.rkt" prim))
  racket/file
  racket/runtime-path
  (prefix-in ybytes: (only-in (submod "compiler-racketized.rkt" bytes) bytes-append))
  (prefix-in yjl: (only-in (submod "compiler-racketized.rkt" join-list) jl->list))
  (prefix-in ylist: (only-in (submod "compiler-racketized.rkt" list) empty cons))
  (prefix-in wasm:
             (only-in (submod "compiler-racketized.rkt" formats_web-assembly)
                      signed-leb128
                      signed-leb128/10
                      const-i64-inst
                      function
                      function-type
                      module
                      no-start
                      module->binary-bytes)))

(define-runtime-path machine-structs-path "machine-structs.rkt")
(define-runtime-path primitives-path "primitives.rkt")
(define prim-mod-path `(submod (file ,(path->string primitives-path)) prim))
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
  (let ([_ (write-bytes #"before-panic" stdout 0 12)])
    (panic #"expected-boom")))
YASPL
  )

(define post-panic-source
  #<<YASPL
#:module (test-panic)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([_ (write-bytes #"recovered" stdout 0 9)])
    7))
YASPL
  )

(define prim-shadow-source
  #<<YASPL
#:module (test-prim-shadow)
#:import {
  (prim)
}
(export
  (#:values main))
(types)

(define (bytes-equal-loop [a : Bytes] [b : Bytes] [idx : Int] [len : Int]) : Boolean
  (if (= idx len)
      #t
      (if (= (u8->s64 (bytes-ref a idx)) (u8->s64 (bytes-ref b idx)))
          (bytes-equal-loop a b (+ idx 1) len)
          #f)))

(define (bytes-equal? [a : Bytes] [b : Bytes]) : Boolean
  (if (= (bytes-length a) (bytes-length b))
      (bytes-equal-loop a b 0 (bytes-length a))
      #f))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (let ([buf (make-bytes 3)])
    (let ([n (read-bytes buf stdin 0 3)])
      (let ([arr (make-array 2 0)])
        (begin
          (array-set! arr 0 (- (* 6 7) 42))
          (array-set! arr 1 (+ (array-ref arr 0) (array-length arr)))
          (let ([ok (and (and (= n 3)
                              (bytes-equal? args #"/binary-path\0foo\0bar\0"))
                         (and (or #f (< 1 2))
                              (and (not (= 1 2))
                                   (and (<= 2 2)
                                        (and (>= 3 2)
                                             (and (> 3 2)
                                                  (= (array-ref arr 1) 2)))))))])
            (if ok
                (begin
                  (bytes-set! buf 0 (u8 (+ (u8->s64 (bytes-ref buf 0)) 1)))
                  (let ([_ (write-bytes buf stdout 0 3)])
                    0))
                1)))))))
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
  (define prims-spec #`(file #,(path->string primitives-path)))
  (define racket-modules
    (racketize-modules modules signatures
                       #:submodule-ref? #t
                       #:machine-structs-require-spec ms-spec
                       #:primitives-require-spec prims-spec))
  (define bundle-stx
    #`(module test-bundle racket/base
        #,@racket-modules
        (require (only-in (submod "." test-main) [main compiled-main]))
        (provide compiled-main)))

  (define compile-ns (make-empty-namespace))
  (define host-ns (namespace-anchor->namespace test-anchor))
  (namespace-attach-module host-ns 'racket/base compile-ns)
  (namespace-attach-module host-ns machine-structs-path compile-ns)
  (namespace-attach-module host-ns prim-mod-path compile-ns)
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

  ;; 3. run-program handles panic cleanly via static prim submodule and recovers on module reuse
  (let-values ([(modules signatures) (load-sources (list (cons "panic.yaspl" panic-source)))])
    (define res (run-program modules signatures (module-name& '(test-panic)) 'main #:stdin #""))
    (check-equal! "run-program panic exit code" (program-result-exit-code res) 255)
    (check-equal! "run-program panic error-sentinal?" (error-sentinal? (program-result-error-info res)) #t)
    (check-equal! "run-program panic message"
                  (exn-message (program-result-error-info res))
                  "expected-boom")
    (check-equal! "run-program panic partial stdout" (program-result-stdout res) #"before-panic"))

  (let-values ([(modules signatures) (load-sources (list (cons "post-panic.yaspl" post-panic-source)))])
    (define ok-res (run-program modules signatures (module-name& '(test-panic)) 'main #:stdin #""))
    (check-equal! "post-panic reuse exit code" (program-result-exit-code ok-res) 7)
    (check-equal! "post-panic reuse error-info" (program-result-error-info ok-res) #f)
    (check-equal! "post-panic reuse stdout" (program-result-stdout ok-res) #"recovered"))

  ;; 4. Static prim submodule covers racket/base-shadowed primitives, stdin/stdout, and args
  (let-values ([(modules sigs) (load-sources (list (cons "shadow.yaspl" prim-shadow-source)))])
    (define shadow-res
      (run-program modules sigs (module-name& '(test-prim-shadow)) 'main
                   #:stdin #"abc"
                   #:args (list #"foo" #"bar")))
    (check-equal! "prim shadow exit code" (program-result-exit-code shadow-res) 0)
    (check-equal! "prim shadow stdout" (program-result-stdout shadow-res) #"bbc"))

  ;; 5. run-program isolates namespaces across repeated invocations with identical module names
  (let-values ([(mods1 sigs1) (load-sources (list (cons "dup1.yaspl" (make-dup-source 11))))]
               [(mods2 sigs2) (load-sources (list (cons "dup2.yaspl" (make-dup-source 22))))])
    (define res1 (run-program mods1 sigs1 (module-name& '(test-dup)) 'main #:stdin #""))
    (define res2 (run-program mods2 sigs2 (module-name& '(test-dup)) 'main #:stdin #""))
    (check-equal! "first isolated run-program exit code" (program-result-exit-code res1) 11)
    (check-equal! "second isolated run-program exit code" (program-result-exit-code res2) 22))

  ;; 6. Hygienic submodule-ref? bytecode round-trip handles colliding names, preserves
  ;;    inferred-name, and handles panic cleanly
  (let-values ([(modules signatures)
                (load-sources (list (cons "lib.yaspl" collision-lib-source)
                                    (cons "main.yaspl" collision-main-source)))])
    (define zo-bytes (compile-submodule-bundle modules signatures))
    (define run-ns (make-empty-namespace))
    (define host-ns (namespace-anchor->namespace test-anchor))
    (namespace-attach-module host-ns 'racket/base run-ns)
    (namespace-attach-module host-ns machine-structs-path run-ns)
    (namespace-attach-module host-ns prim-mod-path run-ns)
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
                  "submod-boom"))

  ;; 7. Direct run-compiled-program tests (args, stdin/stdout/stderr, exit-parameter panic)
  (define ok-compiled-res
    (run-compiled-program
      (lambda (args stdin stdout stderr)
        (check-equal! "compiled args" args #"/binary-path\0alpha\0beta\0")
        (check-equal! "compiled stdin" (read-bytes 16 stdin) #"in-data")
        (write-bytes #"out-data" stdout)
        (write-bytes #"err-data" stderr)
        42)
      #:stdin #"in-data"
      #:args (list #"alpha" #"beta")))
  (check-equal! "compiled ok exit code" (program-result-exit-code ok-compiled-res) 42)
  (check-equal! "compiled ok error-info" (program-result-error-info ok-compiled-res) #f)
  (check-equal! "compiled ok stdout" (program-result-stdout ok-compiled-res) #"out-data")
  (check-equal! "compiled ok stderr" (program-result-stderr ok-compiled-res) #"err-data")

  (define default-args-res
    (run-compiled-program
      (lambda (args stdin stdout stderr)
        (check-equal! "compiled default args" args #"/binary-path\0")
        0)
      #:stdin #""))
  (check-equal! "compiled default args exit code" (program-result-exit-code default-args-res) 0)

  (define panic-compiled-res
    (run-compiled-program
      (lambda (args stdin stdout stderr)
        (write-bytes #"partial-out" stdout)
        (write-bytes #"partial-err" stderr)
        ((exit-parameter)
         (error-sentinal "compiled-boom" (current-continuation-marks))))
      #:stdin #""))
  (check-equal! "compiled panic exit code" (program-result-exit-code panic-compiled-res) 255)
  (check-equal! "compiled panic error-sentinal?" (error-sentinal? (program-result-error-info panic-compiled-res)) #t)
  (check-equal! "compiled panic message" (exn-message (program-result-error-info panic-compiled-res)) "compiled-boom")
  (check-equal! "compiled panic stdout" (program-result-stdout panic-compiled-res) #"partial-out")
  (check-equal! "compiled panic stderr" (program-result-stderr panic-compiled-res) #"partial-err")

  ;; 8. Racket arbitrary-precision bignums normalize consistently across signed-leb128,
  ;;    signed-leb128/10, and const-i64-inst emission
  (define (wasm-sleb v)
    (ybytes:bytes-append (yjl:jl->list (wasm:signed-leb128 v))))

  (define (wasm-single-inst-bytes inst)
    (define nil (ylist:empty))
    (wasm:module->binary-bytes
      (wasm:module
        (ylist:cons (wasm:function-type nil nil) nil)
        nil
        (ylist:cons (wasm:function 0 nil (ylist:cons inst nil)) nil)
        nil nil nil nil
        (wasm:no-start)
        nil nil)))

  (define (expected-single-inst-module inst-bytes)
    (define code-body (bytes-append #"\x00" inst-bytes #"\x0B"))
    (define body-len (bytes-length code-body))
    (bytes-append
      #"\x00asm\x01\x00\x00\x00"
      #"\x01\x04\x01\x60\x00\x00"
      #"\x03\x02\x01\x00"
      #"\x0A" (bytes (+ body-len 2)) #"\x01" (bytes body-len) code-body))

  (check-equal! "wasm sleb #x8000000000000000"
                (wasm-sleb #x8000000000000000)
                #"\x80\x80\x80\x80\x80\x80\x80\x80\x80\x7F")
  (check-equal! "wasm sleb -#x8000000000000000"
                (wasm-sleb (- #x8000000000000000))
                #"\x80\x80\x80\x80\x80\x80\x80\x80\x80\x7F")
  (check-equal! "wasm sleb #xFFFFFFFFFFFFFFFF"
                (wasm-sleb #xFFFFFFFFFFFFFFFF)
                #"\x7F")
  (check-equal! "wasm sleb -1"
                (wasm-sleb -1)
                #"\x7F")
  (check-equal! "wasm sleb #xCAFEBABE00000000"
                (wasm-sleb #xCAFEBABE00000000)
                #"\x80\x80\x80\x80\xE0\xD7\xAE\xFF\x4A")
  (check-equal! "wasm sleb #x7FFFFFFFFFFFFFFF"
                (wasm-sleb #x7FFFFFFFFFFFFFFF)
                #"\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x00")

  (check-equal! "wasm sleb10 #x8000000000000000"
                (wasm:signed-leb128/10 #x8000000000000000)
                #"\x80\x80\x80\x80\x80\x80\x80\x80\x80\x7F")
  (check-equal! "wasm sleb10 #xFFFFFFFFFFFFFFFF"
                (wasm:signed-leb128/10 #xFFFFFFFFFFFFFFFF)
                #"\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x7F")
  (check-equal! "wasm sleb10 #xCAFEBABE00000000"
                (wasm:signed-leb128/10 #xCAFEBABE00000000)
                #"\x80\x80\x80\x80\xE0\xD7\xAE\xFF\xCA\x7F")
  (check-equal! "wasm sleb10 #x7FFFFFFFFFFFFFFF"
                (wasm:signed-leb128/10 #x7FFFFFFFFFFFFFFF)
                #"\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x00")

  (check-equal! "wasm const-i64 #x8000000000000000"
                (wasm-single-inst-bytes (wasm:const-i64-inst #x8000000000000000))
                (expected-single-inst-module #"\x42\x80\x80\x80\x80\x80\x80\x80\x80\x80\x7F"))
  (check-equal! "wasm const-i64 #xFFFFFFFFFFFFFFFF"
                (wasm-single-inst-bytes (wasm:const-i64-inst #xFFFFFFFFFFFFFFFF))
                (expected-single-inst-module #"\x42\x7F"))
  (check-equal! "wasm const-i64 #xCAFEBABE00000000"
                (wasm-single-inst-bytes (wasm:const-i64-inst #xCAFEBABE00000000))
                (expected-single-inst-module #"\x42\x80\x80\x80\x80\xE0\xD7\xAE\xFF\x4A"))
  (check-equal! "wasm const-i64 #x7FFFFFFFFFFFFFFF"
                (wasm-single-inst-bytes (wasm:const-i64-inst #x7FFFFFFFFFFFFFFF))
                (expected-single-inst-module #"\x42\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x00")))
