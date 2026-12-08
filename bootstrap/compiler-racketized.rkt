#lang racket/base

(require
  (for-syntax
    racket/base
    racket/file
    racket/runtime-path
    "compiler.rkt"
    "libraries.rkt"
    "primitives.rkt"))

(provide main-fun)

(begin-for-syntax
  (define-runtime-path compiler-list-file "../libraries/compiler.src.list")
  (define-runtime-path src-root ".."))

(define-syntax (define-racketized-compiler stx)
  (define compiler-files
    (for/list ([file (in-list (file->bytes-lines compiler-list-file))])
      (build-path src-root (bytes->path file))))
  (define-values (modules signatures) (load-modules compiler-files))
  (define ms-spec (datum->syntax #f "machine-structs.rkt"))
  (define prim-mod (syntax-shift-phase-level (make-prim-module-syntax ms-spec) -1))
  (define racket-modules
    (for/list ([mod (in-list (racketize-modules modules signatures
                                               #:submodule-ref? #t
                                               #:machine-structs-require-spec ms-spec))])
      (syntax-shift-phase-level mod -1)))
  (define main-fun-id (datum->syntax stx 'main-fun))
  #`(begin
      #,prim-mod
      #,@racket-modules
      (require (only-in (submod "." compiler-main) [main #,main-fun-id]))))

(define-racketized-compiler)
