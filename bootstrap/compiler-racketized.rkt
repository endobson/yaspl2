#lang racket/base

(require
  (for-syntax
    racket/base
    racket/file
    racket/runtime-path
    "compiler.rkt"
    "libraries.rkt"))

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
  (define prims-spec (datum->syntax #f "primitives.rkt"))
  (define racket-modules
    (for/list ([mod (in-list (racketize-modules modules signatures
                                               #:submodule-ref? #t
                                               #:machine-structs-require-spec ms-spec
                                               #:primitives-require-spec prims-spec))])
      (syntax-shift-phase-level mod -1)))
  (define main-fun-id (datum->syntax stx 'main-fun))
  #`(begin
      #,@racket-modules
      (require (only-in (submod "." compiler-main) [main #,main-fun-id]))))

(define-racketized-compiler)
