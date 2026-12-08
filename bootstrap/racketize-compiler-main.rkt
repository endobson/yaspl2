#lang racket/base

(require
  "compiler.rkt"
  "libraries.rkt"
  "primitives.rkt"
  racket/file
  racket/runtime-path)

(define-runtime-path compiler-list-file "../libraries/compiler.src.list")
(define-runtime-path src-root "..")

(module+ main
  (define args (current-command-line-arguments))
  (unless (= (vector-length args) 1)
    (error 'racketize-compiler "Expected exactly 1 argument (<output-path>), got ~a"
           (vector-length args)))
  (define out-path (vector-ref args 0))
  (define compiler-files
    (for/list ([file (in-list (file->bytes-lines compiler-list-file))])
      (build-path src-root (bytes->path file))))
  (define-values (modules signatures) (load-modules compiler-files))
  (define racket-modules (racketize-modules modules signatures #:submodule-ref? #t))
  (call-with-output-file out-path #:exists 'replace
    (lambda (out)
      (displayln "#lang racket/base" out)
      (write (make-prim-module-datum "machine-structs.rkt") out)
      (newline out)
      (for ([mod (in-list racket-modules)])
        (write (syntax->datum mod) out)
        (newline out))
      (writeln '(require (only-in (submod "." compiler-main) [main main-fun])) out)
      (writeln '(provide main-fun) out))))
