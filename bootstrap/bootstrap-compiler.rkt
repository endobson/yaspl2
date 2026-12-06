#lang racket/base

(require
  "compiler.rkt"
  "compiler-racketized.rkt"
  racket/file
  racket/match
  racket/runtime-path)

(provide
  run-bootstrap-compiler)

(define-runtime-path runtime-list-file "../libraries/yaspl/runtime/runtime-sources.list")
(define-runtime-path src-root "..")

(define (run-bootstrap-compiler file-list-file main-function)
  (define runtime-files
    (for/list ([file (in-list (file->bytes-lines runtime-list-file))])
      (path->bytes (build-path src-root (bytes->path file)))))
  (define source-files
    (for/list ([file (in-list (file->bytes-lines file-list-file))])
      file))

  (match-define args
    (map
      string->bytes/utf-8
      (vector->list
        (current-command-line-arguments))))


  (let ([result (run-compiled-program main-fun #:stdin #""
                                      #:args `(,@args ,main-function ,@source-files ,@runtime-files))])
    (write-bytes (program-result-stdout result) (current-output-port))
    (write-bytes (program-result-stderr result) (current-error-port))
    (when (program-result-error-info result)
      (define err (program-result-error-info result))
      ((error-display-handler) (exn-message err) err))
    (exit (program-result-exit-code result))))
