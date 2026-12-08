#lang racket/base

(require
  "machine-structs.rkt"
  "primitives.rkt"
  "racketize/module.rkt"
  "topo-sort.rkt"
  racket/list
  racket/runtime-path
  racket/set
  racket/hash)
(provide
  run-program
  run-compiled-program
  racketize-modules
  (struct-out program-result))


(struct program-result (exit-code error-info stdout stderr))
(define-namespace-anchor anchor)
(define-runtime-path machine-structs-path "machine-structs.rkt")

(define (run-program modules signatures module-name main-name #:stdin stdin-bytes
                     #:args [supplied-args empty])
  (define racket-modules (racketize-modules modules signatures))
  (define ns (make-empty-namespace))
  (define host-ns (namespace-anchor->namespace anchor))
  (namespace-attach-module host-ns 'racket/base ns)
  (namespace-attach-module host-ns machine-structs-path ns)
  (parameterize ([current-namespace ns])
    (namespace-require 'racket/base))
  (define ms-spec #`(file #,(path->string machine-structs-path)))
  (eval-syntax
    #`(begin
        #,(make-prim-module-syntax ms-spec)
        #,@racket-modules)
    ns)
  (define main-fun
    (eval
      `(begin
         (require
           (only-in ',(mod-name->racket-mod-name module-name)
             [,main-name main-fun]))
         main-fun)
      ns))
  (run-compiled-program main-fun #:stdin stdin-bytes #:args supplied-args))

(define (run-compiled-program main-fun #:stdin stdin-bytes #:args [supplied-args empty])
  (define process-args (cons #"/binary-path" supplied-args))
  (define merged-process-args
    (apply bytes-append (map (lambda (arg) (bytes-append arg #"\0")) process-args)))
  (define stdin (open-input-bytes stdin-bytes 'stderr))
  (define stdout (open-output-bytes 'stdout))
  (define stderr (open-output-bytes 'stderr))

  (define return-val
    (let/ec exit-k
      (parameterize ([exit-parameter exit-k])
        (main-fun merged-process-args stdin stdout stderr))))

  (program-result
    (if (error-sentinal? return-val) 255 return-val)
    (and (error-sentinal? return-val) return-val)
    (get-output-bytes stdout)
    (get-output-bytes stderr)))


(define (racketize-modules modules signatures
                           #:submodule-ref? [submodule-ref? #f]
                           #:machine-structs-require-spec [machine-structs-require-spec #f])
  (for/list ([module (topo-sort (set->list modules))])
    (if machine-structs-require-spec
        (racketize-module module signatures
                          #:submodule-ref? submodule-ref?
                          #:machine-structs-require-spec machine-structs-require-spec)
        (racketize-module module signatures
                          #:submodule-ref? submodule-ref?))))
