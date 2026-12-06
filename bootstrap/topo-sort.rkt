#lang racket/base

(require
  "parser-structs.rkt"
  racket/list
  racket/set)


(provide topo-sort)

(define (mod-name<? a b)
  (let loop ([xs (module-name&-v a)] [ys (module-name&-v b)])
    (cond
      [(and (null? xs) (null? ys)) #f]
      [(null? xs) #t]
      [(null? ys) #f]
      [(eq? (car xs) (car ys)) (loop (cdr xs) (cdr ys))]
      [else (symbol<? (car xs) (car ys))])))

(define (topo-sort modules)
  (define module-hash
    (for/hash ([module (in-list modules)])
      (values (module&-name module) module)))

  (define edges
    (hash-copy
      (for/hash ([module (in-list modules)])
        (define imports
          (list->mutable-set
            (map imports&-module-name (module&-imports module))))
        ;; Remove primitive module until we support module signatures
        (set-remove! imports (module-name& '(prim)))
        (values (module&-name module) imports))))

  (define reverse-edges (make-hash))
  (for* ([(src dests) (in-hash edges)]
         [dest (in-set dests)])
    (set-add! (hash-ref! reverse-edges dest (λ () (mutable-set))) src))

  (define ready
    (sort
      (for/list ([(src dests) (in-hash edges)]
                 #:when (set-empty? dests))
        src)
      mod-name<?))
  (for ([mod (in-list ready)])
    (hash-remove! edges mod))
  (define order empty)

  (let loop ([ready ready])
    (unless (null? ready)
      (define mod (car ready))
      (define newly-ready
        (for/list ([mod2 (in-set (hash-ref reverse-edges mod (set)))]
                   #:when (let ([links (hash-ref edges mod2)])
                            (set-remove! links mod)
                            (and (set-empty? links)
                                 (begin (hash-remove! edges mod2) #t))))
          mod2))
      (set! order (cons mod order))
      (loop (if (null? newly-ready)
                (cdr ready)
                (sort (append newly-ready (cdr ready)) mod-name<?)))))
  (unless (= (length order) (length modules))
    (error 'topo-sort "Something went wrong: ~n~a~n~a" order (map module&-name modules)))
  (map (λ (name) (hash-ref module-hash name)) (reverse order)))
