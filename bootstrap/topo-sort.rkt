#lang racket/base

(require
  "parser-structs.rkt")

(provide topo-sort)

(define prim-module-name (module-name& '(prim)))

(define (mod-name<? a b)
  (let loop ([xs (module-name&-v a)] [ys (module-name&-v b)])
    (cond
      [(and (null? xs) (null? ys)) #f]
      [(null? xs) #t]
      [(null? ys) #f]
      [(eq? (car xs) (car ys)) (loop (cdr xs) (cdr ys))]
      [else (symbol<? (car xs) (car ys))])))

(define (topo-sort modules)
  (define sorted-modules
    (vector->immutable-vector
      (list->vector (sort modules mod-name<? #:key module&-name))))
  (define count (vector-length sorted-modules))
  (define name->index
    (for/hash ([i (in-range count)])
      (values (module&-name (vector-ref sorted-modules i)) i)))
  (unless (= (hash-count name->index) count)
    (error 'topo-sort "Duplicate module name in ~a" (map module&-name modules)))

  (define (visit idx state order)
    (case (hash-ref state idx #f)
      [(visited) (values state order)]
      [(visiting)
       (error 'topo-sort "Cycle detected involving module ~a"
              (module&-name (vector-ref sorted-modules idx)))]
      [else
       (define mod (vector-ref sorted-modules idx))
       ;; Remove primitive module until we support module signatures
       (define dep-indices
         (sort
           (for/list ([imp (in-list (module&-imports mod))]
                      #:unless (equal? (imports&-module-name imp) prim-module-name))
             (define dep-name (imports&-module-name imp))
             (hash-ref name->index dep-name
                       (λ ()
                         (error 'topo-sort "Missing module ~a imported by ~a"
                                dep-name (module&-name mod)))))
           <))
       (define-values (state* order*)
         (for/fold ([state (hash-set state idx 'visiting)]
                    [order order])
                   ([dep-idx (in-list dep-indices)])
           (visit dep-idx state order)))
       (values (hash-set state* idx 'visited)
               (cons mod order*))]))

  (define-values (_state order)
    (for/fold ([state (hasheqv)]
               [order '()])
              ([i (in-range count)])
      (visit i state order)))
  (reverse order))
