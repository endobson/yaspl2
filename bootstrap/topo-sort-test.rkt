#lang racket/base

(require
  "parser-structs.rkt"
  "topo-sort.rkt"
  racket/list)

(define (make-partial-import name)
  (partial-imports& (module-name& name) '() '() '() '()))

(define (make-mod name deps #:partial-deps [partial-deps '()])
  (module&
    (module-name& name)
    (append (map (lambda (d) (full-imports& (module-name& d))) deps)
            (map make-partial-import partial-deps))
    (exports& '() '() '() '())
    '()
    '()
    '()))

(define (mod-names mods)
  (map (lambda (m) (module-name&-v (module&-name m))) mods))

(define (check-equal! label actual expected)
  (unless (equal? actual expected)
    (error 'topo-sort-test "~a: expected ~s, got ~s" label expected actual)))

(define (check-exn! label msg-rx thunk)
  (define raised #f)
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (set! raised #t)
                     (unless (regexp-match? msg-rx (exn-message e))
                       (error 'topo-sort-test
                              "~a: exception message ~s did not match ~s"
                              label (exn-message e) msg-rx)))])
    (thunk))
  (unless raised
    (error 'topo-sort-test "~a: expected exception matching ~s, but succeeded" label msg-rx)))

(define (check-valid-topo-order! label inputs result)
  (check-equal! (format "~a length" label) (length result) (length inputs))
  (define pos
    (for/hash ([m (in-list result)] [i (in-naturals)])
      (values (module&-name m) i)))
  (check-equal! (format "~a unique count" label) (hash-count pos) (length inputs))
  (for ([m (in-list inputs)])
    (unless (hash-has-key? pos (module&-name m))
      (error 'topo-sort-test "~a: missing module ~s in output" label (module&-name m))))
  (define prim-name (module-name& '(prim)))
  (for* ([m (in-list result)]
         [imp (in-list (module&-imports m))])
    (define dep (imports&-module-name imp))
    (unless (equal? dep prim-name)
      (define dep-pos (hash-ref pos dep))
      (define mod-pos (hash-ref pos (module&-name m)))
      (unless (< dep-pos mod-pos)
        (error 'topo-sort-test "~a: ~s appeared before dependency ~s"
               label (module&-name m) dep)))))

(define (seeded-shuffle xs seed)
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed seed)
    (shuffle xs)))

(module+ main
  ;; 1. Empty module list
  (check-equal! "empty list" (topo-sort '()) '())

  ;; 2. Single module with no imports
  (let ([single (list (make-mod '(solo) '()))])
    (check-equal! "single no imports" (mod-names (topo-sort single)) '((solo))))

  ;; 3. Single module importing (prim) once and multiple times
  (let ([prim-once (list (make-mod '(with-prim) '((prim))))]
        [prim-multi (list (make-mod '(with-multi-prim) '((prim) (prim)) #:partial-deps '((prim))))])
    (check-equal! "single with prim" (mod-names (topo-sort prim-once)) '((with-prim)))
    (check-equal! "single with multiple prim" (mod-names (topo-sort prim-multi)) '((with-multi-prim))))

  ;; 4. Linear chain a -> b -> c -> d across forward, reverse, and scrambled orderings
  (let* ([a (make-mod '(a) '((b)))]
         [b (make-mod '(b) '((c)))]
         [c (make-mod '(c) '((d)))]
         [d (make-mod '(d) '())]
         [expected '((d) (c) (b) (a))])
    (check-equal! "chain forward" (mod-names (topo-sort (list a b c d))) expected)
    (check-equal! "chain reverse" (mod-names (topo-sort (list d c b a))) expected)
    (check-equal! "chain scrambled" (mod-names (topo-sort (list c a d b))) expected))

  ;; 5. Diamond DAG mixing full-imports& and partial-imports&, deterministic across all 24 permutations
  ;;    and import order reversal
  (let* ([a1 (make-mod '(a) '((b)) #:partial-deps '((c)))]
         [a2 (make-mod '(a) '() #:partial-deps '((c) (b)))]
         [b (make-mod '(b) '((d)))]
         [c (make-mod '(c) '() #:partial-deps '((d)))]
         [d (make-mod '(d) '((prim)))]
         [base-list (list a1 b c d)]
         [ref (topo-sort base-list)])
    (check-valid-topo-order! "diamond base" base-list ref)
    (for ([perm (in-list (permutations base-list))] [i (in-naturals)])
      (define res (topo-sort perm))
      (check-equal! (format "diamond permutation ~a" i) (mod-names res) (mod-names ref)))
    (check-equal! "diamond reversed imports on a"
                  (mod-names (topo-sort (list a2 b c d)))
                  (mod-names ref)))

  ;; 6. Duplicate imports of the same module within one module (full + partial)
  (let* ([a (make-mod '(a) '((b) (b)) #:partial-deps '((b)))]
         [b (make-mod '(b) '((prim)))])
    (check-equal! "duplicate imports same dep"
                  (mod-names (topo-sort (list a b)))
                  '((b) (a))))

  ;; 7. Multi-segment & prefix module names: (a), (a b), (a c), (b)
  (let* ([m-a (make-mod '(a) '())]
         [m-ab (make-mod '(a b) '((a)))]
         [m-ac (make-mod '(a c) '())]
         [m-b (make-mod '(b) '((a b) (a c)))]
         [mods (list m-b m-ac m-ab m-a)]
         [ref (mod-names (topo-sort mods))])
    (check-valid-topo-order! "multi-segment" mods (topo-sort mods))
    (for ([perm (in-list (permutations mods))] [i (in-naturals)])
      (check-equal! (format "multi-segment perm ~a" i)
                    (mod-names (topo-sort perm))
                    ref))
    ;; Reversing (b)'s import order keeps output identical
    (let ([m-b-rev (make-mod '(b) '((a c) (a b)))])
      (check-equal! "multi-segment reversed imports"
                    (mod-names (topo-sort (list m-a m-ac m-b-rev m-ab)))
                    ref)))

  ;; 8. Disconnected components
  (let* ([c1-a (make-mod '(comp1 leaf) '((comp1 root)))]
         [c1-r (make-mod '(comp1 root) '())]
         [c2-a (make-mod '(comp2 mid) '((comp2 base)))]
         [c2-b (make-mod '(comp2 top) '((comp2 mid)))]
         [c2-r (make-mod '(comp2 base) '())]
         [c3 (make-mod '(isolated) '())]
         [mods (list c1-a c2-b c3 c1-r c2-r c2-a)]
         [ref (topo-sort mods)])
    (check-valid-topo-order! "disconnected" mods ref)
    (for ([seed (in-range 1 11)])
      (check-equal! (format "disconnected shuffle ~a" seed)
                    (mod-names (topo-sort (seeded-shuffle mods seed)))
                    (mod-names ref))))

  ;; 9. Larger multi-layer DAG (~40 modules across 5 layers + cross-layer, diamonds,
  ;;    (prim), duplicate imports, disconnected component)
  (let* ([layer0 (for/list ([i (in-range 8)])
                   (make-mod (list 'layer0 (string->symbol (format "m~a" i)))
                             (if (even? i) '((prim)) '())))]
         [layer1 (for/list ([i (in-range 8)])
                   (make-mod (list 'layer1 (string->symbol (format "m~a" i)))
                             (list '(prim)
                                   (list 'layer0 (string->symbol (format "m~a" (modulo i 8))))
                                   (list 'layer0 (string->symbol (format "m~a" (modulo (+ i 3) 8))))
                                   ;; duplicate import
                                   (list 'layer0 (string->symbol (format "m~a" (modulo i 8)))))))]
         [layer2 (for/list ([i (in-range 8)])
                   (make-mod (list 'layer2 (string->symbol (format "m~a" i)))
                             (list (list 'layer1 (string->symbol (format "m~a" i)))
                                   (list 'layer1 (string->symbol (format "m~a" (modulo (+ i 1) 8))))
                                   (list 'layer0 (string->symbol (format "m~a" (modulo (+ i 5) 8)))))
                             #:partial-deps
                             (list (list 'layer0 (string->symbol (format "m~a" (modulo (+ i 2) 8)))))))]
         [layer3 (for/list ([i (in-range 8)])
                   (make-mod (list 'layer3 (string->symbol (format "m~a" i)))
                             (list (list 'layer2 (string->symbol (format "m~a" i)))
                                   (list 'layer2 (string->symbol (format "m~a" (modulo (+ i 4) 8))))
                                   (list 'layer1 (string->symbol (format "m~a" (modulo (+ i 2) 8)))))))]
         [layer4 (for/list ([i (in-range 6)])
                   (make-mod (list 'layer4 (string->symbol (format "m~a" i)))
                             (list (list 'layer3 (string->symbol (format "m~a" i)))
                                   (list 'layer3 (string->symbol (format "m~a" (modulo (+ i 2) 8))))
                                   (list 'layer0 'm0))))]
         [extra-root (make-mod '(standalone base) '((prim)))]
         [extra-top (make-mod '(standalone top) '((standalone base) (prim)))]
         [all-mods (append layer0 layer1 layer2 layer3 layer4 (list extra-root extra-top))]
         [reversed-import-mods
          (for/list ([m (in-list all-mods)])
            (module& (module&-name m)
                     (reverse (module&-imports m))
                     (module&-exports m)
                     (module&-types m)
                     (module&-definitions m)
                     (module&-static-defs m)))]
         [ref (topo-sort all-mods)])
    (check-valid-topo-order! "40-mod multi-layer DAG" all-mods ref)
    (for ([seed (in-range 1 11)])
      (check-equal! (format "40-mod shuffle ~a" seed)
                    (mod-names (topo-sort (seeded-shuffle all-mods seed)))
                    (mod-names ref)))
    (check-equal! "40-mod reversed per-module imports"
                  (mod-names (topo-sort (seeded-shuffle reversed-import-mods 99)))
                  (mod-names ref)))

  ;; 10. Deep linear chain (1000 modules)
  (let* ([chain
          (for/list ([i (in-range 1000)])
            (define name (list 'chain (string->symbol (format "n~a" (+ 10000 i)))))
            (define deps
              (if (zero? i)
                  '()
                  (list (list 'chain (string->symbol (format "n~a" (+ 9999 i)))))))
            (make-mod name deps))]
         [expected-names
          (for/list ([i (in-range 1000)])
            (list 'chain (string->symbol (format "n~a" (+ 10000 i)))))]
         [res (topo-sort (seeded-shuffle chain 7))])
    (check-valid-topo-order! "deep 1000-node chain" chain res)
    (check-equal! "deep 1000-node chain exact order" (mod-names res) expected-names))

  ;; 11. Error cases
  ;; Self-cycle
  (check-exn! "self-cycle" #rx"Cycle"
              (lambda () (topo-sort (list (make-mod '(a) '((a)))))))

  ;; 2-node cycle
  (check-exn! "2-node cycle" #rx"Cycle"
              (lambda ()
                (topo-sort (list (make-mod '(a) '((b)))
                                 (make-mod '(b) '((a)))))))

  ;; 3-node cycle mixed with valid unrelated and dependent modules
  (check-exn! "3-node cycle with valid modules" #rx"Cycle"
              (lambda ()
                (topo-sort (list (make-mod '(valid-base) '())
                                 (make-mod '(valid-leaf) '((valid-base)))
                                 (make-mod '(cyc-a) '((cyc-b) (valid-base)))
                                 (make-mod '(cyc-b) '((cyc-c)))
                                 (make-mod '(cyc-c) '((cyc-a)))
                                 (make-mod '(after-cycle) '((cyc-a)))))))

  ;; Missing dependency
  (check-exn! "missing dependency" #rx"Missing"
              (lambda ()
                (topo-sort (list (make-mod '(a) '((missing)))))))

  ;; Duplicate module definitions
  (check-exn! "duplicate module names" #rx"Duplicate"
              (lambda ()
                (topo-sort (list (make-mod '(dup) '())
                                 (make-mod '(dup) '((prim))))))))
