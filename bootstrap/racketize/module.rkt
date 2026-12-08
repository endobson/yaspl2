#lang racket/base

(require
  "pattern.rkt"
  "../parser-structs.rkt"
  "../signature-structs.rkt"
  "../utils.rkt"
  racket/list
  racket/match
  racket/runtime-path
  racket/syntax)

(provide
  racketize-module
  mod-name->racket-mod-name)

(define-runtime-path machine-structs-path "../machine-structs.rkt")
(define-runtime-path primitives-path "../primitives.rkt")

;; patterns is a (Hash Symbol Symbol)
;; values is a (Hash Symbol Identifier)
;; statics is a (Hash Symbol varargs-bindings)
(struct environment (patterns values statics variant-name-id variant-field-ref-id))
(struct varargs-bindings (cons-id empty-id))

(define (environment-set/value env var id)
  (match-define (environment pats vals statics variant-name-id field-ref-id) env)
  (environment pats (hash-set vals var id) statics variant-name-id field-ref-id))

(define (environment-ref/value env var f)
  (hash-ref (environment-values env) var f))

(define (environment-ref/static env var f)
  (hash-ref (environment-statics env) var f))


(define (racketize-module module signatures
                          #:submodule-ref? [submodule-ref? #f]
                          #:machine-structs-require-spec [machine-structs-require-spec #f]
                          #:primitives-require-spec [primitives-require-spec #f])
  (define ms-require-spec
    (or machine-structs-require-spec #`(file #,(path->string machine-structs-path))))
  (define prims-require-spec
    (or primitives-require-spec #`(file #,(path->string primitives-path))))
  ;;mapping to identifiers
  (define local-env (make-hash))
  (define local-pattern-env (make-hash))
  ;;mapping to varargs-bindings
  (define local-static-env (make-hash))

  ;; TODO actually support more complicated pattern bindings
  (for ([imports (in-list (module&-imports module))])
    (match imports
      [(partial-imports& mod-name _ _ patterns _)
       (for ([import (in-list patterns)])
         (hash-set! local-pattern-env (import&-local-name import)
                    (import&-exported-name import)))]
      [(full-imports& mod-name)
       (match (hash-ref signatures mod-name)
         [(module-signature _ _ _ patterns _)
          (for ([export (in-hash-keys patterns)])
            (hash-set! local-pattern-env export export))])]))
  ;; Import forms use no lexical context as it is much faster.
  (define (null-context v) (datum->syntax #f v))
  (define (quoted-mod-name mod-name)
    (cond
      [(equal? mod-name (module-name& '(prim)))
       #`(submod #,prims-require-spec #,(null-context 'prim))]
      [submodule-ref?
       #`(submod ".." #,(null-context (mod-name->racket-mod-name mod-name)))]
      [else
       (null-context `(,#'quote ,(mod-name->racket-mod-name mod-name)))]))
  (define make-variant-val-id (generate-temporary 'make-variant-val))
  (define variant-val-variant-name-id (generate-temporary 'variant-val-variant-name))
  (define variant-val-field-ref-id (generate-temporary 'variant-val-field-ref))
  (define module-import-forms
    (for/list ([imports (in-list (module&-imports module))])
      (match imports
        [(partial-imports& mod-name _ values _ _)
         #`(only-in #,(quoted-mod-name mod-name)
             #,@(for/list ([import (in-list values)])
                  (define id (generate-temporary (import&-local-name import)))
                  (hash-set! local-env (import&-local-name import) id)
                  `[,(null-context (import&-exported-name import)) ,id]))]
        [(full-imports& mod-name)
         #`(only-in #,(quoted-mod-name mod-name)
             #,@(match (hash-ref signatures mod-name)
                  [(module-signature _ values _ _ _)
                   (for/list ([export (in-list (sort (hash-keys values) symbol<?))])
                     (define id (generate-temporary export))
                     (hash-set! local-env export id)
                     `[,(null-context export) ,id])]))])))
  (define static-import-forms
    (append*
      (for/list ([imports (in-list (module&-imports module))])
        (define static-names
          (match imports
            [(partial-imports& mod-name _ _ _ statics) statics]
            [(full-imports& mod-name)
             (match (hash-ref signatures mod-name)
               [(module-signature _ _ _ _ statics)
                (for/list ([export (in-list (sort (hash-keys statics) symbol<?))])
                  (import& export export))])]))

        (define mod-name (imports&-module-name imports))
        (append*
          (for/list ([import static-names])
            (match (hash-ref (module-signature-statics (hash-ref signatures mod-name))
                             (import&-exported-name import))
              [(varargs-signature _ _ _ cons-mod cons-name empty-mod empty-name)
               (define cons-id (generate-temporary cons-name))
               (define empty-id (generate-temporary empty-name))
               (hash-set! local-static-env (import&-local-name import)
                          (varargs-bindings cons-id empty-id))
               (list
                 #`(only-in #,(quoted-mod-name cons-mod)
                     [#,(null-context cons-name) #,cons-id])
                 #`(only-in #,(quoted-mod-name empty-mod)
                     [#,(null-context empty-name) #,empty-id]))]))))))

  (define variant-defs
    (append*
      (append*
        (for/list ([type (in-list (module&-types module))])
          (for/list ([variant (in-list (define-type&-variants type))])
            (define variant-name (variant&-name variant))
            (define constructor-id (generate-temporary variant-name))
            (hash-set! local-env variant-name constructor-id)
            (hash-set! local-pattern-env variant-name variant-name)

            (cons
              (let ([vs (generate-temporaries (variant&-fields variant))])
                (if (null? vs)
                    #`(define #,constructor-id
                        (let ([v (#,make-variant-val-id '#,variant-name)])
                          (lambda () v)))
                    #`(define (#,constructor-id #,@vs)
                        (#,make-variant-val-id '#,variant-name #,@vs))))
              (for/list ([field (variant&-fields variant)] [index (in-naturals)])
                (define field-name (variant-field&-name field))
                (define field-id (generate-temporary field-name))
                (hash-set! local-env
                  (string->symbol (format "~a-~a" variant-name field-name))
                  field-id)
                #`(define (#,field-id v)
                    (#,variant-val-field-ref-id v #,index)))))))))


  (define sorted-def-names
    (sort (hash-keys (module&-definitions module)) symbol<?))

  (for ([name (in-list sorted-def-names)])
    (define temporary (generate-temporary name))
    (hash-set! local-env name temporary))

  (for ([(name def) (in-hash (module&-static-defs module))])
    (hash-set!
      local-static-env
      name
      (match def
        [(varargs-definition& _ _ _ cons-sym empty-sym)
         (varargs-bindings
           (hash-ref local-env cons-sym)
           (hash-ref local-env empty-sym))])))

  (define function-defs
    (let ()
      (define immutable-local-env (hash-copy/immutable local-env))
      (define immutable-local-pattern-env (hash-copy/immutable local-pattern-env))
      (define immutable-local-static-env (hash-copy/immutable local-static-env))
      (for/list ([name (in-list sorted-def-names)])
        (match (hash-ref (module&-definitions module) name)
          [(definition& _ args (block& defs body))
           (define temporaries (generate-temporaries args))
           (define (add-name stx)
             (syntax-property stx 'inferred-name name))
           #`(define #,(hash-ref local-env name)
               (#%expression
                 #,(add-name
                     #`(lambda (#,@temporaries)
                         #,(racketize-block
                             (environment
                               immutable-local-pattern-env
                               (for/fold ([env immutable-local-env])
                                         ([a (in-list args)] [t (in-list temporaries)])
                                 (hash-set env a t))
                               immutable-local-static-env
                               variant-val-variant-name-id
                               variant-val-field-ref-id)
                             defs
                             body)))))]))))

  (define racket-mod-name (mod-name->racket-mod-name (module&-name module)))
  (define racket-module
    #`(module #,racket-mod-name racket/base
        (require
          (only-in #,ms-require-spec
            [make-variant-val #,make-variant-val-id]
            [variant-val-variant-name #,variant-val-variant-name-id]
            [variant-val-field-ref #,variant-val-field-ref-id])
          #,@module-import-forms
          #,@static-import-forms)

        #,@variant-defs
        #,@function-defs

        (provide
          (rename-out
            #,@(for/list ([export (in-list (exports&-values (module&-exports module)))])
                 (match-define (export& in-name out-name) export)
                 `[,(hash-ref local-env in-name) ,out-name])))))
  racket-module)

(define (racketize-block env defs body)
  (match defs
    [(list)
     (racketize-expr env body)]
    [(cons (match-def& pattern type expr) defs)
     (define vars (pattern-variables pattern))
     (define body-vars (generate-temporaries vars))
     (define body-env
       (for/fold ([env env]) ([var (in-list vars)] [id (in-list body-vars)])
         (environment-set/value env var id)))
     (define temp-env
       (for/hash ([var (in-list vars)] [id (in-list body-vars)])
         (values var id)))
     (define val-id (generate-temporary 'val))
     #`(let ([#,val-id #,(racketize-expr env expr)])
         #,(racketize-pattern-match
             pattern (environment-patterns env) temp-env val-id
             #'(error 'match)
             (racketize-block body-env defs body)
             #:variant-name-id (environment-variant-name-id env)
             #:variant-field-ref-id (environment-variant-field-ref-id env)))]))

;; env is hash table to expressions which evaluate to the value
(define (racketize-expr env expr)
  (match expr
    [(byte& v)
     #`#,v]
    [(bytes& v)
     #`#,v]
    [(boolean& v)
     #`#,v]
    [(variable& v)
     (environment-ref/value env v (lambda () (error 'racketize-expr "Unbound variables ~a" v)))]
    [(app& op args)
     #`(#,(racketize-expr env op)
        #,@(for/list ([v (in-list args)])
             (racketize-expr env v)))]
    [(varargs-app& op args)
     #`(#,(racketize-expr env op)
        (vector
          #,@(for/list ([arg (in-list args)])
               (racketize-expr env arg))))]
    [(varargs2-app& op args)
     (match-define (varargs-bindings cons-id empty-id)
       (environment-ref/static
         env op (lambda () (error 'racketize-expr "Unbound static variable ~a" op))))
     (for/fold ([acc #`(#,empty-id)])
               ([arg (in-list (reverse args))])
       #`(#,cons-id #,(racketize-expr env arg) #,acc))]

    [(if& cond true false)
     #`(if #,(racketize-expr env cond)
           #,(racketize-expr env true)
           #,(racketize-expr env false))]
    [(cond& clauses (block& final-defs final-body))
     #`(cond
         #,@(for/list ([clause (in-list clauses)])
              (match clause
                [(cond-clause& test (block& defs body))
                 #`[#,(racketize-expr env test)
                    #,(racketize-block env defs body)]]))
         [else
          #,(racketize-block env final-defs final-body)])]
    [(begin& first-expr exprs)
     #`(begin #,@(map (λ (e) (racketize-expr env e)) (cons first-expr exprs)))]
    [(ann& _ expr)
     (racketize-expr env expr)]
    [(let& name expr (block& defs body))
     (define compiled-expr (racketize-expr env expr))
     (cond
       [(identifier? compiled-expr)
        (racketize-block (environment-set/value env name compiled-expr) defs body)]
       [else
        (define temp (generate-temporary name))
        #`(let ([#,temp #,compiled-expr])
            #,(racketize-block (environment-set/value env name temp) defs body))])]
    [(lambda& (list (list arg-names _) ...) _ (block& defs body))
     (define ids (generate-temporaries arg-names))
     (define new-env
       (for/fold ([env env]) ([name (in-list arg-names)] [id (in-list ids)])
         (environment-set/value env name id)))

     #`(lambda (#,@ids) #,(racketize-block new-env defs body))]
    [(case& expr clauses)
     (define val-id (generate-temporary 'val))
     (define form
       (for/fold ([form #'(error 'end-of-case)]) ([clause (in-list (reverse clauses))])
         (match-define (case-clause& pattern (block& defs expr)) clause)
         (define vars (pattern-variables pattern))
         (define body-vars (generate-temporaries vars))
         (define body-env
           (for/fold ([env env]) ([var (in-list vars)] [id (in-list body-vars)])
             (environment-set/value env var id)))
         (define temp-env
           (for/hash ([var (in-list vars)] [id (in-list body-vars)])
             (values var id)))
         (define body (racketize-block body-env defs expr))
         (define fail-id (generate-temporary 'fail))
         #`(let ([#,fail-id (lambda () #,form)])
             #,(racketize-pattern-match
                 pattern (environment-patterns env) temp-env val-id
                 #`(#,fail-id)
                 body
                 #:variant-name-id (environment-variant-name-id env)
                 #:variant-field-ref-id (environment-variant-field-ref-id env)))))

     #`(let ([#,val-id #,(racketize-expr env expr)]) #,form)]))

(define (pattern-variables p)
  (define (recur p acc)
    (match p
      [(bytes-pattern& bytes) acc]
      [(byte-pattern& byte) acc]
      [(variable-pattern& var)
       (cons var acc)]
      [(ignore-pattern&)
       acc]
      [(abstraction-pattern& pattern-binding pats)
       (for/fold ([acc acc]) ([pat (in-list pats)])
         (recur pat acc))]))
  (recur p empty))

(define (mod-name->racket-mod-name mod-name)
  (match mod-name
    [(module-name& parts)
     (string->symbol
       (apply string-append
         (add-between
           (map symbol->string parts)
           "_")))]))
