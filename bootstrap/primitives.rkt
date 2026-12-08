#lang racket/base

(require
  "parser-structs.rkt"
  "type-structs.rkt"
  "signature-structs.rkt"
  racket/match
  racket/hash
  racket/list
  racket/syntax
  (for-syntax
    racket/base
    syntax/stx
    syntax/parse
    syntax/parse/experimental/template))

(provide
  make-prim-module-syntax
  primitive-module-signature)

(begin-for-syntax

  (define-syntax-class prim-ty
    #:attributes (ty)
    (pattern (~datum Byte)
      #:with ty #'(int-ty))
    (pattern (~datum Int)
      #:with ty #'(int-ty))
    (pattern (~datum S8)
      #:with ty #'(s8-ty))
    (pattern (~datum U8)
      #:with ty #'(u8-ty))
    (pattern (~datum S16)
      #:with ty #'(s16-ty))
    (pattern (~datum U16)
      #:with ty #'(u16-ty))
    (pattern (~datum S32)
      #:with ty #'(s32-ty))
    (pattern (~datum U32)
      #:with ty #'(u32-ty))
    (pattern (~datum U64)
      #:with ty #'(u64-ty))
    (pattern (~datum S64)
      #:with ty #'(int-ty))
    (pattern (~datum Bytes)
      #:with ty #'(bytes-ty))
    (pattern (~datum Boolean)
      #:with ty #'(boolean-ty))
    (pattern (~datum InputPort)
      #:with ty #'(input-port-ty))
    (pattern (~datum OutputPort)
      #:with ty #'(output-port-ty))

    (pattern ((~datum Box) v:id)
      #:with ty #'(box-ty (type-var-ty 'v)))
    (pattern ((~datum Array) v:id)
      #:with ty #'(array-ty (type-var-ty 'v)))
    (pattern ((~datum type-var) v:id)
      #:with ty #'(type-var-ty 'v))

    ;; These should not be used for arg types
    (pattern (~datum Void)
      #:with ty #'(void-ty)))



  (define-syntax-class primitive-clause
    #:attributes (name impl ty)
    (pattern ((name:id (args:id (~datum :) types:prim-ty) ...)
              (~datum :) result-type:prim-ty body:expr ...+)
      #:with impl #'(lambda (_exit-id _err-id) #'(lambda (args ...) body ...))

      #:with ty #'(fun-ty empty (list types.ty ...) result-type.ty))
    (pattern ((type-vars:id ...)
              (name:id (args:id (~datum :) types:prim-ty) ...)
              (~datum :) result-type:prim-ty body:expr ...+)
      #:with impl #'(lambda (_exit-id _err-id) #'(lambda (args ...) body ...))
      #:with ty #'(fun-ty (list 'type-vars ...) (list types.ty ...) result-type.ty))
    (pattern ((type-vars:id ...)
              (name:id (args:id (~datum :) types:prim-ty) ...)
              (~datum :) result-type:prim-ty #:error message:expr)
      #:with impl
        #'(lambda (exit-id err-id)
            #`(lambda (args ...)
                ((#,exit-id)
                 (#,err-id (bytes->string/utf-8 message) (current-continuation-marks)))))
      #:with ty #'(fun-ty (list 'type-vars ...) (list types.ty ...) result-type.ty))))

(define prim-types
  (hash
    'S8 (prim-signature (s8-ty))
    'U8 (prim-signature (u8-ty))
    'S16 (prim-signature (s16-ty))
    'U16 (prim-signature (u16-ty))
    'S32 (prim-signature (s32-ty))
    'U32 (prim-signature (u32-ty))
    'S64 (prim-signature (int-ty))
    'U64 (prim-signature (u64-ty))
    'Byte (prim-signature (int-ty))
    'Int (prim-signature (int-ty))
    'Bytes (prim-signature (bytes-ty))
    'Boolean (prim-signature (boolean-ty))
    'InputPort (prim-signature (input-port-ty))
    'OutputPort (prim-signature (output-port-ty))
    'Void (prim-signature (void-ty))
    'Box (prim-signature (box-ty-constructor))
    'Array (prim-signature (array-ty-constructor))))


(define-syntax define-primitives
  (syntax-parser
    [(_ (supported:id module-sig:id)
        clauses:primitive-clause ...)
     (template
       (begin
         (define supported
           (hash
             (?@ 'clauses.name clauses.impl)
             ...))
         (define module-sig
           (module-signature (module-name& '(prim))
              (hash (?@ 'clauses.name clauses.ty) ...)
              prim-types
              (hash)
              (hash)))))]))

(define-primitives
  (supported-primitives primitive-module-signature)

  [(or [x : Boolean] [y : Boolean]) : Boolean (or x y)]
  [(and [x : Boolean] [y : Boolean]) : Boolean (and x y)]
  [(not [x : Boolean]) : Boolean (not x)]


  [(s8 [v : S64]) : S8
   (if (<= #x-80 v #x7F) v (error 's8))]
  [(s8->s64 [v : S8]) : S64 v]

  [(u8 [v : S64]) : U8
   (if (<= 0 v #xFF) v (error 'u8))]
  [(u8->s64 [v : U8]) : S64 v]

  [(s16 [v : S64]) : S16
   (if (<= #x-8000 v #x7FFF) v (error 's16 "Value ~s is outside valid range" v))]
  [(u16 [v : S64]) : U16
   (if (<= 0 v #xFFFF) v (error 'u16 "Value ~s is outside valid range" v))]


  [(s32 [v : S64]) : S32
   (if (<= #x-80000000 v #x7FFFFFFF) v (error 's32 "Value ~s is outside valid range" v))]
  [(u32 [v : S64]) : U32
   (if (<= 0 v #xFFFFFFFF) v (error 'u32 "Value ~s is outside valid range" v))]
  [(u64 [v : S64]) : U64
   (if (<= 0 v) v (error 'u64 "Value ~s is outside valid range" v))]
  [(s32->s64 [v : S32]) : S64 v]
  [(u32->s64 [v : U32]) : S64 v]
  [(u64->s64 [v : U64]) : S64
   (if (<= v #x7FFFFFFFFFFFFFFF) v (error 'u64->s64 "Value ~s is outside valid range" v))]


  [(u16/le-byte0 [v : U16]) : U8
   (bitwise-and v #xFF)]
  [(u16/le-byte1 [v : U16]) : U8
   (bitwise-and (arithmetic-shift v #x-8) #xFF)]

  [(s16/le-byte0 [v : S16]) : U8
   (bitwise-and v #xFF)]
  [(s16/le-byte1 [v : S16]) : U8
   (bitwise-and (arithmetic-shift v #x-8) #xFF)]

  [(u32/le-byte0 [v : U32]) : U8
   (bitwise-and v #xFF)]
  [(u32/le-byte1 [v : U32]) : U8
   (bitwise-and (arithmetic-shift v #x-8) #xFF)]
  [(u32/le-byte2 [v : U32]) : U8
   (bitwise-and (arithmetic-shift v #x-10) #xFF)]
  [(u32/le-byte3 [v : U32]) : U8
   (bitwise-and (arithmetic-shift v #x-18) #xFF)]

  [(s32/le-byte0 [v : S32]) : U8
   (bitwise-and v #xFF)]
  [(s32/le-byte1 [v : S32]) : U8
   (bitwise-and (arithmetic-shift v #x-8) #xFF)]
  [(s32/le-byte2 [v : S32]) : U8
   (bitwise-and (arithmetic-shift v #x-10) #xFF)]
  [(s32/le-byte3 [v : S32]) : U8
   (bitwise-and (arithmetic-shift v #x-18) #xFF)]



  ;; TODO handle overflow/underflow
  [(+ [x : Byte] (y : Byte)) : Byte (+ x y)]
  [(- [x : Byte] (y : Byte)) : Byte (- x y)]
  [(* [x : Byte] (y : Byte)) : Byte (* x y)]
  [(quotient [x : Byte] (y : Byte)) : Byte (quotient x y)]
  [(remainder [x : Byte] (y : Byte)) : Byte (remainder x y)]
  [(bitwise-and [x : Byte] (y : Byte)) : Byte (bitwise-and x y)]
  [(bitwise-ior [x : Byte] (y : Byte)) : Byte (bitwise-ior x y)]
  [(logical-shift-left [x : Byte] (y : Byte)) : Byte (arithmetic-shift x y)]
  ;; TODO (make this not arithmetic shift)
  [(logical-shift-right [x : Byte] (y : Byte)) : Byte (arithmetic-shift x (- y))]

  [(= [x : Byte] (y : Byte)) : Boolean (= x y)]
  [(<= [x : Byte] (y : Byte)) : Boolean (<= x y)]
  [(>= [x : Byte] (y : Byte)) : Boolean (>= x y)]
  [(< [x : Byte] (y : Byte)) : Boolean (< x y)]
  [(> [x : Byte] (y : Byte)) : Boolean (> x y)]

  [(void) : Void (void)]

  [(a) (panic [bytes : Bytes]) : (type-var a) #:error bytes]

  [(make-bytes [size : Byte]) : Bytes (make-bytes size)]
  [(bytes-ref [b : Bytes] [index : Byte]) : U8 (bytes-ref b index)]
  [(bytes-set! [b : Bytes] [index : Byte] [v : U8]) : Void (bytes-set! b index v)]
  [(bytes-length [b : Bytes]) : Byte (bytes-length b)]


  [(a) (make-array [size : Byte] [v : (type-var a)]) : (Array a) (make-vector size v)]
  [(a) (array-ref [arr : (Array a)] [index : Byte]) : (type-var a) (vector-ref arr index)]
  [(a) (array-set! [arr : (Array a)] [index : Byte] [v : (type-var a)]) : Void (vector-set! arr index v)]
  [(a) (array-length [arr : (Array a)]) : Byte (vector-length arr)]

  [(open-input-file [name : Bytes]) : InputPort
   (open-input-file (bytes->path (subbytes name 0 (sub1 (bytes-length name)))))]
  [(open-output-file [name : Bytes]) : OutputPort
   (open-output-file (bytes->path (subbytes name 0 (sub1 (bytes-length name)))))]
  [(close-input-port [port : InputPort]) : Void
   (close-input-port port)]
  [(close-output-port [port : OutputPort]) : Void
   (close-output-port port)]
  [(prim-delete-file [name : Bytes]) : Void
   (delete-file (bytes->path (subbytes name 0 (sub1 (bytes-length name)))))]
  [(prim-make-directory [name : Bytes]) : Void
   (make-directory (bytes->path (subbytes name 0 (sub1 (bytes-length name)))))]
  [(set-file-or-directory-permissions [name : Bytes] [permissions : Int]) : Void
   (file-or-directory-permissions (bytes->path (subbytes name 0 (sub1 (bytes-length name))))
                                  permissions)]

  [(write-bytes [b : Bytes] [p : OutputPort] [start-pos : Byte] [end-pos : Byte]) : Byte
   (write-bytes b p start-pos end-pos)]

  [(read-bytes [b : Bytes] [p : InputPort] [start-pos : Byte] [end-pos : Byte]) : Byte
   (define amount-read (read-bytes! b p start-pos end-pos))
   (if (eof-object? amount-read) 0 amount-read)]

  [(a) (box [v : (type-var a)]) : (Box a) (box v)]
  [(a) (unbox [b : (Box a)]) : (type-var a) (unbox b)]
  [(a) (set-box! [b : (Box a)] [v : (type-var a)]) : Void (set-box! b v)]

  [(current-system-abi-int) : Int
   (case (system-type 'os)
     [(macosx) 1]
     [(unix) 2])])

(define (make-prim-module-syntax machine-structs-require-spec)
  (define exit-id (generate-temporary 'exit-parameter))
  (define err-id (generate-temporary 'error-sentinal))
  (define prim-entries
    (for/list ([prim-name (in-list (sort (hash-keys supported-primitives) symbol<?))])
      (list prim-name
            (generate-temporary prim-name)
            ((hash-ref supported-primitives prim-name) exit-id err-id))))
  #`(module prim racket/base
      (require
        (only-in #,machine-structs-require-spec
          [exit-parameter #,exit-id]
          [error-sentinal #,err-id]))
      (provide
        (rename-out
          #,@(for/list ([entry (in-list prim-entries)])
               #`[#,(cadr entry) #,(car entry)])))
      #,@(for/list ([entry (in-list prim-entries)])
           #`(define #,(cadr entry) #,(caddr entry)))))
