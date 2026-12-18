export const EXAMPLES = [
  {
    id: 'hello',
    name: 'Hello World',
    defaultStdin: '',
    source: `#:module (hello)
#:import {
  (io)
  (prim)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line #"Hello from Yaspl in WebAssembly!" stdout)
    0))
`,
  },
  {
    id: 'math-demo',
    name: 'Factorial & Fibonacci',
    defaultStdin: '',
    source: `#:module (math-demo)
#:import {
  (bytes)
  (io)
  (list)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (factorial [n : Int]) : Int
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

(define (fib [n : Int]) : Int
  (if (<= n 1)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (begin
    (write-line (bytes-append (varargs list #"10! = " (integer->decimal-bytes (factorial 10)))) stdout)
    (write-line (bytes-append (varargs list #"fib(15) = " (integer->decimal-bytes (fib 15)))) stdout)
    0))
`,
  },
  {
    id: 'echo',
    name: 'Stdin Line Counter & Echo',
    defaultStdin: 'Hello, Yaspl WASI!\nLine 2\n',
    source: `#:module (echo)
#:import {
  (bytes)
  (io)
  (list)
  (numbers)
  (prim)
}
(export
  (#:values main))
(types)

(define (count-newlines [b : Bytes] [i : Int] [len : Int] [acc : Int]) : Int
  (if (>= i len)
      acc
      (count-newlines b (+ i 1) len (+ acc (if (= (u8->s64 (bytes-ref b i)) 10) 1 0)))))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define input (read-all-bytes stdin))
  (match-define segments (+ 1 (count-newlines input 0 (bytes-length input) 0)))
  (begin
    (write-line
      (bytes-append
        (varargs list
          #"Read "
          (integer->decimal-bytes (bytes-length input))
          #" bytes across "
          (integer->decimal-bytes segments)
          #" segments:"))
      stdout)
    (write-all-bytes input stdout)
    0))
`,
  },
  {
    id: 'word-freq',
    name: 'Word Frequency (Dict & Set)',
    defaultStdin: 'yaspl wasm yaspl stdlib dict set yaspl',
    source: `#:module (word-freq)
#:import {
  (bytes)
  (data lifted-primitives)
  (dict)
  (io)
  (list)
  (maybe)
  (numbers)
  (prim)
  (set)
  (tuples)
}
(export
  (#:values main))
(types)

(define (add-word [w : Bytes] [counts : (Dict Bytes LiftedInt)]) : (Dict Bytes LiftedInt)
  (if (= (bytes-length w) 0)
      counts
      (case (dict-ref counts w)
        [(nothing) (dict-set counts w (lifted-int 1))]
        [(just (lifted-int n)) (dict-set counts w (lifted-int (+ n 1)))])))

(define (format-entry [k : Bytes] [v : LiftedInt] [acc : (List Bytes)]) : (List Bytes)
  (case v
    [(lifted-int n)
     (cons (bytes-append (varargs list k #": " (integer->decimal-bytes n))) acc)]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define words (bytes-split (read-all-bytes stdin) #" "))
  (match-define counts
    (foldl add-word words (ann (Dict Bytes LiftedInt) (make-dict bytes-cmp))))
  (match-define unique-words
    (foldl
      (lambda ([w : Bytes] [s : (Set Bytes)])
        (if (= (bytes-length w) 0) s (set-add s w)))
      words
      (ann (Set Bytes) (make-set bytes-cmp))))
  (begin
    (write-line
      (bytes-append (varargs list #"Unique words: " (integer->decimal-bytes (set-count unique-words))))
      stdout)
    (for-each
      (lambda ([line : Bytes]) (write-line line stdout))
      (reverse
        (dict-fold counts format-entry (ann (List Bytes) (empty)))))
    0))
`,
  },
  {
    id: 'regexp-demo',
    name: 'Regexp Matcher',
    defaultStdin: 'yaspl2\nyaspl99\nyaspl\nabc',
    source: `#:module (regexp-demo)
#:import {
  (bytes)
  (io)
  (list)
  (prim)
  (regexp)
}
(export
  (#:values main))
(types)

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define pat (varargs seq-regexp* (const-regexp #"yaspl") (rep+-regexp (digit-regexp))))
  (match-define lines (bytes-split (read-all-bytes stdin) #"\\n"))
  (begin
    (for-each
      (lambda ([line : Bytes])
        (if (= (bytes-length line) 0)
            (void)
            (write-line
              (bytes-append
                (varargs list
                  line
                  (if (regexp-match? pat line) #" -> match" #" -> no match")))
              stdout)))
      lines)
    0))
`,
  },
  {
    id: 'expr-eval',
    name: 'ADT Evaluator & Pretty Printer',
    defaultStdin: '',
    source: `#:module (expr-eval)
#:import {
  (bytes)
  (io)
  (join-list)
  (list)
  (maybe)
  (numbers)
  (pretty-printer)
  (prim)
}
(export
  (#:values main))
(types
  (define-type Expr
    (lit [val : Int])
    (add [left : Expr] [right : Expr])
    (mul [left : Expr] [right : Expr])))

(define (eval [e : Expr]) : Int
  (case e
    [(lit v) v]
    [(add l r) (+ (eval l) (eval r))]
    [(mul l r) (* (eval l) (eval r))]))

(define (expr->doc [e : Expr]) : Doc
  (case e
    [(lit v) (doc-text (integer->decimal-bytes v))]
    [(add l r)
     (doc-append
       (doc-text #"(+ ")
       (doc-append
         (expr->doc l)
         (doc-append (doc-text #" ") (doc-append (expr->doc r) (doc-text #")")))))]
    [(mul l r)
     (doc-append
       (doc-text #"(* ")
       (doc-append
         (expr->doc l)
         (doc-append (doc-text #" ") (doc-append (expr->doc r) (doc-text #")")))))]))

(define (main [args : Bytes] [stdin : InputPort] [stdout : OutputPort] [stderr : OutputPort]) : Int
  (match-define expr (add (lit 6) (mul (lit 7) (lit 5))))
  (match-define expr-str
    (case (pretty-print (expr->doc expr))
      [(nothing) #"(expr)"]
      [(just jl) (bytes-append (jl->list jl))]))
  (begin
    (write-line
      (bytes-append
        (varargs list expr-str #" = " (integer->decimal-bytes (eval expr))))
      stdout)
    0))
`,
  },
];
