#lang racket/base
(provide (struct-out symbol)
         typed-symbol-name
         symbols-for)
(require racket/list
         racket/string
         "../meta.rkt")

(struct symbol (name text) #:transparent)

(define symbols
  (for/list ([(name text) (in-hash latex-complete)]
             #:unless (string=? name "\\"))
    (symbol name text)))

(define (typed-symbol-name code-before-cursor)
  (define found (regexp-match #px"(?<!#)\\\\([^\\s()\\[\\]{}\",;'`\\\\]*)$" code-before-cursor))
  (and found (second found)))

(define (symbols-for typed)
  (define typed-ignoring-case (string-downcase typed))
  (define (closeness s)
    (define name (symbol-name s))
    (define name-ignoring-case (string-downcase name))
    (cond
      [(string=? name typed) 0]
      [(string-prefix? name typed) 1]
      [(string-prefix? name-ignoring-case typed-ignoring-case) 2]
      [(and (> (string-length typed) 1)
            (string-contains? name-ignoring-case typed-ignoring-case))
       3]
      [else #f]))
  (append*
    (for/list ([wanted (in-range 4)])
      (sort-by-name (filter (λ (s) (eqv? wanted (closeness s))) symbols)))))

(define (sort-by-name symbols)
  (define (rank s)
    (define name (symbol-name s))
    (list (if (hash-has-key? sauron-names name) 0 1)
          (if (char-alphabetic? (string-ref name 0)) 0 1)
          (string-length name)
          (if (string=? name (string-downcase name)) 0 1)))
  (define (before? a b)
    (define difference
      (for/first ([x (in-list (rank a))] [y (in-list (rank b))] #:unless (= x y))
        (- x y)))
    (if difference
        (negative? difference)
        (string<? (symbol-name a) (symbol-name b))))
  (sort symbols before?))

(module+ test
  (require rackunit)

  (check-equal? (typed-symbol-name "(define \\al") "al")
  (check-equal? (typed-symbol-name "(define \\") "")
  (check-equal? (typed-symbol-name "(a\\->") "->")
  (check-false (typed-symbol-name "(define al"))
  (check-false (typed-symbol-name "(\\al "))
  (check-false (typed-symbol-name "(list #\\a"))

  (test-case "every name can be typed and comes first once it is"
    (for ([s (in-list symbols)])
      (define name (symbol-name s))
      (check-equal? (typed-symbol-name (string-append "(f \\" name)) name)
      (check-equal? (first (symbols-for name)) s)))

  (define (first-symbols typed count)
    (map symbol-text (take (symbols-for typed) count)))
  (test-case "the case typed comes before the other case"
    (check-equal? (first-symbols "gam" 2) '("γ" "Γ"))
    (check-equal? (first-symbols "Gam" 2) '("Γ" "γ")))
  (test-case "a word inside the name is found too"
    (check-not-false (member (symbol "Rightarrow" "⇒") (symbols-for "arrow")))
    (check-not-false (member (symbol "varepsilon" "ε") (symbols-for "eps"))))

  (check-equal? (symbols-for "no-such-symbol") '())
  (check-equal? (length (symbols-for "")) (sub1 (hash-count latex-complete))))
