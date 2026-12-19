#lang racket/base
(provide symbol-lists)
(require racket/list
         racket/runtime-path
         racket/string
         scribble/core
         scribble/html-properties
         scribble/manual
         "../symbol/table.rkt")

(define-runtime-path symbol-list.css "symbol-list.css")
(define columns (style "SauronSymbols" (list (css-addition symbol-list.css))))
(define glyph (style "SauronSymbol" (list (css-addition symbol-list.css))))

(define script-symbols (append (hash-values subscripts) (hash-values superscripts)))

(define (characters-after-mark table)
  (litchar (string-append* (sort (for/list ([name (in-hash-keys table)]) (substring name 1)) string<?))))

(define names-by-symbol
  (for/fold ([names (hash)]) ([(name symbol) (in-hash latex-complete)]
                              #:unless (member symbol script-symbols))
    (hash-update names symbol (λ (others) (cons name others)) '())))

(define (arrow? symbol)
  (define code (char->integer (string-ref symbol 0)))
  (or (<= #x2190 code #x21FF) (<= #x27F0 code #x27FF) (<= #x2900 code #x297F)))

(define (double-struck? symbol)
  (ormap (λ (name) (regexp-match? #rx"^b[A-Za-z0-9]$" name)) (hash-ref names-by-symbol symbol)))

(define members-from-tex
  (hash "Greek letters" "ςφϑϖϱ"
        "Logic" "∀∃⊤⊣⊬"
        "Sets" "∈∋∩∪⊊"
        "Relations" "≠≫≌≺≻≼≽∝∥∣⊏⊐⊑⊒⋖⋗"
        "Operators" "÷√∑∂∇⊓⊔⋈"))

(define (member-of? group symbol)
  (or (member symbol (hash-values (cdr group)))
      (string-contains? (hash-ref members-from-tex (car group) "") symbol)))

(define (group-of symbol)
  (or (and (arrow? symbol) "Arrows")
      (for/first ([group (in-list symbol-groups)] #:when (member-of? group symbol))
        (car group))
      (and (double-struck? symbol) "Double-struck letters and digits")
      "Others"))

(define (letter-name? name)
  (hash-has-key? (cdr (assoc "Greek letters" symbol-groups)) name))
(define (word? name)
  (regexp-match? #rx"^[A-Za-z]+$" name))

(define (full-names-first names)
  (define by-length (sort (sort names string<?) > #:key string-length))
  (define-values (letter-names others) (partition letter-name? by-length))
  (define-values (words notations) (partition word? others))
  (append letter-names words notations))

(define (symbol-item symbol)
  (define names (full-names-first (hash-ref names-by-symbol symbol)))
  (item (elem #:style glyph symbol)
        " "
        (add-between (for/list ([name (in-list names)]) (litchar (string-append "\\" name))) " ")))

(define (symbol-lists)
  (define symbols (group-by group-of (sort (hash-keys names-by-symbol) string<?)))
  (append
   (list (para (litchar "\\_") " before one of " (characters-after-mark subscripts)
               " gives a subscript, as in x₁, and " (litchar "\\^") " before one of "
               (characters-after-mark superscripts) " gives a superscript, as in x²."))
   (append*
    (for/list ([title (append (map car symbol-groups) '("Double-struck letters and digits" "Others"))])
      (define members (findf (λ (group) (equal? title (group-of (first group)))) symbols))
      (list (para (bold title))
            (apply itemlist #:style columns (map symbol-item members)))))))
