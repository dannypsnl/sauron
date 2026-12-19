#lang racket/base
(provide group-references
         (struct-out file-group)
         (struct-out reference))
(require racket/list
         racket/match
         racket/path
         racket/string
         "../collect/record.rkt"
         "lines.rkt")

(struct file-group (name references) #:transparent)
(struct reference (path start end line column text) #:transparent)

(define (group-references found #:project [project #f] #:first-file [first-file #f])
  (define groups
    (for/list ([file (in-list found)])
      (file-group (name-in-project (file-references-path file) project)
                  (references-in file))))
  (define (rank group)
    (cond
      [(equal? first-file (reference-path (first (file-group-references group)))) 0]
      [(relative-path? (file-group-name group)) 1]
      [else 2]))
  (sort (sort groups string<? #:key file-group-name) < #:key rank))

(define (references-in file)
  (match-define (file-references path text spans) file)
  (define starts (line-starts text))
  (for/list ([span (in-list (sort spans < #:key first))])
    (match-define (list start end) span)
    (define line (line-at starts start))
    (reference path start end line (- start (vector-ref starts line))
               (one-line (line-text text starts line)))))

(define (one-line text)
  (string-replace (string-trim text) "\t" " "))

(define (name-in-project path project)
  (define relative
    (and project (find-relative-path (simplify-path (path->complete-path project)) path)))
  (path->string
   (if (and relative (relative-path? relative) (not (eq? 'up (first (explode-path relative)))))
       relative
       path)))

(module+ test
  (require rackunit)

  (define (spans-of name text)
    (for/list ([span (in-list (regexp-match-positions* name text))])
      (list (car span) (cdr span))))
  (define (found path text)
    (file-references (build-path path) text (reverse (spans-of "f" text))))

  (test-case "each line and line number comes from the file of the reference"
    (define groups
      (group-references (list (found "/p/b.rkt" "\n\n\t(f\t1)\n")
                              (found "/p/a.rkt" ";; 中文\n(g (f)\n   (f 1))"))))
    (check-equal? (for*/list ([group groups] [r (file-group-references group)])
                    (list (file-group-name group)
                          (reference-line r) (reference-column r) (reference-text r)))
                  '(("/p/a.rkt" 1 4 "(g (f)")
                    ("/p/a.rkt" 2 4 "(f 1))")
                    ("/p/b.rkt" 2 2 "(f 1)"))))

  (define (names project [first-file #f])
    (map file-group-name
         (group-references (for/list ([path '("/p/z.rkt" "/p/sub/a.rkt" "/q/a.rkt" "/p/b.rkt")])
                             (found path "(f)"))
                           #:project project
                           #:first-file first-file)))

  (test-case "files in the project are named relative to it, a project is a path or a string"
    (for ([project (list "/p" "/p/" (string->path "/p"))])
      (check-equal? (names project) '("b.rkt" "sub/a.rkt" "z.rkt" "/q/a.rkt")))
    (check-equal? (names #f) '("/p/b.rkt" "/p/sub/a.rkt" "/p/z.rkt" "/q/a.rkt")))

  (test-case "the file with the definition comes first"
    (check-equal? (first (names "/p" (string->path "/p/z.rkt"))) "z.rkt")))
