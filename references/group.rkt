#lang racket/base
(provide group-references
         place-in
         (struct-out file-group)
         (struct-out reference))
(require racket/list
         racket/match
         racket/path
         racket/string
         "../collect/record.rkt"
         "lines.rkt"
         "relocate.rkt")

(struct file-group (name references) #:transparent)
(struct reference (path analyzed start end line text column found?) #:transparent)

(define (group-references found
                          #:current-text current-text
                          #:project [project #f]
                          #:first-file [first-file #f])
  (define groups
    (for*/list ([file (in-list found)]
                [current (in-value (current-text (file-references-path file)))]
                #:when current)
      (file-group (name-in-project (file-references-path file) project)
                  (references-in file current))))
  (define (rank group)
    (cond
      [(equal? first-file (reference-path (first (file-group-references group)))) 0]
      [(relative-path? (file-group-name group)) 1]
      [else 2]))
  (sort (sort groups string<? #:key file-group-name) < #:key rank))

(define (references-in file current)
  (match-define (file-references path analyzed spans) file)
  (define relocate (relocator analyzed current))
  (define analyzed-starts (line-starts analyzed))
  (define current-starts (line-starts current))
  (for/list ([span (in-list (sort spans < #:key first))])
    (match-define (list start end) span)
    (define-values (current-start _current-end found?) (relocate start end))
    (define-values (text starts position)
      (if found?
          (values current current-starts current-start)
          (values analyzed analyzed-starts start)))
    (define line (line-at starts position))
    (define whole-line (line-text text starts line))
    (define indentation (- (string-length whole-line) (string-length (string-trim whole-line #:right? #f))))
    (define column (- position (vector-ref starts line) indentation))
    (reference path analyzed start end line (one-line whole-line) column found?)))

(define (place-in r current)
  ((relocator (reference-analyzed r) current) (reference-start r) (reference-end r)))

(define most-shown-characters 500)
(define (one-line text)
  (define trimmed (string-trim text))
  (string-replace (substring trimmed 0 (min most-shown-characters (string-length trimmed)))
                  "\t" " "))

(define (name-in-project path project)
  (define relative
    (and project (find-relative-path (simplify-path (path->complete-path project)) path)))
  (path->string
   (if (and relative (relative-path? relative) (not (eq? 'up (first (explode-path relative)))))
       relative
       path)))

(module+ test
  (require rackunit)

  (define (found path text)
    (file-references (build-path path)
                     text
                     (for/list ([span (in-list (reverse (regexp-match-positions* "f" text)))])
                       (list (car span) (cdr span)))))
  (define (grouped files #:now [now (hash)] #:project [project #f] #:first-file [first-file #f])
    (group-references files
                      #:current-text
                      (λ (path)
                        (hash-ref now (path->string path)
                                  (λ () (for/first ([file files]
                                                    #:when (equal? path (file-references-path file)))
                                          (file-references-text file)))))
                      #:project project
                      #:first-file first-file))
  (define (rows groups)
    (for*/list ([group groups] [r (file-group-references group)])
      (list (file-group-name group) (reference-line r) (reference-text r) (reference-found? r))))

  (test-case "each line and line number comes from the file of the reference"
    (check-equal? (rows (grouped (list (found "/p/b.rkt" "\n\n\t(f\t1)\n")
                                       (found "/p/a.rkt" ";; 中文\n(g (f)\n   (f 1))"))))
                  '(("/p/a.rkt" 1 "(g (f)" #t)
                    ("/p/a.rkt" 2 "(f 1))" #t)
                    ("/p/b.rkt" 2 "(f 1)" #t))))

  (define changing (found "/p/a.rkt" "(f)\n(g)\n(f 1)"))

  (test-case "in a changed file, references move with their lines or are not found"
    (check-equal? (rows (grouped (list changing) #:now (hash "/p/a.rkt" "\n(h)\n(f  2)\n(g)\n(f 1)")))
                  '(("/p/a.rkt" 0 "(f)" #f)
                    ("/p/a.rkt" 4 "(f 1)" #t))))

  (test-case "a deleted file has no references"
    (check-equal? (rows (grouped (list changing (found "/p/b.rkt" "f")) #:now (hash "/p/a.rkt" #f)))
                  '(("/p/b.rkt" 0 "f" #t))))

  (test-case "each file is read once"
    (define reads '())
    (group-references (list changing)
                      #:current-text (λ (path) (set! reads (cons path reads)) "(f)"))
    (check-equal? (length reads) 1))

  (define (names project [first-file #f])
    (map file-group-name
         (grouped (for/list ([path '("/p/z.rkt" "/p/sub/a.rkt" "/q/a.rkt" "/p/b.rkt")])
                    (found path "(f)"))
                  #:project project
                  #:first-file first-file)))

  (test-case "files in the project are named relative to it, a project is a path or a string"
    (for ([project (list "/p" "/p/" (string->path "/p"))])
      (check-equal? (names project) '("b.rkt" "sub/a.rkt" "z.rkt" "/q/a.rkt")))
    (check-equal? (names #f) '("/p/b.rkt" "/p/sub/a.rkt" "/p/z.rkt" "/q/a.rkt")))

  (test-case "the file with the definition comes first"
    (check-equal? (first (names "/p" (string->path "/p/z.rkt"))) "z.rkt")))
