#lang racket/base

(provide (struct-out entry)
         entries-in
         files-under)

(require racket/list
         racket/path
         racket/string)

(struct entry (path name folder?) #:transparent)

(define (hidden? name)
  (regexp-match? #rx"^[.]|^compiled$|~$|[.]bak$|^#.*#$" name))

(define (entries-in folder #:hidden? show-hidden?)
  (define entries
    (for*/list ([path (in-list (with-handlers ([exn:fail:filesystem? (λ (_) '())])
                                 (directory-list folder #:build? #t)))]
                [name (in-value (path->string (file-name-from-path path)))]
                #:when (or show-hidden? (not (hidden? name))))
      (entry path name (directory-exists? path))))
  (define-values (folders files) (partition entry-folder? (sort entries string-ci<? #:key entry-name)))
  (append folders files))

(define (files-under root #:hidden? show-hidden? #:most most)
  (let visit ([waiting (list root)] [found '()] [room most])
    (cond
      [(or (null? waiting) (<= room 0)) (take-at-most (append* (reverse found)) most)]
      [else
       (define-values (folders files)
         (partition entry-folder? (entries-in (first waiting) #:hidden? show-hidden?)))
       (visit (append (rest waiting) (filter-not link-exists? (map entry-path folders)))
              (cons (for/list ([file (in-list files)])
                      (struct-copy entry file [name (relative-name root (entry-path file))]))
                    found)
              (- room (length files)))])))

(define (relative-name root path)
  (string-join (map path->string (explode-path (find-relative-path root path))) "/"))

(define (take-at-most items most)
  (if (> (length items) most) (take items most) items))

(module+ test
  (require racket/file
           rackunit)

  (define root (make-temporary-directory "sauron~a"))
  (define (put name)
    (define path (build-path root name))
    (make-directory* (path-only path))
    (display-to-file "" path))
  (for-each put '("b.rkt" "A.rkt" "lib/one.rkt" "lib/deep/two.rkt" ".git/index" "compiled/b_rkt.zo" "b.rkt~" "專案/頁.txt"))
  (define (names entries) (map entry-name entries))

  (test-case "folders come first, names are sorted whatever their case"
    (check-equal? (names (entries-in root #:hidden? #f)) '("lib" "專案" "A.rkt" "b.rkt"))
    (check-equal? (names (entries-in root #:hidden? #t)) '(".git" "compiled" "lib" "專案" "A.rkt" "b.rkt" "b.rkt~"))
    (check-equal? (entries-in (build-path root "gone") #:hidden? #f) '()))

  (test-case "files are found in every folder, without following links"
    (make-file-or-directory-link root (build-path root "lib" "loop"))
    (check-equal? (names (files-under root #:hidden? #f #:most 100))
                  '("A.rkt" "b.rkt" "lib/one.rkt" "專案/頁.txt" "lib/deep/two.rkt"))
    (check-equal? (length (files-under root #:hidden? #f #:most 3)) 3))

  (delete-directory/files root))
