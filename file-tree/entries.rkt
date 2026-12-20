#lang racket/base

(provide (struct-out entry)
         (struct-out draft)
         entries-in
         files-under)

(require racket/list
         racket/path
         racket/set
         racket/string)

(struct entry (path name folder? ignored?) #:transparent)
(struct draft entry ())

(define never-shown '(".git" ".hg" ".svn" ".DS_Store"))

(define (entries-in folder ignored #:all-ignored? [all-ignored? #f])
  (define entries
    (for*/list ([path (in-list (with-handlers ([exn:fail:filesystem? (λ (_) '())])
                                 (directory-list folder #:build? #t)))]
                [name (in-value (path->string (file-name-from-path path)))]
                #:unless (member name never-shown))
      (entry path name (directory-exists? path)
             (or all-ignored? (string=? name "compiled") (set-member? ignored path)))))
  (define-values (folders files) (partition entry-folder? (sort entries string-ci<? #:key entry-name)))
  (append folders files))

(define (files-under root ignored #:most most)
  (let visit ([waiting (list root)] [found '()] [room most])
    (cond
      [(or (null? waiting) (<= room 0)) (take-at-most (append* (reverse found)) most)]
      [else
       (define-values (folders files)
         (partition entry-folder? (filter-not entry-ignored? (entries-in (first waiting) ignored))))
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
  (for-each put '("b.rkt" "A.rkt" "lib/one.rkt" "lib/deep/two.rkt" ".git/index" "compiled/b_rkt.zo" "專案/頁.txt" ".log"))
  (define (names entries) (map entry-name entries))
  (define ignored (set (build-path root ".log")))

  (test-case "folders come first, names are sorted whatever their case"
    (check-equal? (names (entries-in root ignored)) '("compiled" "lib" "專案" ".log" "A.rkt" "b.rkt"))
    (check-equal? (entries-in (build-path root "gone") ignored) '()))

  (test-case "compiled code, files ignored by git and everything in an ignored folder are marked"
    (check-equal? (names (filter entry-ignored? (entries-in root ignored))) '("compiled" ".log"))
    (check-true (entry-ignored? (first (entries-in (build-path root "lib") ignored #:all-ignored? #t)))))

  (test-case "files that are not ignored are found in every folder, without following links"
    (make-file-or-directory-link root (build-path root "lib" "loop"))
    (check-equal? (names (files-under root ignored #:most 100))
                  '("A.rkt" "b.rkt" "lib/one.rkt" "專案/頁.txt" "lib/deep/two.rkt"))
    (check-equal? (length (files-under root ignored #:most 3)) 3))

  (delete-directory/files root))
