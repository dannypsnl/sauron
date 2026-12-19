#lang racket/base
(provide matching)
(require racket/string)

(define (matching typed items name-of detail-of)
  (define wanted (string-foldcase (string-trim typed)))
  (define (rank item)
    (define name (string-foldcase (name-of item)))
    (cond
      [(string-prefix? name wanted) 0]
      [(string-contains? name wanted) 1]
      [(string-contains? (string-foldcase (detail-of item)) wanted) 2]
      [else #f]))
  (sort (filter rank items) < #:key rank))

(module+ test
  (require rackunit)

  (define items '(("raco-mod" . "~/repo/raco-mod")
                  ("my-app" . "~/repo/my-app")
                  ("app" . "~/work/client/app")
                  ("App 測試" . "~/play/app")))
  (define (found typed) (map car (matching typed items car cdr)))

  (check-equal? (found "") '("raco-mod" "my-app" "app" "App 測試"))
  (check-equal? (found "ap") '("app" "App 測試" "my-app"))
  (check-equal? (found " AP ") '("app" "App 測試" "my-app"))
  (check-equal? (found "repo") '("raco-mod" "my-app"))
  (check-equal? (found "測") '("App 測試"))
  (check-equal? (found "nothing") '()))
