#lang racket/base
(provide abbreviate-home
         expand-home)
(require racket/string)

(define home (path->string (path->directory-path (find-system-path 'home-dir))))

(define (abbreviate-home path)
  (define folder (path->string (path->directory-path path)))
  (define shown
    (if (string-prefix? folder home)
        (string-append "~/" (substring folder (string-length home)))
        folder))
  (if (member shown '("/" "~/"))
      (substring shown 0 1)
      (string-trim shown "/" #:left? #f)))

(define (expand-home text)
  (cond
    [(string=? text "~") home]
    [(string-prefix? text "~/") (string-append home (substring text 2))]
    [else text]))

(module+ test
  (require rackunit)

  (for ([shown '("~" "~/repo" "~/two words/專案" "/elsewhere/app")])
    (check-equal? (abbreviate-home (expand-home shown)) shown))
  (check-equal? (abbreviate-home (string-append home "app/")) "~/app")
  (check-equal? (abbreviate-home "/") "/")
  (check-equal? (expand-home "~other/app") "~other/app"))
