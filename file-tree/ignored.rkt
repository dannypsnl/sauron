#lang racket/base

(provide ignored-paths)

(require racket/set
         racket/string
         "../cmd/execute.rkt")

(define (ignored-paths root)
  (define listed
    (with-handlers ([exn:fail? (λ (_) #f)])
      (run '("git" "--no-optional-locks" "ls-files" "-z"
             "--others" "--ignored" "--exclude-standard" "--directory")
           root)))
  (if (and listed (result-succeeded? listed))
      (for/set ([name (in-list (string-split (get-output-string (result-output listed)) "\0"))])
        (build-path root (string-trim name "/" #:left? #f)))
      (set)))

(module+ test
  (require racket/file
           rackunit
           "../project/test-support.rkt")

  (test-case "files ignored by git are found, an ignored folder is found once"
    (call-with-template
     (λ (folder repository)
       (define (in-repository name) (build-path repository name))
       (display-to-file "/out/\n*.log\n" (in-repository ".gitignore"))
       (for ([name '("out/a.txt" "lib/b.log" "lib/c.rkt" "記錄.log")])
         (make-parent-directory* (in-repository name))
         (display-to-file "" (in-repository name)))
       (check-equal? (ignored-paths (string->path repository))
                     (set (in-repository "out") (in-repository "lib/b.log") (in-repository "記錄.log")))
       (check-equal? (ignored-paths (build-path repository "lib")) (set (in-repository "lib/b.log")))
       (check-equal? (ignored-paths folder) (set))))))
