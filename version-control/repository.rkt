#lang racket

(provide read-repository
         (struct-out repository)
         (struct-out branch)
         (struct-out commit)
         most-commits)

(require sauron/cmd/execute
         sauron/version-control/parse-git)

(struct repository (root branch changes) #:transparent)
(struct branch (name detached? remote? destination upstream outgoing incoming) #:transparent)
(struct commit (hash subject origin) #:transparent)

(define most-commits 1000)

(define (git root . arguments)
  (run (list* "git" "--no-optional-locks" arguments) root))

(define (git-output root . arguments)
  (match-define (result succeeded? output error-output) (apply git root arguments))
  (unless succeeded?
    (define reason (string-trim (string-append (get-output-string error-output) (get-output-string output))))
    (raise-user-error (if (string=? reason "") "git failed and gave no reason" reason)))
  (get-output-string output))

(define (git-answer root . arguments)
  (define answered (apply git root arguments))
  (and (result-succeeded? answered)
       (string-trim (get-output-string (result-output answered)) "\n" #:left? #f)))

(define (read-repository directory)
  (define root (string-trim (git-output directory "rev-parse" "--show-toplevel") "\n" #:left? #f))
  (repository root
              (read-branch root)
              (parse-git-status (git-output root "status" "--porcelain" "--untracked-files=all" "-z"))))

(define (read-branch root)
  (define name (git-answer root "symbolic-ref" "--short" "--quiet" "HEAD"))
  (define destination (git-answer root "rev-parse" "--abbrev-ref" "@{push}"))
  (define upstream (git-answer root "rev-parse" "--abbrev-ref" "@{upstream}"))
  (branch (or name (git-answer root "rev-parse" "--short" "HEAD"))
          (not name)
          (not (string=? (git-output root "remote") ""))
          destination
          upstream
          (if destination
              (read-commits root "@{push}..HEAD")
              (read-commits root "HEAD" "--not" "--remotes"))
          (if upstream (read-commits root "HEAD..@{upstream}") '())))

(define (read-commits root . range)
  (define log
    (apply git-answer root "log" "-z" "--format=%h%x1f%s%x1f%an, %ar"
           (format "--max-count=~a" most-commits) range))
  (for/list ([entry (in-list (string-split (or log "") "\0"))])
    (apply commit (string-split entry "\u1f" #:trim? #f))))

(module+ test
  (require rackunit
           "test-repository.rkt")

  (define (read-current) (read-repository (current-directory)))
  (define (subjects commits) (map commit-subject commits))

  (test-case "a repository without commits"
    (call-with-repository
     (λ ()
       (git "config" "--global" "init.defaultBranch" "main")
       (git "checkout" "-b" "main")
       (display-to-file "" "a.txt")
       (match-define (repository _ current changes) (read-current))
       (check-equal? current (branch "main" #f #f #f #f '() '()))
       (check-equal? changes (list (change 'added 'none "a.txt" #f))))))

  (test-case "changes are named from the root, also when the project is a folder inside"
    (call-with-repository
     (λ ()
       (make-directory "inside")
       (display-to-file "" "inside/a.txt")
       (git "config" "status.branch" "true")
       (define from-inside (read-repository "inside"))
       (check-equal? (map change-filename (repository-changes from-inside)) '("inside/a.txt"))
       (check-true (file-exists? (build-path (repository-root from-inside) "inside/a.txt"))))))

  (test-case "outside of a repository git's reason is raised"
    (define folder (make-temporary-directory))
    (check-exn #rx"not a git repository" (λ () (read-repository folder)))
    (delete-directory folder))

  (test-case "outgoing and incoming commits"
    (call-with-clone #:ahead '("a" "b") #:behind '("c")
      (λ ()
        (git "fetch")
        (define current (repository-branch (read-current)))
        (check-equal? (branch-destination current) "origin/main")
        (check-equal? (subjects (branch-outgoing current)) '("add b" "add a"))
        (check-equal? (subjects (branch-incoming current)) '("add c"))
        (check-regexp-match #px"^sauron, .* ago$" (commit-origin (first (branch-incoming current)))))))

  (test-case "a branch that was never pushed has no destination"
    (call-with-clone
      (λ ()
        (git "checkout" "-b" "topic" "--no-track")
        (commit-file "a")
        (define current (repository-branch (read-current)))
        (check-false (branch-destination current))
        (check-equal? (subjects (branch-outgoing current)) '("add a"))
        (check-equal? (branch-incoming current) '()))))

  (test-case "a branch tracking another one is not published yet"
    (call-with-clone
      (λ ()
        (git "config" "push.default" "current")
        (git "checkout" "-b" "topic" "--track" "origin/main")
        (define current (repository-branch (read-current)))
        (check-false (branch-destination current))
        (check-equal? (branch-upstream current) "origin/main"))))

  (test-case "no branch is checked out"
    (call-with-clone
      (λ ()
        (git "checkout" "--detach")
        (define current (repository-branch (read-current)))
        (check-true (branch-detached? current))
        (check-equal? (branch-name current) (string-trim (git "rev-parse" "--short" "HEAD")))))))
