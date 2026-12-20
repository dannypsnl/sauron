#lang racket

(provide read-repository
         initialize-repository!
         (struct-out repository)
         (struct-out branch)
         (struct-out commit)
         most-commits
         in-bulk?
         stage!
         stage-all!
         unstage!
         unstage-all!
         commit!
         switch-branch!
         create-branch!
         files-to-lose
         discard-all!
         discard!
         read-diff
         fetch!
         fetch-unattended!
         push!
         pull!)

(require "../cmd/execute.rkt"
         "parse-git.rkt"
         "diff.rkt")

(struct repository (root branch branches changes) #:transparent)
(struct branch (name detached? remote? destination upstream outgoing incoming) #:transparent)
(struct commit (hash subject origin) #:transparent)

(define most-commits 1000)
(define most-diff-lines 50000)
(define largest-file 10000000)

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
  (define found (git-answer directory "rev-parse" "--show-toplevel"))
  (cond
    [(or found (in-repository? directory))
     (define root (or found (git-output directory "rev-parse" "--show-toplevel")))
     (repository root
                 (read-branch root)
                 (read-branches root)
                 (parse-git-status (git-output root "status" "--porcelain" "--untracked-files=all" "-z")))]
    [else #f]))

(define (in-repository? directory)
  (let search ([folder (simple-form-path directory)])
    (define-values (parent _name _directory?) (split-path folder))
    (or (file-exists? (build-path folder ".git"))
        (directory-exists? (build-path folder ".git"))
        (and (path? parent) (search parent)))))

(define (initialize-repository! directory)
  (git-output directory "init"))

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

(define (read-branches root)
  (define (names namespace depth)
    (string-split (git-output root "for-each-ref" "--sort=-committerdate" (format "--format=%(refname:lstrip=~a)" depth) namespace)
                  "\n"))
  (remove-duplicates (append (names "refs/heads" 2) (remove* '("HEAD") (names "refs/remotes" 3)))))

(define (switch-branch! root name)
  (git-output root "switch" name))
(define (create-branch! root name)
  (git-output root "switch" "--create" name))

(define (read-commits root . range)
  (define log
    (apply git-answer root "log" "-z" "--format=%h%x1f%s%x1f%an, %ar"
           (format "--max-count=~a" most-commits) range))
  (for/list ([entry (in-list (string-split (or log "") "\0"))])
    (apply commit (string-split entry "\u1f" #:trim? #f))))

(define (stage! root changed)
  (match-define (change _ _ filename renamed-from) changed)
  (when renamed-from
    (git-output root "update-index" "--force-remove" "--" renamed-from))
  (git-output root "--literal-pathspecs" "add" "--" filename))

(define (unstage! root changed)
  (match-define (change _ _ filename renamed-from) changed)
  (apply git-output root "--literal-pathspecs" "reset" "--quiet" "--" filename
         (if renamed-from (list renamed-from) '())))

(define (stage-all! root changes)
  (if (andmap in-bulk? changes)
      (git-output root "add" "--all")
      (for ([changed (in-list changes)] #:when (in-bulk? changed))
        (stage! root changed))))

(define (unstage-all! root changes)
  (if (andmap in-bulk? changes)
      (git-output root "reset" "--quiet" "--" ".")
      (for ([changed (in-list changes)] #:when (in-bulk? changed))
        (unstage! root changed))))

(define (in-bulk? changed)
  (not (or (eq? (change-kind changed) 'conflict)
           (nested-repository? (change-filename changed)))))

(define (nested-repository? filename)
  (string-suffix? filename "/"))

(define (commit! root message)
  (git-output root "commit" "-m" message))

(define (files-to-lose root)
  (define (listed . arguments)
    (string-split (apply git-output root arguments) "\0"))
  (define tracked
    (parse-git-status (git-output root "status" "--porcelain" "--untracked-files=no" "-z")))
  (define untracked
    (listed "ls-files" "--others" "--exclude-standard" "--full-name" "-z"))
  (remove-duplicates (append (map change-filename tracked) (filter-not nested-repository? untracked))))

(define (discard-all! root)
  (git-output root "clean" "-fd")
  (git-output root "reset" "--hard"))

(define (discard! root changed)
  (match-define (change kind staged filename renamed-from) changed)
  (apply git-output root "--literal-pathspecs"
         (cond
           [(and (eq? kind 'added) (eq? staged 'none)) (list "clean" "-f" "--" filename)]
           [(eq? kind 'added) (list "rm" "--quiet" "-f" "--" filename)]
           [else (list* "restore" "--source=HEAD" "--staged" "--worktree" "--" filename
                        (if renamed-from (list renamed-from) '()))])))

(define (read-diff root changed)
  (match-define (change kind staged filename renamed-from) changed)
  (define compared
    (if (and (eq? kind 'added) (eq? staged 'none))
        (list "--no-index" "--" "/dev/null" filename)
        (list* (if (git-answer root "rev-parse" "--verify" "HEAD") "HEAD" (empty-tree root))
               "-M" "--" filename (if renamed-from (list renamed-from) '()))))
  (define (diff-with . options)
    (match-define (result succeeded? output error-output)
      (apply git root "--literal-pathspecs" "diff" "--no-color" "--no-ext-diff" (append options compared)))
    (define text (get-output-string output))
    (when (and (string=? text "") (not succeeded?))
      (raise-user-error (get-output-string error-output)))
    text)
  (define (only-note text) (diff (vector) text))
  (define path (build-path root filename))
  (cond
    [(nested-repository? filename) (only-note "Another git repository")]
    [else
     (define summary (diff-with "--numstat"))
     (define changed-lines
       (for*/sum ([counts (in-list (regexp-match* #px"(?m:^(\\d+)\t(\\d+)\t)" summary #:match-select cdr))]
                  [count (in-list counts)])
         (string->number count)))
     (cond
       [(regexp-match? #rx"^-\t-\t" summary) (only-note "Binary file")]
       [(> changed-lines most-diff-lines)
        (only-note (format "Too large to show, ~a lines changed" changed-lines))]
       [(and (file-exists? path) (> (file-size path) largest-file))
        (only-note (format "Too large to show, ~a MB" (quotient (file-size path) 1000000)))]
       [else (parse-diff (diff-with))])]))

(define (empty-tree root)
  (git-answer root "hash-object" "-t" "tree" "--stdin"))

(define (fetch! root)
  (git-output root "fetch"))
(define (fetch-unattended! root)
  (define ssh (or (getenv "GIT_SSH_COMMAND") (git-answer root "config" "core.sshCommand") "ssh"))
  (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
    (putenv "GIT_TERMINAL_PROMPT" "0")
    (putenv "GIT_SSH_COMMAND" (string-append ssh " -o BatchMode=yes"))
    (fetch! root)))
(define (push! root)
  (git-output root "-c" "push.autoSetupRemote=true" "push"))
(define (pull! root)
  (git-output root "pull"))

(module+ test
  (require rackunit
           "test-repository.rkt")

  (define (read-current) (read-repository (current-directory)))
  (define (status) (string-split (git "status" "--short" "--untracked-files=all" "-z") "\0"))
  (define (only-change) (first (repository-changes (read-current))))
  (test-case "a repository without commits"
    (call-with-repository
     (λ ()
       (git "config" "--global" "init.defaultBranch" "main")
       (git "checkout" "-b" "main")
       (display-to-file "" "a.txt")
       (match-define (repository _ current _ changes) (read-current))
       (check-equal? current (branch "main" #f #f #f #f '() '()))
       (check-equal? changes (list (change 'added 'none "a.txt" #f)))
       (stage! (current-directory) (only-change))
       (check-equal? (status) '("A  a.txt"))
       (unstage-all! (current-directory) (repository-changes (read-current)))
       (check-equal? (status) '("?? a.txt")))))

  (test-case "changes are named from the root, also when the project is a folder inside"
    (call-with-repository
     (λ ()
       (make-directory "inside")
       (display-to-file "" "inside/a.txt")
       (git "config" "status.branch" "true")
       (define from-inside (read-repository "inside"))
       (check-equal? (map change-filename (repository-changes from-inside)) '("inside/a.txt"))
       (check-true (file-exists? (build-path (repository-root from-inside) "inside/a.txt"))))))

  (define (check-round-trip prepare #:name name #:staged staged #:unstaged unstaged)
    (call-with-repository
     (λ ()
       (display-to-file "1\n2\n3\n4\n" "old.txt")
       (git "add" "old.txt")
       (git "commit" "-m" "first")
       (prepare)
       (define changed (only-change))
       (check-equal? (change-filename changed) name)
       (for ([act (list stage! unstage!)] [expected (list staged unstaged)])
         (act (current-directory) changed)
         (check-equal? (status) expected))
       (stage-all! (current-directory) (repository-changes (read-current)))
       (check-equal? (status) staged)
       (unstage-all! (current-directory) (repository-changes (read-current)))
       (check-equal? (status) unstaged))))

  (test-case "staging a renamed file covers both of its names"
    (check-round-trip (λ () (git "mv" "old.txt" "new.txt"))
                      #:name "new.txt"
                      #:staged '("R  new.txt" "old.txt")
                      #:unstaged '(" D old.txt" "?? new.txt")))
  (test-case "staging a file moved into a directory named after it"
    (check-round-trip (λ ()
                        (git "mv" "old.txt" "new.txt")
                        (make-directory "old.txt")
                        (git "mv" "new.txt" "old.txt/new.txt"))
                      #:name "old.txt/new.txt"
                      #:staged '("R  old.txt/new.txt" "old.txt")
                      #:unstaged '(" D old.txt" "?? old.txt/new.txt")))
  (for ([name '("it's 中文.txt" "-dash.txt" ":(top)x")])
    (test-case (format "staging a file with a special name: ~a" name)
      (check-round-trip (λ () (display-to-file "" name))
                        #:name name
                        #:staged (list (string-append "A  " name))
                        #:unstaged (list (string-append "?? " name)))))

  (test-case "a conflict is resolved by staging the file, staging all leaves conflicts and other repositories out"
    (call-with-conflict
     (λ ()
       (git "init" "nested")
       (display-to-file "" "new.txt")
       (stage-all! (current-directory) (repository-changes (read-current)))
       (check-equal? (status) '("AA both.txt" "A  new.txt" "?? nested/"))
       (unstage-all! (current-directory) (repository-changes (read-current)))
       (check-equal? (status) '("AA both.txt" "?? nested/" "?? new.txt"))
       (stage! (current-directory) (only-change))
       (check-equal? (first (status)) "M  both.txt"))))

  (test-case "the commit message is kept as typed"
    (define message "-m don't; '$(touch injected)' `touch injected` \"quoted\" 中文\n\nsecond paragraph")
    (call-with-repository
     (λ ()
       (display-to-file "" "a.txt")
       (git "add" "a.txt")
       (commit! (current-directory) message)
       (check-equal? (string-trim (git "log" "--format=%B")) message)
       (check-false (file-exists? "injected")))))

  (define (call-with-changes use)
    (call-with-repository
     (λ ()
       (for ([name '("modified" "staged" "deleted" "renamed-from")])
         (display-to-file name name))
       (git "add" ".")
       (git "commit" "-m" "first")
       (display-to-file "changed" "modified" #:exists 'truncate)
       (display-to-file "changed" "staged" #:exists 'truncate)
       (display-to-file "ignored" ".gitignore")
       (git "add" "staged" ".gitignore")
       (git "rm" "deleted")
       (git "mv" "renamed-from" "renamed-to")
       (display-to-file "" "ignored")
       (make-directory "folder")
       (display-to-file "" "folder/untracked")
       (git "init" "nested")
       (use))))

  (test-case "discarding all removes what it lists and nothing else"
    (call-with-changes
     (λ ()
       (check-equal? (sort (files-to-lose (current-directory)) string<?)
                     '(".gitignore" "deleted" "folder/untracked" "modified" "renamed-to" "staged"))
       (discard-all! (current-directory))
       (for ([name '("modified" "staged" "deleted" "renamed-from")])
         (check-equal? (file->string name) name))
       (check-false (file-exists? "renamed-to"))
       (check-false (directory-exists? "folder"))
       (check-true (directory-exists? "nested"))
       (check-true (file-exists? "ignored"))
       (check-equal? (files-to-lose (current-directory)) '("ignored")))))

  (for ([(name restored)
         (hash "modified" '("modified") "staged" '("staged") "deleted" '("deleted")
               "renamed-to" '("renamed-from") ".gitignore" '() "folder/untracked" '())])
    (test-case (format "discarding only ~a" name)
      (call-with-changes
       (λ ()
         (define (changes) (repository-changes (read-current)))
         (define-values (chosen others)
           (partition (λ (changed) (equal? (change-filename changed) name)) (changes)))
         (discard! (current-directory) (first chosen))
         (check-equal? (remove "ignored" (map change-filename (changes))) (map change-filename others))
         (check-equal? (file-exists? name) (and (member name restored) #t))
         (for ([file restored])
           (check-equal? (file->string file) file))))))

  (test-case "discarding a conflict goes back to the last commit"
    (call-with-conflict
     (λ ()
       (discard! (current-directory) (only-change))
       (check-equal? (file->string "both.txt") "ours")
       (check-equal? (status) '()))))

  (test-case "discarding does not take file names for patterns"
    (call-with-repository
     (λ ()
       (for ([name '("*.txt" "a.txt")]) (display-to-file "" name))
       (discard! (current-directory) (change 'added 'none "*.txt" #f))
       (check-equal? (status) '("?? a.txt")))))

  (define (diff-of name)
    (define changed
      (findf (λ (changed) (equal? (change-filename changed) name)) (repository-changes (read-current))))
    (read-diff (current-directory) changed))
  (define (shown-of name)
    (for/list ([line (diff-lines (diff-of name))])
      (cons (diff-line-kind line) (diff-line-text line))))

  (test-case "the diff of every kind of change"
    (call-with-changes
     (λ ()
       (git "config" "color.ui" "always")
       (display-to-file "changed" "folder/中文 'quoted'.txt")
       (define changed '((removed . "modified") (remark . " No newline at end of file")
                         (added . "changed") (remark . " No newline at end of file")))
       (check-equal? (shown-of "modified") changed)
       (check-equal? (first (shown-of "staged")) '(removed . "staged"))
       (check-equal? (first (shown-of "deleted")) '(removed . "deleted"))
       (check-equal? (shown-of "folder/中文 'quoted'.txt") (drop changed 2))
       (check-equal? (diff-of "renamed-to") (diff (vector) "Renamed without changes"))
       (check-equal? (diff-of "folder/untracked") (diff (vector) "Empty file"))
       (check-equal? (diff-of "nested/") (diff (vector) "Another git repository")))))

  (test-case "the diff covers the staged part and the rest"
    (call-with-repository
     (λ ()
       (display-to-file "1\n2\n3\n" "a")
       (git "add" "a")
       (check-equal? (map car (shown-of "a")) '(added added added))
       (git "commit" "-m" "first")
       (display-to-file "staged\n" "a" #:exists 'append)
       (git "add" "a")
       (display-to-file "rest\n" "a" #:exists 'append)
       (check-equal? (drop (shown-of "a") 3) '((added . "staged") (added . "rest"))))))

  (test-case "binary and too large files are not shown"
    (call-with-repository
     (λ ()
       (display-to-file (bytes 0 1 2) "binary")
       (display-to-file (make-string (add1 most-diff-lines) #\newline) "long")
       (display-to-file (make-string (add1 largest-file) #\x) "wide")
       (check-equal? (diff-of "binary") (diff (vector) "Binary file"))
       (check-equal? (diff-of "long") (diff (vector) "Too large to show, 50001 lines changed"))
       (check-equal? (diff-of "wide") (diff (vector) "Too large to show, 10 MB"))))))
