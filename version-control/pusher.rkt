#lang racket/gui
(provide make-pusher)

(require framework/preferences
         sauron/cmd/execute
         sauron/version-control/dialog)

(define (make-pusher command)
  (define fetched (run '("git" "fetch")))
  (cond
    [(result-succeeded? fetched)
     (match command
       ["push" (push-commits)]
       ["pull" (pull-commits)])]
    [else (show-failure "Fetch Failed" fetched)]))

(define (push-commits)
  (define published? (result-succeeded? (run '("git" "rev-parse" "--verify" "--quiet" "@{push}"))))
  (define outgoing
    (run (if published?
             '("git" "log" "--oneline" "@{push}..HEAD")
             '("git" "log" "--oneline" "HEAD" "--not" "--remotes"))))
  (define commits (string-trim (get-output-string (result-output outgoing))))
  (cond
    [(not (result-succeeded? outgoing)) (show-failure "Push Failed" outgoing)]
    [(and published? (string=? commits "")) (show-notice "Push Commits" "There is nothing to push.")]
    [(confirm? "Push Commits"
               (if published?
                   commits
                   (string-trim (string-append "This branch has not been pushed yet.\n\n" commits)))
               "push")
     (run-or-show-failure "Push Failed" '("git" "-c" "push.autoSetupRemote=true" "push"))]
    [else (void)]))

(define (pull-commits)
  (define incoming (run '("git" "log" "--oneline" "HEAD..@{upstream}")))
  (define commits (string-trim (get-output-string (result-output incoming))))
  (cond
    [(not (result-succeeded? incoming)) (show-failure "Pull Failed" incoming)]
    [(string=? commits "") (show-notice "Pull Commits" "There is nothing to pull.")]
    [(confirm? "Pull Commits" commits "pull")
     (run-or-show-failure "Pull Failed" '("git" "pull"))]
    [else (void)]))

(define (run-or-show-failure title command)
  (define finished (run command))
  (unless (result-succeeded? finished)
    (show-failure title finished)))

(module+ main
  (preferences:set-default 'current-project (current-directory) path-string?)
  (make-pusher "push"))

(module+ test
  (require rackunit
           "test-repository.rkt")

  (define (commit-file name)
    (display-to-file name name)
    (git "add" name)
    (git "commit" "-m" (string-append "add " name)))

  (define (in-clone name use)
    (define clone (build-path (preferences:get 'current-project) name))
    (parameterize ([current-directory clone])
      (preferences:set 'current-project clone)
      (use)))

  (define (call-with-clone #:ahead [ahead '()] #:behind [behind '()] use)
    (call-with-repository
     (λ ()
       (git "config" "--global" "init.defaultBranch" "main")
       (git "init" "--bare" "remote")
       (git "clone" "remote" "colleague")
       (git "clone" "remote" "mine")
       (define repository (current-directory))
       (define (in clone . arguments)
         (parameterize ([current-directory (build-path repository clone)])
           (apply git arguments)))
       (define (commit-in clone name)
         (parameterize ([current-directory (build-path repository clone)])
           (commit-file name)))
       (commit-in "colleague" "first")
       (in "colleague" "push" "origin" "main")
       (in "mine" "pull")
       (for ([name behind]) (commit-in "colleague" name))
       (in "colleague" "push" "origin" "main")
       (for ([name ahead]) (commit-in "mine" name))
       (in-clone "mine" use))))

  (define (remote-subjects branch)
    (string-split (git "--git-dir" "../remote" "log" "--format=%s" branch) "\n"))
  (define (local-subjects)
    (string-split (git "log" "--format=%s") "\n"))
  (define (subjects-in message)
    (map second (regexp-match* #px"(?m:^[0-9a-f]{7,} (.*)$)" message #:match-select values)))
  (define (shown-by command #:answer [answer #f])
    (dialogs-during (λ () (make-pusher command)) #:answer answer))

  (test-case "push lists outgoing commits"
    (call-with-clone #:ahead '("a" "b")
      (λ ()
        (match-define (list (dialog title message buttons _)) (shown-by "push" #:answer 1))
        (check-equal? title "Push Commits")
        (check-equal? buttons '("push" "cancel" #f))
        (check-equal? (subjects-in message) '("add b" "add a"))
        (check-equal? (remote-subjects "main") '("add b" "add a" "add first")))))

  (test-case "pull lists incoming commits"
    (call-with-clone #:behind '("c" "d")
      (λ ()
        (match-define (list (dialog title message buttons _)) (shown-by "pull" #:answer 1))
        (check-equal? title "Pull Commits")
        (check-equal? buttons '("pull" "cancel" #f))
        (check-equal? (subjects-in message) '("add d" "add c"))
        (check-equal? (local-subjects) '("add d" "add c" "add first")))))

  (for* ([command '("push" "pull")] [answer '(2 #f)])
    (test-case (format "~a does nothing when the answer is ~a" command answer)
      (call-with-clone #:ahead (if (equal? command "push") '("a") '())
                       #:behind (if (equal? command "pull") '("c") '())
        (λ ()
          (define before (list (remote-subjects "main") (local-subjects)))
          (check-equal? (length (shown-by command #:answer answer)) 1)
          (check-equal? (list (remote-subjects "main") (local-subjects)) before)))))

  (for ([command '("push" "pull")] [title '("Push Commits" "Pull Commits")])
    (test-case (format "nothing to ~a" command)
      (call-with-clone
        (λ ()
          (check-equal? (shown-by command)
                        (list (dialog title (format "There is nothing to ~a." command)
                                      '("ok" #f #f) '(default=1))))))))

  (test-case "push a branch without upstream"
    (call-with-clone
      (λ ()
        (git "checkout" "-b" "topic")
        (commit-file "a")
        (match-define (list (dialog title message _ _)) (shown-by "push" #:answer 1))
        (check-equal? title "Push Commits")
        (check-regexp-match #rx"not been pushed yet" message)
        (check-equal? (subjects-in message) '("add a"))
        (check-equal? (remote-subjects "topic") '("add a" "add first"))
        (check-equal? (dialog-message (first (shown-by "push"))) "There is nothing to push."))))

  (test-case "push a branch tracking another one, with push.default set to current"
    (call-with-clone
      (λ ()
        (git "config" "push.default" "current")
        (git "checkout" "-b" "topic" "--track" "origin/main")
        (match-define (list (dialog _ message _ _)) (shown-by "push" #:answer 1))
        (check-regexp-match #rx"not been pushed yet" message)
        (check-equal? (remote-subjects "topic") '("add first")))))

  (define (check-failure command title reason #:answer [answer #f])
    (define last-dialog (last (shown-by command #:answer answer)))
    (check-equal? (dialog-title last-dialog) title)
    (check-regexp-match reason (dialog-message last-dialog)))

  (test-case "pull a branch without upstream"
    (call-with-clone
      (λ ()
        (git "checkout" "-b" "topic")
        (check-failure "pull" "Pull Failed" #rx"no upstream configured for branch 'topic'"))))

  (test-case "git's reason is shown when fetch fails"
    (call-with-clone #:ahead '("a")
      (λ ()
        (git "remote" "set-url" "origin" "../missing")
        (for ([command '("push" "pull")])
          (check-failure command "Fetch Failed" #rx"missing")))))

  (test-case "git's reason is shown when the remote rejects the push"
    (call-with-clone #:ahead '("a") #:behind '("c")
      (λ ()
        (check-failure "push" "Push Failed" #rx"rejected" #:answer 1)
        (check-equal? (remote-subjects "main") '("add c" "add first")))))

  (test-case "git's reason is shown when the pull fails"
    (call-with-clone #:ahead '("same") #:behind '("c")
      (λ ()
        (display-to-file "mine" "c")
        (check-failure "pull" "Pull Failed" #rx"diverg|overwritten" #:answer 1)
        (check-equal? (file->string "c") "mine")))))
