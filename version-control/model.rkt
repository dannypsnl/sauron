#lang racket/gui

(provide model%
         (struct-out page)
         (struct-out action))

(require framework/preferences
         (rename-in "repository.rkt" [switch-branch! switch-to!] [create-branch! create-and-switch-to!])
         "parse-git.rkt"
         "diff.rkt"
         "dialog.rkt")

(struct page (key title detail action rows note) #:transparent)
(struct action (label enabled?) #:transparent)
(struct failure (title rows))

(define most-files-named 30)

(define model%
  (class object%
    (init-field post on-change [on-show void] [on-hide void]
                [fetch-every #f] [now current-inexact-milliseconds])
    (super-new)

    (define current #f)
    (define problem "Reading the repository…")
    (define initializable? #f)
    (define selected #f)
    (define selected-diff #f)
    (define shown 'diff)
    (define awaited-direction #f)
    (define fetched-for #f)
    (define notice #f)
    (define steps-taken 0)
    (define last-fetch #f)
    (define last-failure #f)
    (define local-activity #f)
    (define remote-activity #f)
    (define unfinished 0)
    (define latest-refresh #f)
    (define latest-diff #f)

    (define/public (get-repository) current)
    (define/public (get-selected) selected)
    (define/public (get-shown) shown)
    (define/public (get-activity) (or remote-activity local-activity))
    (define/public (get-failure) (and last-failure (failure-title last-failure)))
    (define/public (get-notice) notice)
    (define/public (can-initialize?) initializable?)
    (define/public (why-empty)
      (cond
        [(not current) problem]
        [(null? (changes)) "No changes to commit"]
        [else #f]))
    (define/public (idle?) (zero? unfinished))
    (define/public (changes) (if current (repository-changes current) '()))

    (define (start-worker)
      (thread (λ () (let loop () ((thread-receive)) (loop)))))
    (define index-worker (start-worker))
    (define diff-worker (start-worker))
    (define network-worker (start-worker))

    (define/private (run-on worker work succeed fail)
      (set! unfinished (add1 unfinished))
      (thread-send
       worker
       (λ ()
         (define deliver
           (with-handlers ([exn:fail? (λ (e) (λ () (fail (exn-message e))))])
             (define answer (work))
             (λ () (succeed answer))))
         (post (λ ()
                 (set! unfinished (sub1 unfinished))
                 (deliver)
                 (on-change))))))

    (define/public (refresh!)
      (define directory (preferences:get 'current-project))
      (define request (gensym))
      (define (latest?) (eq? request latest-refresh))
      (set! latest-refresh request)
      (run-on index-worker
              (λ ()
                (unless directory
                  (raise-user-error "No project is open"))
                (and (latest?) (read-repository directory)))
              (λ (answer)
                (when (latest?)
                  (if answer
                      (show-repository! answer)
                      (show-problem! "This project is not a git repository" #:initializable? #t))))
              (λ (reason) (when (latest?) (show-problem! reason)))))

    (define/private (show-problem! reason #:initializable? [can-initialize? #f])
      (set! current #f)
      (set! selected #f)
      (set! selected-diff #f)
      (set! latest-diff #f)
      (set! problem reason)
      (set! initializable? can-initialize?)
      (leave-empty-page!))

    (define/private (leave-empty-page!)
      (unless (match shown
                [(or 'outgoing 'incoming) (and current (commits-page shown))]
                ['diff selected]
                ['failure #t])
        (set! shown 'diff)
        (on-hide)))

    (define/public (initialize!)
      (define directory (preferences:get 'current-project))
      (set! initializable? #f)
      (run-on index-worker (λ () (initialize-repository! directory)) void (failing-with "Initialize failed"))
      (refresh!)
      (on-change))

    (define/private (show-repository! answer)
      (unless (and current (equal? (repository-root current) (repository-root answer)))
        (set! selected #f)
        (set! selected-diff #f)
        (set! shown 'diff))
      (define position (index-of (changes) selected))
      (set! current answer)
      (set! initializable? #f)
      (set! selected (reselected (repository-changes answer) position))
      (read-selected!)
      (unless remote-activity
        (show-fetched!))
      (when awaited-direction
        (show-commits! awaited-direction))
      (when (fetch-due?)
        (fetch-in-background!)))

    (define/private (fetch-due?)
      (and fetch-every
           (not remote-activity)
           (branch-remote? (repository-branch current))
           (match last-fetch
             [(cons root time) (or (not (equal? root (repository-root current))) (>= (- (now) time) fetch-every))]
             [#f #t])))

    (define/private (fetch-in-background!)
      (define root (repository-root current))
      (set! last-fetch (cons root (now)))
      (run-on network-worker (λ () (fetch-unattended! root)) (λ (_) (refresh!)) void))

    (define/private (reselected listed position)
      (define (same? changed)
        (and selected (equal? (change-filename changed) (change-filename selected))))
      (cond
        [(null? listed) #f]
        [(member selected listed) => first]
        [(findf same? listed) => values]
        [else (list-ref listed (min (or position 0) (sub1 (length listed))))]))

    (define/private (read-selected!)
      (define wanted selected)
      (define request (gensym))
      (define (latest?) (eq? request latest-diff))
      (set! latest-diff request)
      (cond
        [wanted
         (define root (repository-root current))
         (define (show! answer) (when (latest?) (set! selected-diff (cons wanted answer))))
         (run-on diff-worker
                 (λ () (and (latest?) (read-diff root wanted)))
                 show!
                 (λ (reason) (show! (diff (vector) reason))))]
        [else (set! selected-diff #f)]))

    (define/private (take-step!)
      (set! steps-taken (add1 steps-taken))
      (set! fetched-for #f)
      (set! notice #f))

    (define/public (select! changed)
      (take-step!)
      (set! shown 'diff)
      (unless (equal? changed selected)
        (set! selected changed)
        (read-selected!))
      (on-show)
      (on-change))

    (define/public (move! steps)
      (define listed (changes))
      (unless (null? listed)
        (define target (+ steps (or (index-of listed selected) 0)))
        (select! (list-ref listed (max 0 (min target (sub1 (length listed))))))))

    (define/private (failing-with title)
      (define steps-before steps-taken)
      (set! last-failure #f)
      (set! notice #f)
      (when (eq? shown 'failure)
        (set! shown 'diff))
      (λ (reason)
        (define lines (string-split reason "\n" #:trim? #f))
        (set! last-failure
              (failure title (for/vector ([line (in-list lines)]) (diff-line 'context #f #f line))))
        (when (= steps-taken steps-before)
          (show-failure!))))

    (define/public (show-failure!)
      (set! shown 'failure)
      (on-show)
      (on-change))

    (define/private (change-index! title work [succeed void])
      (define root (repository-root current))
      (run-on index-worker (λ () (work root)) succeed (failing-with title))
      (refresh!))

    (define/public (toggle! changed)
      (define staged? (eq? (change-staged changed) 'all))
      (change-index! (if staged? "Unstage failed" "Stage failed")
                     (λ (root) ((if staged? unstage! stage!) root changed)))
      (expect-staged! (if staged? 'none 'all) (λ (other) (eq? other changed))))

    (define/public (toggle-all!)
      (define staged? (eq? (staged-in-bulk) 'all))
      (define listed (changes))
      (change-index! (if staged? "Unstage failed" "Stage failed")
                     (λ (root) ((if staged? unstage-all! stage-all!) root listed)))
      (expect-staged! (if staged? 'none 'all) in-bulk?))

    (define/public (switch-branch! name)
      (change-index! "Switch failed" (λ (root) (switch-to! root name))))
    (define/public (create-branch! name)
      (change-index! "New branch failed" (λ (root) (create-and-switch-to! root name))))

    (define/private (expect-staged! staged affected?)
      (set! current
            (struct-copy repository current
              [changes (for/list ([changed (in-list (changes))])
                         (if (affected? changed) (struct-copy change changed [staged staged]) changed))]))
      (on-change))

    (define/public (staged-in-bulk)
      (match (remove-duplicates (map change-staged (filter in-bulk? (changes))))
        [(list staged) staged]
        ['() 'none]
        [_ 'part]))

    (define/public (staged-count)
      (count (λ (changed) (not (eq? (change-staged changed) 'none))) (changes)))

    (define/public (can-commit? message)
      (and (not local-activity)
           (positive? (staged-count))
           (non-empty-string? (string-trim message))))

    (define/public (commit-staged! message committed)
      (when (can-commit? message)
        (set! local-activity "Committing…")
        (define fail (failing-with "Commit failed"))
        (define root (repository-root current))
        (run-on index-worker
                (λ () (commit! root message))
                (λ (_)
                  (set! local-activity #f)
                  (committed))
                (λ (reason)
                  (set! local-activity #f)
                  (fail reason)))
        (refresh!)
        (on-change)))

    (define/public (ask-discard! changed)
      (match-define (change kind _ filename renamed-from) changed)
      (when (confirm? "Discard Changes"
                      (format "~a\n\n~a This cannot be undone."
                              filename
                              (cond
                                [(eq? kind 'added) "The file will be deleted."]
                                [renamed-from (format "It will be ~a again, changes to it will be lost." renamed-from)]
                                [else "Its changes will be lost."]))
                      "Discard")
        (change-index! "Discard failed" (λ (root) (discard! root changed)))))

    (define/public (ask-discard-all!)
      (define root (repository-root current))
      (run-on index-worker
              (λ () (files-to-lose root))
              (λ (files)
                (when (and (pair? files)
                           (confirm? "Discard All Changes"
                                     (format "~a will be reverted or deleted. This cannot be undone.\n\n~a"
                                             (counted (length files) "file")
                                             (named files))
                                     "Discard All"))
                  (change-index! "Discard failed" discard-all!)))
              (failing-with "Discard failed")))

    (define/public (show-commits! direction)
      (set! awaited-direction (if current #f direction))
      (when current
        (take-step!)
        (if (commits-page direction)
            (show-commits-page! direction)
            (set! fetched-for direction))
        (unless remote-activity
          (talk-to-remote! "Fetching…" "Fetch failed" #f network-worker fetch!))
        (on-change)))

    (define/private (show-commits-page! direction)
      (set! shown direction)
      (on-show))

    (define/private (show-fetched!)
      (leave-empty-page!)
      (when fetched-for
        (if (commits-page fetched-for)
            (show-commits-page! fetched-for)
            (set! notice (why-nothing fetched-for)))
        (set! fetched-for #f)))

    (define/public (go-ahead!)
      (when (action-enabled? (page-action (current-page)))
        (match shown
          ['outgoing (talk-to-remote! "Pushing…" "Push failed" "Pushed" network-worker push!)]
          ['incoming (talk-to-remote! "Pulling…" "Pull failed" "Pulled" index-worker pull!)])
        (on-change)))

    (define/private (talk-to-remote! activity title done worker work)
      (define root (repository-root current))
      (define fail (failing-with title))
      (set! remote-activity activity)
      (run-on worker
              (λ () (work root))
              (λ (_)
                (set! remote-activity #f)
                (when done (set! notice done))
                (refresh!))
              (λ (reason)
                (set! remote-activity #f)
                (set! fetched-for #f)
                (fail reason)
                (refresh!))))

    (define/private (commits-page direction)
      (match-define (branch name detached? remote? destination upstream outgoing incoming)
        (repository-branch current))
      (define (listing title label commits note)
        (page direction title #f (action label (not remote-activity)) (list->vector commits) note))
      (define (some title verb commits)
        (and (pair? commits)
             (listing title (format "~a ~a" verb (counted (length commits) "commit")) commits #f)))
      (match direction
        [_ #:when (or detached? (not remote?)) #f]
        ['outgoing #:when destination (some (string-append "Push to " destination) "Push" outgoing)]
        ['outgoing
         (listing (string-append "Publish " name) "Publish branch" outgoing
                  (and (null? outgoing)
                       (or remote-activity "Publishing adds the branch to the remote, it has no new commits")))]
        ['incoming (some (format "Pull from ~a" upstream) "Pull" incoming)]))

    (define/private (why-nothing direction)
      (define branch (repository-branch current))
      (cond
        [(not (branch-remote? branch)) "No remote"]
        [(branch-detached? branch) "No branch"]
        [(eq? direction 'outgoing) "All pushed"]
        [(branch-upstream branch) "Up to date"]
        [else "No upstream"]))

    (define/public (current-page)
      (match* (shown selected-diff)
        [((or 'outgoing 'incoming) _) (commits-page shown)]
        [('failure _) (page last-failure (failure-title last-failure) #f #f (failure-rows last-failure) #f)]
        [('diff #f) (page 'nothing #f #f #f (vector) #f)]
        [('diff (cons (change _ _ filename renamed-from) (diff lines note)))
         (page filename filename renamed-from #f lines note)]))))

(define (counted number noun)
  (format "~a~a ~a~a"
          number (if (= number most-commits) "+" "") noun (if (= number 1) "" "s")))

(define (named files)
  (define unnamed (- (length files) most-files-named))
  (string-join (if (positive? unnamed)
                   (append (take files most-files-named) (list (format "… and ~a more" unnamed)))
                   files)
               "\n"))

(module+ test
  (require rackunit
           racket/async-channel
           "test-repository.rkt")

  (define posted (make-async-channel))
  (define (deliver-next!)
    ((or (sync/timeout 20 posted) (error 'deliver-next! "git did not answer"))))
  (define (settle! model)
    (unless (send model idle?)
      (deliver-next!)
      (settle! model)))
  (define (open-model #:at [direction #f])
    (define model
      (new model% [post (λ (thunk) (async-channel-put posted thunk))] [on-change void]))
    (when direction
      (send model show-commits! direction))
    (send model refresh!)
    (settle! model)
    model)

  (define (names model) (map change-filename (send model changes)))
  (define (selected-name model) (change-filename (send model get-selected)))
  (define (select-file! model name)
    (send model select! (findf (λ (changed) (equal? (change-filename changed) name)) (send model changes))))
  (define (title model) (page-title (send model current-page)))
  (define (texts model)
    (for/list ([row (page-rows (send model current-page))])
      (if (commit? row) (commit-subject row) (diff-line-text row))))

  (define (call-with-files names use)
    (call-with-repository
     (λ ()
       (for ([name names]) (display-to-file (string-append name "\n") name))
       (use))))

  (test-case "a diff that arrives late does not replace a newer one"
    (call-with-files '("a" "b")
      (λ ()
        (define model (open-model))
        (select-file! model "b")
        (define late (sync/timeout 20 posted))
        (select-file! model "a")
        (late)
        (check-equal? (title model) "a")
        (settle! model)
        (check-equal? (list (title model) (texts model)) '("a" ("a"))))))

  (test-case "a repository read before a newer request does not replace the newer one"
    (call-with-files '("a")
      (λ ()
        (define model (open-model))
        (send model refresh!)
        (define late (sync/timeout 20 posted))
        (display-to-file "" "b")
        (send model refresh!)
        (late)
        (check-equal? (names model) '("a"))
        (settle! model)
        (check-equal? (names model) '("a" "b")))))

  (test-case "the selection survives changes made elsewhere"
    (call-with-files '("a" "b" "c")
      (λ ()
        (define model (open-model))
        (define (selected-after change!)
          (change!)
          (send model refresh!)
          (settle! model)
          (selected-name model))
        (select-file! model "b")
        (check-equal? (selected-after (λ () (git "add" "b"))) "b")
        (check-equal? (selected-after (λ () (delete-file "a"))) "b")
        (check-equal? (selected-after (λ () (git "rm" "-f" "b"))) "c")
        (delete-file "c")
        (send model refresh!)
        (settle! model)
        (check-false (send model get-selected))
        (check-equal? (send model why-empty) "No changes to commit"))))

  (define (switch-project! model directory)
    (preferences:set 'current-project directory)
    (send model refresh!)
    (settle! model))

  (define (call-with-plain-folder use)
    (define folder (make-temporary-directory))
    (dynamic-wind void (λ () (use folder)) (λ () (delete-directory/files folder))))

  (test-case "an empty list says why, only a project without a repository can be initialized"
    (call-with-files '()
      (λ ()
        (define model (open-model))
        (check-equal? (send model why-empty) "No changes to commit")
        (check-false (send model can-initialize?))
        (call-with-plain-folder
         (λ (plain)
           (switch-project! model plain)
           (check-equal? (send model why-empty) "This project is not a git repository")
           (check-true (send model can-initialize?))))
        (switch-project! model #f)
        (check-equal? (send model why-empty) "No project is open")
        (check-false (send model can-initialize?)))))

  (test-case "a broken repository is not offered to be initialized, git's reason is told"
    (call-with-plain-folder
     (λ (broken)
       (call-with-files '()
         (λ ()
           (define model (open-model))
           (display-to-file "gitdir: missing" (build-path broken ".git"))
           (switch-project! model broken)
           (check-regexp-match #rx"^fatal:" (send model why-empty))
           (check-false (send model can-initialize?)))))))

  (test-case "a project without a repository is left alone until told to initialize it"
    (call-with-files '()
      (λ ()
        (call-with-plain-folder
         (λ (plain)
           (define model (open-model))
           (display-to-file "" (build-path plain "a.rkt"))
           (switch-project! model plain)
           (check-false (directory-exists? (build-path plain ".git")))
           (send model initialize!)
           (check-false (send model can-initialize?))
           (settle! model)
           (check-true (directory-exists? (build-path plain ".git")))
           (check-equal? (names model) '("a.rkt"))
           (check-false (send model why-empty)))))))

  (test-case "git's reason is shown when a project cannot be initialized"
    (call-with-files '()
      (λ ()
        (call-with-plain-folder
         (λ (plain)
           (define model (open-model))
           (switch-project! model plain)
           (display-to-file "not a template" (build-path (current-directory) "template"))
           (putenv "GIT_DIR" (path->string (build-path (current-directory) "template")))
           (send model initialize!)
           (settle! model)
           (check-equal? (title model) "Initialize failed")
           (check-equal? (send model get-failure) "Initialize failed"))))))

  (test-case "switching to a project without a repository leaves the commits of the one before"
    (call-with-clone #:ahead '("a")
      (λ ()
        (call-with-plain-folder
         (λ (plain)
           (define model (open-model #:at 'outgoing))
           (check-equal? (send model get-shown) 'outgoing)
           (switch-project! model plain)
           (check-equal? (send model get-shown) 'diff)
           (check-equal? (page-rows (send model current-page)) (vector)))))))

  (define (staged-files)
    (string-split (git "diff" "--cached" "--name-only") "\n"))
  (test-case "toggling quickly does not lose a step"
    (call-with-files '("a" "b" "c" "d")
      (λ ()
        (define model (open-model))
        (for ([name '("a" "b" "c" "d" "b")])
          (send model toggle! (findf (λ (changed) (equal? (change-filename changed) name)) (send model changes))))
        (settle! model)
        (check-equal? (staged-files) '("a" "c" "d")))))

  (test-case "toggling all"
    (call-with-files '("a" "b")
      (λ ()
        (git "add" "a")
        (define model (open-model))
        (for ([before '(part all)] [after '(all none)] [staged '(("a" "b") ())])
          (check-equal? (send model staged-in-bulk) before)
          (send model toggle-all!)
          (check-equal? (send model staged-in-bulk) after)
          (settle! model)
          (check-equal? (staged-files) staged)))))

  (test-case "git's reason is shown when staging fails"
    (call-with-files '("a")
      (λ ()
        (define model (open-model))
        (display-to-file "" ".git/index.lock")
        (send model toggle! (first (send model changes)))
        (settle! model)
        (check-equal? (title model) "Stage failed")
        (check-regexp-match #rx"index.lock" (string-join (texts model))))))

  (test-case "committing needs a staged file and a message"
    (call-with-files '("a" "b")
      (λ ()
        (define model (open-model))
        (check-false (send model can-commit? "message"))
        (git "add" "a")
        (send model refresh!)
        (settle! model)
        (check-false (send model can-commit? " \n"))
        (define committed 0)
        (define (commit!) (send model commit-staged! "message" (λ () (set! committed (add1 committed)))))
        (commit!)
        (check-equal? (send model get-activity) "Committing…")
        (commit!)
        (settle! model)
        (check-equal? committed 1)
        (check-false (send model get-activity))
        (check-equal? (names model) '("b"))
        (check-equal? (git "log" "--format=%s") "message\n"))))

  (test-case "a failed commit shows the reason, unless another file was chosen meanwhile"
    (call-with-files '("a" "b")
      (λ ()
        (git "add" "a")
        (git "config" "--global" "--unset" "user.email")
        (git "config" "--global" "user.useConfigOnly" "true")
        (define model (open-model))
        (define (commit!) (send model commit-staged! "message" (λ () (fail "nothing was committed"))))
        (commit!)
        (settle! model)
        (check-equal? (title model) "Commit failed")
        (check-regexp-match #rx"no email was given" (string-join (texts model)))
        (send model move! 1)
        (commit!)
        (send model move! -1)
        (settle! model)
        (check-equal? (title model) "a")
        (check-equal? (send model get-failure) "Commit failed")
        (send model show-failure!)
        (check-equal? (title model) "Commit failed")
        (send model toggle! (second (send model changes)))
        (check-equal? (title model) "a"))))

  (define (current-branch model) (branch-name (repository-branch (send model get-repository))))
  (define (branches model) (repository-branches (send model get-repository)))

  (test-case "switching changes the branch and its files, also to one that only the remote has"
    (call-with-clone
     (λ ()
       (parameterize ([current-directory (build-path 'up "colleague")])
         (git "switch" "-c" "theirs")
         (commit-file "their-file")
         (git "push" "origin" "theirs"))
       (git "fetch")
       (define model (open-model))
       (check-equal? (sort (branches model) string<?) '("main" "theirs"))
       (send model switch-branch! "theirs")
       (settle! model)
       (check-equal? (current-branch model) "theirs")
       (check-true (file-exists? "their-file"))
       (send model switch-branch! "main")
       (settle! model)
       (check-equal? (current-branch model) "main")
       (check-false (file-exists? "their-file")))))

  (test-case "a new branch starts here and keeps the changes"
    (call-with-files '("a")
      (λ ()
        (define model (open-model))
        (git "commit" "--allow-empty" "-m" "first")
        (send model create-branch! "feature/one")
        (settle! model)
        (check-equal? (current-branch model) "feature/one")
        (check-equal? (names model) '("a")))))

  (test-case "git's reason is shown when a branch cannot be switched to or created, and nothing is lost"
    (call-with-clone
     (λ ()
       (git "switch" "-c" "other")
       (display-to-file "other" "first" #:exists 'truncate)
       (git "commit" "-am" "change first")
       (git "switch" "main")
       (display-to-file "mine" "first" #:exists 'truncate)
       (define model (open-model))
       (send model switch-branch! "other")
       (settle! model)
       (check-equal? (title model) "Switch failed")
       (check-regexp-match #rx"would be overwritten" (string-join (texts model)))
       (check-equal? (list (current-branch model) (file->string "first")) '("main" "mine"))
       (send model create-branch! "not a name")
       (settle! model)
       (check-equal? (title model) "New branch failed"))))

  (define (offered model) (page-action (send model current-page)))
  (define (remote-subjects branch)
    (string-split (git "--git-dir" "../remote" "log" "--format=%s" branch) "\n"))
  (define (local-subjects)
    (string-split (git "log" "--format=%s") "\n"))

  (test-case "push lists the commits, and sends them only when told to go ahead"
    (call-with-clone #:ahead '("a" "b")
      (λ ()
        (define model (open-model))
        (send model show-commits! 'outgoing)
        (check-equal? (send model get-activity) "Fetching…")
        (check-equal? (offered model) (action "Push 2 commits" #f))
        (send model go-ahead!)
        (settle! model)
        (check-equal? (list (title model) (texts model)) '("Push to origin/main" ("add b" "add a")))
        (check-equal? (offered model) (action "Push 2 commits" #t))
        (check-equal? (remote-subjects "main") '("add first"))
        (send model go-ahead!)
        (check-equal? (send model get-activity) "Pushing…")
        (settle! model)
        (check-equal? (remote-subjects "main") '("add b" "add a" "add first"))
        (check-equal? (send model get-shown) 'diff)
        (check-equal? (send model get-notice) "Pushed"))))

  (test-case "pull fetches first, and changes files only when told to go ahead"
    (call-with-clone #:behind '("c")
      (λ ()
        (define model (open-model))
        (send model show-commits! 'incoming)
        (check-equal? (send model get-shown) 'diff)
        (settle! model)
        (check-equal? (list (title model) (texts model)) '("Pull from origin/main" ("add c")))
        (check-equal? (offered model) (action "Pull 1 commit" #t))
        (check-equal? (local-subjects) '("add first"))
        (send model go-ahead!)
        (settle! model)
        (check-equal? (local-subjects) '("add c" "add first"))
        (check-equal? (send model get-shown) 'diff)
        (check-equal? (send model get-notice) "Pulled"))))

  (define (check-nothing direction notice)
    (define model (open-model))
    (send model show-commits! direction)
    (check-equal? (send model get-shown) 'diff)
    (check-equal? (send model get-activity) "Fetching…")
    (settle! model)
    (check-equal? (send model get-shown) 'diff)
    (check-false (send model get-failure))
    (check-equal? (send model get-notice) notice)
    model)

  (define (colleague-pushes name)
    (parameterize ([current-directory (simplify-path (build-path (current-directory) 'up "colleague"))])
      (commit-file name)
      (git "push" "origin" "main")))

  (test-case "new commits on the remote are noticed without asking, but not more often than set"
    (call-with-clone #:behind '("a")
      (λ ()
        (define time 0)
        (define model
          (new model% [post (λ (thunk) (async-channel-put posted thunk))] [on-change void]
               [fetch-every 1000] [now (λ () time)]))
        (define (incoming-after passed)
          (set! time (+ time passed))
          (send model refresh!)
          (settle! model)
          (length (branch-incoming (repository-branch (send model get-repository)))))
        (check-equal? (incoming-after 0) 1)
        (colleague-pushes "b")
        (check-equal? (incoming-after 999) 1)
        (check-equal? (incoming-after 1) 2)
        (check-equal? (send model get-shown) 'diff)
        (check-false (send model get-notice)))))

  (test-case "a background fetch that fails says nothing"
    (call-with-clone #:ahead '("a")
      (λ ()
        (git "remote" "set-url" "origin" "missing")
        (define model
          (new model% [post (λ (thunk) (async-channel-put posted thunk))] [on-change void] [fetch-every 1000]))
        (send model refresh!)
        (settle! model)
        (check-false (send model get-failure))
        (check-equal? (length (branch-outgoing (repository-branch (send model get-repository)))) 1))))

  (test-case "when there is nothing to push or pull, a few words say so and no page is opened"
    (call-with-clone
      (λ ()
        (check-nothing 'outgoing "All pushed")
        (check-nothing 'incoming "Up to date")
        (git "checkout" "-b" "topic" "--no-track")
        (check-nothing 'incoming "No upstream")
        (git "checkout" "--detach")
        (check-nothing 'outgoing "No branch")
        (git "remote" "remove" "origin")
        (check-nothing 'incoming "No remote"))))

  (test-case "the words are gone after the next step"
    (call-with-clone
      (λ ()
        (display-to-file "" "new")
        (define model (check-nothing 'incoming "Up to date"))
        (send model move! 0)
        (check-false (send model get-notice)))))

  (test-case "choosing a file while fetching keeps that file shown"
    (call-with-clone #:behind '("c")
      (λ ()
        (display-to-file "" "new")
        (define model (open-model))
        (send model show-commits! 'incoming)
        (send model move! 0)
        (settle! model)
        (check-equal? (title model) "new")
        (check-false (send model get-notice)))))

  (test-case "a branch that was never pushed can be published"
    (call-with-clone
      (λ ()
        (git "checkout" "-b" "topic" "--no-track")
        (define model (open-model))
        (send model show-commits! 'outgoing)
        (settle! model)
        (check-equal? (offered model) (action "Publish branch" #t))
        (send model go-ahead!)
        (settle! model)
        (check-equal? (remote-subjects "topic") '("add first"))
        (check-equal? (send model get-shown) 'diff)
        (check-equal? (send model get-notice) "Pushed"))))

  (test-case "git's reason is shown when fetch, push or pull fails"
    (define (failed-with direction)
      (define model (open-model))
      (send model show-commits! direction)
      (settle! model)
      (when (offered model)
        (send model go-ahead!)
        (settle! model))
      (check-false (send model get-activity))
      (cons (title model) (string-join (texts model))))
    (call-with-clone #:ahead '("a") #:behind '("c")
      (λ ()
        (define (check-failure direction expected-title reason)
          (match-define (cons shown-title shown-reason) (failed-with direction))
          (check-equal? shown-title expected-title)
          (check-regexp-match reason shown-reason))
        (check-failure 'incoming "Pull failed" #rx"diverg")
        (check-failure 'outgoing "Push failed" #rx"rejected")
        (git "remote" "set-url" "origin" "../missing")
        (check-failure 'outgoing "Fetch failed" #rx"missing"))))

  (for ([answer '(2 #f)])
    (test-case (format "discarding does nothing when the answer is ~a" answer)
      (call-with-files '("a" "b")
        (λ ()
          (define model (open-model))
          (define dialogs
            (dialogs-during (λ ()
                              (send model ask-discard-all!)
                              (settle! model)
                              (send model ask-discard! (first (send model changes)))
                              (settle! model))
                            #:answer answer))
          (check-equal? (map dialog-title dialogs) '("Discard All Changes" "Discard Changes"))
          (for ([asked dialogs])
            (check-not-false (member 'default=2 (dialog-style asked)))
            (check-equal? (second (dialog-buttons asked)) "Cancel"))
          (check-equal? (names model) '("a" "b"))
          (check-true (and (file-exists? "a") (file-exists? "b")))))))

  (test-case "discarding one file leaves the others"
    (call-with-files '("a" "b")
      (λ ()
        (define model (open-model))
        (match-define (list (dialog _ message _ _))
          (dialogs-during (λ () (send model ask-discard! (second (send model changes)))) #:answer 1))
        (settle! model)
        (check-regexp-match #rx"^b\n.*deleted" message)
        (check-equal? (names model) '("a"))
        (check-false (file-exists? "b")))))

  (test-case "discarding all names the files first, not more than fit on the screen"
    (call-with-files (for/list ([i 45]) (format "file-~a" i))
      (λ ()
        (define model (open-model))
        (match-define (list (dialog _ message _ _))
          (dialogs-during (λ () (send model ask-discard-all!) (settle! model)) #:answer 1))
        (check-regexp-match #rx"^45 files .*\n\nfile-0\n.*… and 15 more$" message)
        (check-equal? (names model) '())))))
