#lang racket/gui

(provide model%
         (struct-out page)
         (struct-out action))

(require framework/preferences
         sauron/version-control/repository
         sauron/version-control/parse-git
         sauron/version-control/diff
         sauron/version-control/dialog)

(struct page (key title detail action rows note) #:transparent)
(struct action (label enabled?) #:transparent)
(struct failure (title rows))

(define most-files-named 30)

(define model%
  (class object%
    (init-field post on-change)
    (super-new)

    (define current #f)
    (define problem "Reading the repository…")
    (define selected #f)
    (define selected-diff #f)
    (define shown 'diff)
    (define awaited-direction #f)
    (define steps-taken 0)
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
              (λ (answer) (when (latest?) (show-repository! answer)))
              (λ (reason) (when (latest?) (show-problem! reason)))))

    (define/private (show-problem! reason)
      (set! current #f)
      (set! selected #f)
      (set! selected-diff #f)
      (set! latest-diff #f)
      (set! awaited-direction #f)
      (set! problem reason))

    (define/private (show-repository! answer)
      (unless (and current (equal? (repository-root current) (repository-root answer)))
        (set! selected #f)
        (set! selected-diff #f)
        (set! shown 'diff))
      (define position (index-of (changes) selected))
      (set! current answer)
      (set! selected (reselected (repository-changes answer) position))
      (read-selected!)
      (when awaited-direction
        (show-commits! awaited-direction)))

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

    (define/public (select! changed)
      (set! steps-taken (add1 steps-taken))
      (set! shown 'diff)
      (unless (equal? changed selected)
        (set! selected changed)
        (read-selected!))
      (on-change))

    (define/public (move! steps)
      (define listed (changes))
      (unless (null? listed)
        (define target (+ steps (or (index-of listed selected) 0)))
        (select! (list-ref listed (max 0 (min target (sub1 (length listed))))))))

    (define/private (failing-with title)
      (define steps-before steps-taken)
      (set! last-failure #f)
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
                      "Discard"
                      #:style '(default=2 caution))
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
                                     "Discard All"
                                     #:style '(default=2 caution)))
                  (change-index! "Discard failed" discard-all!)))
              (failing-with "Discard failed")))

    (define/public (show-commits! direction)
      (set! awaited-direction (if current #f direction))
      (when current
        (set! steps-taken (add1 steps-taken))
        (set! shown direction)
        (unless remote-activity
          (talk-to-remote! "Fetching…" "Fetch failed" network-worker fetch!))
        (on-change)))

    (define/public (go-ahead!)
      (when (action-enabled? (page-action (current-page)))
        (match shown
          ['outgoing (talk-to-remote! "Pushing…" "Push failed" network-worker push!)]
          ['incoming (talk-to-remote! "Pulling…" "Pull failed" index-worker pull!)])
        (on-change)))

    (define/private (talk-to-remote! activity title worker work)
      (define root (repository-root current))
      (define fail (failing-with title))
      (set! remote-activity activity)
      (run-on worker
              (λ () (work root))
              (λ (_)
                (set! remote-activity #f)
                (refresh!))
              (λ (reason)
                (set! remote-activity #f)
                (fail reason)
                (refresh!))))

    (define/private (commits-page direction)
      (match-define (branch name detached? remote? destination upstream outgoing incoming)
        (repository-branch current))
      (define (listing title verb commits)
        (page direction title #f
              (and (or verb (pair? commits))
                   (action (or verb (format "~a ~a" (if (eq? direction 'outgoing) "Push" "Pull")
                                            (counted (length commits) "commit")))
                           (not remote-activity)))
              (list->vector commits)
              (and (null? commits)
                   (cond
                     [remote-activity remote-activity]
                     [verb "Publishing adds the branch to the remote, it has no new commits"]
                     [(eq? direction 'outgoing) "There is nothing to push"]
                     [else "There is nothing to pull"]))))
      (define (explained title note) (page direction title #f #f (vector) note))
      (match direction
        [_ #:when (not remote?) (explained name "This repository has no remote")]
        [_ #:when detached? (explained name "No branch is checked out")]
        ['outgoing #:when destination (listing (string-append "Push to " destination) #f outgoing)]
        ['outgoing (listing (string-append "Publish " name) "Publish branch" outgoing)]
        ['incoming #:when upstream (listing (string-append "Pull from " upstream) #f incoming)]
        ['incoming (explained name "This branch does not follow a remote branch")]))

    (define/public (current-page)
      (match* (shown selected-diff)
        [((or 'outgoing 'incoming) _) (commits-page shown)]
        [('failure _) (page last-failure (failure-title last-failure) #f #f (failure-rows last-failure) #f)]
        [('diff #f) (page 'nothing #f #f #f (vector) (cond [(not current) problem] [(null? (changes)) "Nothing has changed"] [else #f]))]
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

  (test-case "the first change is selected and its diff is shown"
    (call-with-files '("a" "b")
      (λ ()
        (define model (open-model))
        (check-equal? (names model) '("a" "b"))
        (check-equal? (list (selected-name model) (title model) (texts model)) '("a" "a" ("a"))))))

  (test-case "moving stops at both ends"
    (call-with-files '("a" "b" "c")
      (λ ()
        (define model (open-model))
        (for ([steps '(1 1 1 -1 -1 -1)] [name '("b" "c" "c" "b" "a" "a")])
          (send model move! steps)
          (check-equal? (selected-name model) name))
        (settle! model)
        (check-equal? (title model) "a"))))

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
        (check-equal? (page-note (send model current-page)) "Nothing has changed"))))

  (test-case "without a repository the reason is told"
    (call-with-files '()
      (λ ()
        (define model (open-model))
        (define elsewhere (make-temporary-directory))
        (for ([directory (list elsewhere #f)] [reason '(#rx"not a git repository" #rx"No project is open")])
          (preferences:set 'current-project directory)
          (send model refresh!)
          (settle! model)
          (check-false (send model get-repository))
          (check-regexp-match reason (page-note (send model current-page))))
        (delete-directory elsewhere))))

  (define (staged-files)
    (string-split (git "diff" "--cached" "--name-only") "\n"))
  (define (staged-of model)
    (map change-staged (send model changes)))

  (test-case "toggling stages and unstages, the list shows it at once"
    (call-with-files '("a" "b")
      (λ ()
        (define model (open-model))
        (for ([shown '((all none) (none none))] [staged '(("a") ())])
          (send model toggle! (first (send model changes)))
          (check-equal? (staged-of model) shown)
          (settle! model)
          (check-equal? (staged-of model) shown)
          (check-equal? (staged-files) staged)))))

  (test-case "toggling quickly does not lose a step"
    (call-with-files '("a" "b" "c" "d")
      (λ ()
        (define model (open-model))
        (for ([name '("a" "b" "c" "d" "b")])
          (send model toggle! (findf (λ (changed) (equal? (change-filename changed) name)) (send model changes))))
        (settle! model)
        (check-equal? (staged-files) '("a" "c" "d")))))

  (test-case "a partly staged file is staged completely first"
    (call-with-files '("a")
      (λ ()
        (git "add" "a")
        (display-to-file "more" "a" #:exists 'append)
        (define model (open-model))
        (check-equal? (staged-of model) '(part))
        (check-equal? (send model staged-count) 1)
        (send model toggle! (first (send model changes)))
        (settle! model)
        (check-equal? (staged-of model) '(all)))))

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
        (check-equal? (staged-of model) '(none))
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
        (check-false (offered model))
        (check-equal? (page-note (send model current-page)) "There is nothing to push"))))

  (test-case "pull fetches first, and changes files only when told to go ahead"
    (call-with-clone #:behind '("c")
      (λ ()
        (define model (open-model))
        (send model show-commits! 'incoming)
        (check-false (offered model))
        (settle! model)
        (check-equal? (list (title model) (texts model)) '("Pull from origin/main" ("add c")))
        (check-equal? (offered model) (action "Pull 1 commit" #t))
        (check-equal? (local-subjects) '("add first"))
        (send model go-ahead!)
        (settle! model)
        (check-equal? (local-subjects) '("add c" "add first"))
        (check-equal? (page-note (send model current-page)) "There is nothing to pull"))))

  (test-case "the commits can be asked for before the repository is read"
    (call-with-clone #:ahead '("a")
      (λ ()
        (check-equal? (texts (open-model #:at 'outgoing)) '("add a")))))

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
        (check-equal? (title model) "Push to origin/topic"))))

  (test-case "there is nothing to go ahead with"
    (define (note-of direction)
      (define model (open-model))
      (send model show-commits! direction)
      (settle! model)
      (check-false (offered model))
      (page-note (send model current-page)))
    (call-with-files '()
      (λ () (check-equal? (note-of 'outgoing) "This repository has no remote")))
    (call-with-clone
      (λ ()
        (git "checkout" "-b" "topic" "--no-track")
        (check-equal? (note-of 'incoming) "This branch does not follow a remote branch")
        (git "checkout" "--detach")
        (check-equal? (note-of 'outgoing) "No branch is checked out"))))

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

  (test-case "a fetch that fails late does not replace the file chosen meanwhile"
    (call-with-clone
      (λ ()
        (git "remote" "set-url" "origin" "../missing")
        (display-to-file "new\n" "new")
        (define model (open-model))
        (send model show-commits! 'outgoing)
        (send model move! 1)
        (settle! model)
        (check-equal? (title model) "new")
        (check-equal? (send model get-failure) "Fetch failed"))))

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
        (check-equal? (names model) '()))))

  (test-case "git's reason is shown when discarding fails"
    (call-with-files '("a")
      (λ ()
        (git "add" "a")
        (define model (open-model))
        (display-to-file "" ".git/index.lock")
        (dialogs-during (λ () (send model ask-discard! (first (send model changes))) (settle! model)) #:answer 1)
        (check-equal? (title model) "Discard failed")
        (check-regexp-match #rx"index.lock" (string-join (texts model)))))))
