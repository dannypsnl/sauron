#lang racket/gui

(provide model%
         (struct-out page))

(require framework/preferences
         sauron/version-control/repository
         sauron/version-control/parse-git
         sauron/version-control/diff)

(struct page (key title detail action rows note) #:transparent)
(struct failure (title rows))

(define model%
  (class object%
    (init-field post on-change)
    (super-new)

    (define current #f)
    (define problem "Reading the repository…")
    (define selected #f)
    (define selected-diff #f)
    (define shown 'diff)
    (define steps-taken 0)
    (define last-failure #f)
    (define local-activity #f)
    (define closed? #f)
    (define unfinished 0)
    (define latest-refresh #f)
    (define latest-diff #f)

    (define/public (get-repository) current)
    (define/public (get-problem) problem)
    (define/public (get-selected) selected)
    (define/public (get-activity) local-activity)
    (define/public (get-failure) (and last-failure (failure-title last-failure)))
    (define/public (idle?) (zero? unfinished))
    (define/public (close!) (set! closed? #t))
    (define/public (changes) (if current (repository-changes current) '()))

    (define (start-worker)
      (thread (λ () (let loop () ((thread-receive)) (loop)))))
    (define index-worker (start-worker))
    (define diff-worker (start-worker))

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
                 (unless closed?
                   (deliver)
                   (on-change)))))))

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
      (set! problem reason))

    (define/private (show-repository! answer)
      (unless (and current (equal? (repository-root current) (repository-root answer)))
        (set! selected #f)
        (set! selected-diff #f)
        (set! shown 'diff))
      (define position (index-of (changes) selected))
      (set! current answer)
      (set! selected (reselected (repository-changes answer) position))
      (read-selected!))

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

    (define/public (current-page)
      (match* (shown selected-diff)
        [('failure _) (page last-failure (failure-title last-failure) #f #f (failure-rows last-failure) #f)]
        [('diff #f) (page 'nothing #f #f #f (vector) (and current (null? (changes)) "Nothing has changed"))]
        [('diff (cons (change _ _ filename renamed-from) (diff lines note)))
         (page filename filename renamed-from #f lines note)]))))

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
  (define (open-model #:on-change [on-change void])
    (define model
      (new model% [post (λ (thunk) (async-channel-put posted thunk))] [on-change on-change]))
    (send model refresh!)
    (settle! model)
    model)

  (define (names model) (map change-filename (send model changes)))
  (define (selected-name model) (change-filename (send model get-selected)))
  (define (select-file! model name)
    (send model select! (findf (λ (changed) (equal? (change-filename changed) name)) (send model changes))))
  (define (title model) (page-title (send model current-page)))
  (define (texts model)
    (for/list ([row (page-rows (send model current-page))]) (diff-line-text row)))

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

  (test-case "nothing is shown after closing"
    (call-with-files '("a")
      (λ ()
        (define notified 0)
        (define model (open-model #:on-change (λ () (set! notified (add1 notified)))))
        (send model refresh!)
        (send model close!)
        (define before notified)
        (settle! model)
        (check-equal? notified before))))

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
          (check-regexp-match reason (send model get-problem)))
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
        (check-equal? (title model) "a")))))
