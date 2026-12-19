#lang racket/gui

(provide model%
         (struct-out page))

(require framework/preferences
         sauron/version-control/repository
         sauron/version-control/parse-git
         sauron/version-control/diff)

(struct page (key title detail action rows note) #:transparent)

(define model%
  (class object%
    (init-field post on-change)
    (super-new)

    (define current #f)
    (define problem "Reading the repository…")
    (define selected #f)
    (define selected-diff #f)
    (define closed? #f)
    (define unfinished 0)
    (define latest-refresh #f)
    (define latest-diff #f)

    (define/public (get-repository) current)
    (define/public (get-problem) problem)
    (define/public (get-selected) selected)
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
        (set! selected-diff #f))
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
      (unless (equal? changed selected)
        (set! selected changed)
        (read-selected!))
      (on-change))

    (define/public (move! steps)
      (define listed (changes))
      (unless (null? listed)
        (define target (+ steps (or (index-of listed selected) 0)))
        (select! (list-ref listed (max 0 (min target (sub1 (length listed))))))))

    (define/public (current-page)
      (match selected-diff
        [#f (page 'nothing #f #f #f (vector) (and current (null? (changes)) "Nothing has changed"))]
        [(cons (change _ _ filename renamed-from) (diff lines note))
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
        (delete-directory elsewhere)))))
