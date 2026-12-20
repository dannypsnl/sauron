#lang racket/base

(provide switcher%)

(require racket/class
         racket/list
         framework/preferences
         "filter.rkt"
         "home.rkt"
         "projects.rkt")

(define switcher%
  (class object%
    (init-field on-change)
    (super-new)

    (field [found '()] [selected #f] [typed ""] [missing #f])
    (define projects '())

    (define/public (start!)
      (set! projects (known-projects))
      (filter! ""))

    (define/public (filter! text)
      (set! typed text)
      (find!)
      (select! (and (pair? found) (first found))))

    (define/private (find!)
      (set! found (matching typed projects project-name (λ (p) (abbreviate-home (project-path p))))))

    (define/public (select! project)
      (set! selected project)
      (set! missing #f)
      (on-change))

    (define/public (move! steps)
      (when selected
        (define index (+ (index-of found selected) steps))
        (select! (list-ref found (max 0 (min index (sub1 (length found))))))))

    (define/public (remove! project)
      (remove-project! (project-path project)))

    (define (projects-changed! _key workspaces)
      (define index (and selected (index-of found selected)))
      (define (selected? p) (equal? (project-path p) (project-path selected)))
      (set! projects (known-projects workspaces))
      (find!)
      (select! (and (pair? found)
                    (or (and selected (findf selected? found))
                        (list-ref found (min (or index 0) (sub1 (length found))))))))
    (preferences:add-callback 'files-viewer:workspaces projects-changed! #t)

    (define/public (choose! project open)
      (cond
        [(directory-exists? (project-path project)) (open (project-path project))]
        [else
         (select! project)
         (set! missing project)
         (on-change)]))))

(module+ test
  (require rackunit
           "test-support.rkt")

  (define app-in-work '("app" "/work/app"))
  (define app-in-play '("app" "/play/app"))
  (define last-app '("last" "/last"))
  (define (call-with-switcher workspaces use)
    (call-with-test-preferences
     #:workspaces workspaces
     (λ ()
       (define switcher (new switcher% [on-change void]))
       (send switcher start!)
       (use switcher))))
  (define (paths switcher) (map project-path (get-field found switcher)))
  (define (selected switcher)
    (define p (get-field selected switcher))
    (and p (project-path p)))

  (test-case "typing selects the first match, moving stops at the ends"
    (call-with-switcher (list app-in-work '("raco-mod" "/repo/raco-mod") app-in-play)
      (λ (switcher)
        (send switcher filter! "ap")
        (check-equal? (paths switcher) '("/work/app" "/play/app"))
        (check-equal? (selected switcher) "/work/app")
        (send switcher move! 1)
        (send switcher move! 1)
        (check-equal? (selected switcher) "/play/app")
        (send switcher filter! "nothing")
        (send switcher move! 1)
        (check-false (selected switcher)))))

  (test-case "the chosen project is removed, not the one with the same name"
    (call-with-switcher (list app-in-work app-in-play last-app)
      (λ (switcher)
        (send switcher move! 1)
        (send switcher remove! (get-field selected switcher))
        (check-equal? (paths switcher) '("/work/app" "/last"))
        (check-equal? (selected switcher) "/last")
        (send switcher remove! (get-field selected switcher))
        (check-equal? (selected switcher) "/work/app")
        (send switcher remove! (get-field selected switcher))
        (check-false (selected switcher)))))

  (test-case "the selection stays on its project when the list changes elsewhere"
    (call-with-switcher (list app-in-work app-in-play)
      (λ (switcher)
        (send switcher move! 1)
        (preferences:set 'files-viewer:workspaces (list last-app app-in-work app-in-play))
        (check-equal? (selected switcher) "/play/app"))))

  (test-case "a project without its folder is reported and kept"
    (call-with-switcher (list app-in-work)
      (λ (switcher)
        (send switcher choose! (get-field selected switcher) (λ (_) (fail "opened")))
        (check-equal? (project-path (get-field missing switcher)) "/work/app")
        (check-equal? (paths switcher) '("/work/app"))
        (send switcher filter! "a")
        (check-false (get-field missing switcher))))))
