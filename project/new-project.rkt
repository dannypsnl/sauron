#lang racket/base

(provide new-project%
         (struct-out status))

(require racket/class
         racket/list
         "clone.rkt"
         "home.rkt"
         "templates.rkt")

(struct status (text problem?) #:transparent)

(define new-project%
  (class object%
    (init-field on-change created receive-templates)
    (super-new)

    (field [name ""] [location ""] [templates built-in-templates] [selected (first built-in-templates)])
    (define cancel-clone! #f)
    (define failure #f)

    (define/public (start! new-name new-location)
      (set!-values (name location) (values new-name new-location))
      (select! (first templates))
      (receive-templates (λ (received) (offer! received))))

    (define/private (offer! received)
      (set! templates received)
      (set! selected (or (findf (λ (t) (equal? (template-name t) (template-name selected))) received)
                         (first received)))
      (on-change))

    (define/public (edit! new-name new-location)
      (set!-values (name location) (values new-name new-location))
      (changed!))
    (define/public (select! template)
      (unless cancel-clone!
        (set! selected template)
        (changed!)))
    (define/private (changed!)
      (set! failure #f)
      (on-change))
    (define/public (move! steps)
      (define index (+ (index-of templates selected) steps))
      (select! (list-ref templates (max 0 (min index (sub1 (length templates)))))))

    (define/private (target) (build-path (expand-home location) name))
    (define/public (creating?) (and cancel-clone! #t))
    (define/public (ready?) (not (or cancel-clone! (target-problem name location))))
    (define/public (current-status)
      (define problem (and (not cancel-clone!) (target-problem name location)))
      (cond
        [cancel-clone! (status (format "Creating ~a…" (abbreviate-home (target))) #f)]
        [problem (status problem (not (string=? name "")))]
        [failure (status failure #t)]
        [else (status (format "Creates ~a" (abbreviate-home (target))) #f)]))

    (define/public (create!)
      (when (ready?)
        (define folder (target))
        (set! failure #f)
        (set! cancel-clone!
              (start-clone (template-repository selected) folder
                           (λ (reason)
                             (set! cancel-clone! #f)
                             (set! failure reason)
                             (on-change)
                             (unless reason (created folder)))))
        (on-change)))
    (define/public (cancel!)
      (when cancel-clone!
        (cancel-clone!)
        (set! cancel-clone! #f)
        (on-change)))))

(module+ test
  (require rackunit
           (only-in racket/gui/base sleep/yield)
           "test-support.rkt")

  (define (call-with-new-project use)
    (call-with-template
     (λ (folder repository)
       (define repo (path->string (build-path folder "two words")))
       (make-directory repo)
       (define created '())
       (define form
         (new new-project% [on-change void]
              [created (λ (project) (set! created (cons project created)))]
              [receive-templates
               (λ (receive) (receive (list (template "broken" "Cannot be cloned" "/nowhere")
                                           (template "local" "From this computer" repository))))]))
       (send form start! "" repo)
       (use form repo (λ () created)))))
  (define (text form) (status-text (send form current-status)))
  (define (wait-for-clone form) (check-true (eventually? (λ () (not (send form creating?))))))

  (test-case "a project is created from the selected template"
    (call-with-new-project
     (λ (form repo created)
       (check-equal? (send form current-status) (status "Enter a name" #f))
       (send form edit! "my app" repo)
       (check-equal? (text form) (format "Creates ~a/my app" repo))
       (send form move! 1)
       (send form create!)
       (check-equal? (text form) (format "Creating ~a/my app…" repo))
       (check-false (send form ready?))
       (wait-for-clone form)
       (check-equal? (created) (list (build-path repo "my app")))
       (check-true (file-exists? (build-path repo "my app" "main.rkt"))))))

  (test-case "git's reason is shown until something is changed"
    (call-with-new-project
     (λ (form repo created)
       (send form edit! "my app" repo)
       (send form create!)
       (wait-for-clone form)
       (check-regexp-match #rx"nowhere" (text form))
       (check-true (send form ready?))
       (check-equal? (list (created) (directory-list repo)) '(() ()))
       (send form edit! "another" repo)
       (check-equal? (text form) (format "Creates ~a/another" repo)))))

  (test-case "a cancelled project leaves nothing behind"
    (call-with-new-project
     (λ (form repo created)
       (send form edit! "my app" repo)
       (send form move! 1)
       (send form create!)
       (send form cancel!)
       (sleep/yield 0.1)
       (check-equal? (list (created) (directory-list repo)) '(() ())))))

  (test-case "the selected template stays selected when the online list arrives"
    (define arrive! #f)
    (define form (new new-project% [on-change void] [created void]
                      [receive-templates (λ (receive) (set! arrive! receive))]))
    (send form start! "" "~")
    (send form move! 2)
    (define chosen (get-field selected form))
    (arrive! (cons (template "new" "" "") built-in-templates))
    (check-equal? (get-field selected form) chosen)
    (arrive! (list (template "new" "" "")))
    (check-equal? (template-name (get-field selected form)) "new")))
