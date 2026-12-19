#lang racket/base
(provide (struct-out project)
         known-projects
         previous-project
         add-project!
         remove-project!
         track-recent-projects!)
(require racket/list
         framework/preferences
         "workspaces.rkt")

(struct project (name path missing?) #:transparent)

(define recent-key 'sauron:recent-projects)

(define (recent-folders)
  (unless (preferences:default-set? recent-key)
    (preferences:set-default recent-key '() list?))
  (preferences:get recent-key))

(define (known-projects [workspaces (get-workspaces)])
  (define ages
    (for/hash ([folder (in-list (reverse (recent-folders)))]
               [recency (in-naturals 1)])
      (values (folder-key folder) (- recency))))
  (define projects
    (for/list ([workspace (in-list workspaces)]
               #:when (folder-key (second workspace)))
      (define path (second workspace))
      (project (first workspace) path (not (directory-exists? path)))))
  (define (key p) (folder-key (project-path p)))
  (sort (remove-duplicates projects #:key key) < #:key (λ (p) (hash-ref ages (key p) 0))))

(define (previous-project projects)
  (define current (folder-key (preferences:get 'current-project)))
  (or (findf (λ (p) (not (equal? (folder-key (project-path p)) current))) projects)
      (and (pair? projects) (first projects))))

(define (add-project! path)
  (void (add-workspace! path)))

(define (remove-project! path)
  (remove-workspace! path)
  (preferences:set recent-key (filter workspace-index (recent-folders))))

(define (track-recent-projects!)
  (define (remember! path)
    (define folder (path->string (folder-key path)))
    (preferences:set recent-key (cons folder (remove folder (recent-folders)))))
  (void
   (preferences:add-callback
    'current-project
    (λ (_ path)
      (when (and path (workspace-index path))
        (remember! path))))))

(module+ test
  (require rackunit
           "test-support.rkt")

  (define workspaces '(("sauron" "/repo/sauron") ("app" "/work/app") ("app" "/play/app/")))
  (define (paths) (map project-path (known-projects)))
  (define (switch-to! path) (preferences:set 'current-project path))
  (define (previous) (project-path (previous-project (known-projects))))

  (test-case "the most recently used project comes first, the previous one is preselected"
    (call-with-test-preferences
     #:workspaces workspaces
     (λ ()
       (track-recent-projects!)
       (check-equal? (paths) '("/repo/sauron" "/work/app" "/play/app/"))
       (check-equal? (previous) "/repo/sauron")
       (switch-to! "/repo/sauron")
       (switch-to! "/play/app")
       (check-equal? (paths) '("/play/app/" "/repo/sauron" "/work/app"))
       (check-equal? (previous) "/repo/sauron")
       (switch-to! (previous))
       (check-equal? (previous) "/play/app/"))))

  (test-case "folders that are not projects are not remembered"
    (call-with-test-preferences
     #:workspaces workspaces
     (λ ()
       (track-recent-projects!)
       (switch-to! "/elsewhere")
       (switch-to! #f)
       (check-equal? (preferences:get recent-key) '())
       (check-equal? (previous) "/repo/sauron"))))

  (test-case "the only project is preselected, even when it is the current one"
    (call-with-test-preferences
     #:workspaces '(("app" "/work/app"))
     #:current-project "/work/app"
     (λ ()
       (check-equal? (previous) "/work/app")
       (check-false (previous-project '())))))

  (test-case "removing a project forgets it and keeps its folder"
    (call-with-folder
     (λ (folder)
       (call-with-test-preferences
        #:workspaces (list (list "app" "/work/app"))
        (λ ()
          (track-recent-projects!)
          (add-project! folder)
          (check-false (project-missing? (second (known-projects))))
          (switch-to! (path->string folder))
          (remove-project! folder)
          (check-equal? (paths) '("/work/app"))
          (check-equal? (preferences:get recent-key) '())
          (check-true (directory-exists? folder)))))))

  (test-case "a project listed twice is shown once, an entry without a folder is not shown"
    (call-with-test-preferences
     #:workspaces '(("app" "/work/app") ("same" "/work/app/") ("broken" ""))
     (λ ()
       (check-equal? (map project-name (known-projects)) '("app"))
       (check-true (project-missing? (first (known-projects))))))))
