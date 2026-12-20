#lang racket/base
(provide (struct-out project)
         known-projects
         current-project?
         project-title
         add-project!
         remove-project!
         rename-project!
         track-recent-projects!)
(require racket/list
         framework/preferences
         "workspaces.rkt"
         "../path/util.rkt")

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
  (previous-before-current
   (sort (remove-duplicates projects #:key key) < #:key (λ (p) (hash-ref ages (key p) 0)))))

(define (current-project? p)
  (equal? (folder-key (project-path p)) (folder-key (preferences:get 'current-project))))

(define (project-title path)
  (define index (workspace-index path))
  (if index
      (first (list-ref (get-workspaces) index))
      (basename (simplify-path (path->complete-path path)))))

(define (previous-before-current projects)
  (define-values (current others) (partition current-project? projects))
  (if (empty? others)
      current
      (cons (first others) (append current (rest others)))))

(define (add-project! path)
  (void (add-workspace! path)))

(define (remove-project! path)
  (remove-workspace! path)
  (preferences:set recent-key (filter workspace-index (recent-folders))))

(define (rename-project! path name)
  (rename-workspace! path name))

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

  (test-case "the previous project comes first, then the current one and the others by recent use"
    (call-with-test-preferences
     #:workspaces workspaces
     (λ ()
       (track-recent-projects!)
       (check-equal? (paths) '("/repo/sauron" "/work/app" "/play/app/"))
       (switch-to! "/repo/sauron")
       (switch-to! "/play/app")
       (check-equal? (paths) '("/repo/sauron" "/play/app/" "/work/app"))
       (switch-to! "/repo/sauron")
       (check-equal? (paths) '("/play/app/" "/repo/sauron" "/work/app")))))

  (test-case "folders that are not projects are not remembered"
    (call-with-test-preferences
     #:workspaces workspaces
     (λ ()
       (track-recent-projects!)
       (switch-to! "/elsewhere")
       (switch-to! #f)
       (check-equal? (preferences:get recent-key) '()))))

  (test-case "the only project is listed, even when it is the current one"
    (call-with-test-preferences
     #:workspaces '(("app" "/work/app"))
     #:current-project "/work/app"
     (λ () (check-equal? (paths) '("/work/app")))))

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
