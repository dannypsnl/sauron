#lang racket/base
(provide call-with-test-preferences
         call-with-folder
         call-with-template
         eventually?)
(require racket/file
         racket/gui/base
         racket/system
         framework/preferences)

(define (call-with-test-preferences use
                                    #:workspaces [workspaces '()]
                                    #:current-project [current-project #f])
  (parameterize ([preferences:low-level-get-preference (λ (name [default (λ () #f)]) (default))]
                 [preferences:low-level-put-preferences void]
                 [preferences:current-layer (preferences:new-layer (preferences:current-layer))])
    (preferences:set-default 'files-viewer:workspaces workspaces list?)
    (preferences:set-default 'sauron:recent-projects '() list?)
    (preferences:set-default 'current-project current-project (λ (v) (or (not v) (path-string? v))))
    (unless (and (equal? (preferences:get 'files-viewer:workspaces) workspaces)
                 (equal? (preferences:get 'sauron:recent-projects) '())
                 (equal? (preferences:get 'current-project) current-project))
      (error 'call-with-test-preferences "refusing to use the preferences of the user"))
    (use)))

(define (call-with-folder use)
  (define folder (make-temporary-directory "sauron~a"))
  (dynamic-wind
   void
   (λ () (use folder))
   (λ () (delete-directory/files folder))))

(define (call-with-template use)
  (call-with-folder
   (λ (folder)
     (parameterize ([current-environment-variables
                     (environment-variables-copy (current-environment-variables))])
       (define template (build-path folder "it's a \"template\" 範本"))
       (make-directory template)
       (putenv "GIT_CONFIG_GLOBAL" (path->string (build-path folder "isolated-config")))
       (putenv "GIT_CONFIG_NOSYSTEM" "1")
       (define (git . arguments)
         (unless (parameterize ([current-directory template])
                   (apply system* (find-executable-path "git") arguments))
           (error 'git "~a" arguments)))
       (git "init" "--quiet")
       (display-to-file "#lang racket/base" (build-path template "main.rkt"))
       (git "add" ".")
       (git "-c" "user.name=sauron" "-c" "user.email=sauron@example.com"
            "commit" "--quiet" "-m" "first")
       (use folder (path->string template))))))

(define (eventually? holds?)
  (for/or ([_ 500])
    (or (holds?)
        (begin (sleep/yield 0.01) #f))))
