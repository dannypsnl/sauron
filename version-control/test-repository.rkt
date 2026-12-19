#lang racket/gui

(provide git
         call-with-repository)

(require framework)

(define (git . arguments)
  (define output (open-output-string))
  (parameterize ([current-output-port output]
                 [current-error-port output])
    (unless (apply system* (find-executable-path "git") arguments)
      (error 'git "~a: ~a" arguments (get-output-string output))))
  (get-output-string output))

(define (call-with-repository use)
  (define repository (make-temporary-file "sauron~a" 'directory))
  (parameterize ([current-directory repository]
                 [current-environment-variables
                  (environment-variables-copy (current-environment-variables))]
                 [preferences:low-level-get-preference (λ (name [default (λ () #f)]) (default))]
                 [preferences:low-level-put-preferences void]
                 [preferences:current-layer (preferences:new-layer (preferences:current-layer))])
    (preferences:set-default 'current-project repository path-string?)
    (unless (equal? (preferences:get 'current-project) repository)
      (error 'call-with-repository "refusing to run git outside of the temporary repository"))
    (putenv "GIT_CONFIG_GLOBAL" (path->string (build-path repository ".git" "isolated-config")))
    (putenv "GIT_CONFIG_NOSYSTEM" "1")
    (git "init")
    (git "config" "--global" "user.name" "sauron")
    (git "config" "--global" "user.email" "sauron@example.com")
    (dynamic-wind
     void
     use
     (λ () (delete-directory/files repository)))))
