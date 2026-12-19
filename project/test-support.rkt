#lang racket/base
(provide call-with-test-preferences
         call-with-folder)
(require racket/file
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
