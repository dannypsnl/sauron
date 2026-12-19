#lang racket/gui

(provide git
         call-with-repository
         call-with-clone
         call-with-conflict
         commit-file
         (struct-out dialog)
         dialogs-during)

(require framework
         sauron/version-control/dialog)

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
                 [preferences:current-layer (preferences:new-layer (preferences:current-layer))]
                 [current-message-box (λ arguments (error 'dialog "unexpected: ~s" arguments))])
    (preferences:set-default 'current-project repository (or/c #f path-string?))
    (unless (equal? (preferences:get 'current-project) repository)
      (error 'call-with-repository "refusing to run git outside of the temporary repository"))
    (putenv "GIT_CONFIG_GLOBAL" (path->string (build-path repository ".git" "isolated-config")))
    (putenv "GIT_CONFIG_NOSYSTEM" "1")
    (putenv "LC_ALL" "C")
    (git "init")
    (git "config" "--global" "user.name" "sauron")
    (git "config" "--global" "user.email" "sauron@example.com")
    (dynamic-wind
     void
     use
     (λ () (delete-directory/files repository)))))

(define (commit-file name)
  (display-to-file name name)
  (git "add" name)
  (git "commit" "-m" (string-append "add " name)))

(define (call-with-clone #:ahead [ahead '()] #:behind [behind '()] use)
  (call-with-repository
   (λ ()
     (git "config" "--global" "init.defaultBranch" "main")
     (git "init" "--bare" "remote")
     (git "clone" "remote" "colleague")
     (git "clone" "remote" "mine")
     (define-values (colleague mine) (values (build-path (current-directory) "colleague")
                                             (build-path (current-directory) "mine")))
     (parameterize ([current-directory colleague])
       (commit-file "first")
       (git "push" "origin" "main"))
     (parameterize ([current-directory mine])
       (git "pull"))
     (parameterize ([current-directory colleague])
       (for-each commit-file behind)
       (git "push" "origin" "main"))
     (preferences:set 'current-project mine)
     (parameterize ([current-directory mine])
       (for-each commit-file ahead)
       (use)))))

(define (call-with-conflict use)
  (call-with-repository
   (λ ()
     (git "commit" "--allow-empty" "-m" "first")
     (for ([side '("theirs" "ours")])
       (git "checkout" "-b" side (git-root-commit))
       (display-to-file side "both.txt")
       (git "add" "both.txt")
       (git "commit" "-m" side))
     (with-handlers ([exn:fail? void])
       (git "merge" "theirs"))
     (use))))
(define (git-root-commit)
  (string-trim (git "rev-list" "--max-parents=0" "HEAD")))

(struct dialog (title message buttons style) #:transparent)

(define (dialogs-during use #:answer [answer #f])
  (define shown '())
  (parameterize ([current-message-box
                  (λ (title message button1 button2 button3 parent style)
                    (set! shown (cons (dialog title message (list button1 button2 button3) style) shown))
                    answer)])
    (use))
  (reverse shown))
