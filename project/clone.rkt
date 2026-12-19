#lang racket/base
(provide target-problem
         start-clone)
(require racket/class
         racket/file
         racket/gui/base
         racket/string
         "home.rkt")

(define (target-problem name location)
  (define folder (expand-home location))
  (cond
    [(string=? name "") "Enter a name"]
    [(not (valid-name? name)) (format "“~a” can't be used as a folder name" name)]
    [(string=? location "") "Enter a location"]
    [(not (and (path-string? folder) (absolute-path? folder)))
     "Enter the full path of the location, like ~/repo"]
    [(not (directory-exists? folder)) (format "~a doesn't exist" location)]
    [(occupied? (build-path folder name))
     (format "~a already exists" (abbreviate-home (build-path folder name)))]
    [else #f]))

(define (valid-name? name)
  (with-handlers ([exn:fail:contract? (λ (_) #f)])
    (path? (string->path-element name))))

(define (occupied? path)
  (or (file-exists? path) (directory-exists? path) (link-exists? path)))

(define (start-clone repository target finished)
  (define-values (location _name _must-be-dir?) (split-path target))
  (define (finish-later reason)
    (queue-callback (λ () (finished reason))))
  (with-handlers ([exn:fail? (λ (e)
                               (finish-later (exn-message e))
                               void)])
    (define workshop (make-temporary-directory ".sauron~a" #:base-dir location))
    (define clone (build-path workshop "clone"))
    (define log (build-path workshop "log"))
    (define git (run-git repository clone log))
    (define running? #t)

    (define (place!)
      (cond
        [(zero? (subprocess-status git))
         (delete-directory/files (build-path clone ".git"))
         (rename-file-or-directory clone target)
         #f]
        [else (git-reason log)]))
    (define (finish!)
      (when running?
        (set! running? #f)
        (define reason (with-handlers ([exn:fail? exn-message]) (place!)))
        (delete-directory/files workshop)
        (finished reason)))
    (define (cancel!)
      (when running?
        (set! running? #f)
        (subprocess-kill git #t)
        (subprocess-wait git)
        (delete-directory/files workshop)))

    (thread (λ ()
              (subprocess-wait git)
              (queue-callback finish!)))
    cancel!))

(define (run-git repository clone log)
  (define program
    (or (find-executable-path "git") (error "git is not installed")))
  (define environment (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! environment #"GIT_TERMINAL_PROMPT" #"0")
  (environment-variables-set! environment #"GIT_ASKPASS" #"")
  (call-with-output-file log
    (λ (log-port)
      (define-values (git _output input _errors)
        (parameterize ([current-environment-variables environment]
                       [subprocess-group-enabled #t])
          (subprocess log-port #f 'stdout program
                      "-c" "credential.helper=" "clone" "--quiet" "--depth" "1" "--" repository clone)))
      (close-output-port input)
      git)))

(define (git-reason log)
  (define reason (string-trim (file->string log)))
  (if (string=? reason "") "git could not clone the template" reason))
