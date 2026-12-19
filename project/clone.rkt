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

(module+ test
  (require racket/list
           racket/match
           racket/port
           racket/system
           rackunit
           "test-support.rkt")

  (define (clone-and-wait repository target)
    (define reason 'running)
    (start-clone repository target (λ (r) (set! reason r)))
    (check-true (eventually? (λ () (not (eq? reason 'running)))))
    reason)
  (define (names folder) (map path->string (directory-list folder)))

  (for ([location-name '("repo" "two words" "it's \"quoted\"" "$(touch injected)" "專案")]
        [name '("my-app" "my app" "it's" "-rf" "測試")])
    (test-case (format "a project is created: ~a in ~a" name location-name)
      (call-with-template
       (λ (folder template)
         (define location (build-path folder location-name))
         (make-directory location)
         (check-false (target-problem name (path->string location)))
         (check-false (clone-and-wait template (build-path location name)))
         (check-equal? (names location) (list name))
         (check-equal? (names (build-path location name)) '("main.rkt"))
         (check-false (member "injected" (names folder)))))))

  (test-case "a failed clone gives git's reason and leaves nothing behind"
    (call-with-template
     (λ (folder _template)
       (define before (names folder))
       (check-regexp-match #rx"does not exist" (clone-and-wait "/nowhere" (build-path folder "app")))
       (check-equal? (names folder) before))))

  (test-case "a folder that appears during the clone is kept"
    (call-with-template
     (λ (folder template)
       (define target (build-path folder "app"))
       (define reason 'running)
       (start-clone template target (λ (r) (set! reason r)))
       (make-directory target)
       (display-to-file "mine" (build-path target "mine.txt"))
       (define before (names folder))
       (check-true (eventually? (λ () (string? reason))))
       (check-equal? (names target) '("mine.txt"))
       (check-equal? (names folder) (filter-not (λ (n) (string-prefix? n ".sauron")) before)))))

  (define (process-running? id)
    (parameterize ([current-output-port (open-output-nowhere)])
      (system* "/bin/ps" "-p" id)))
  (define (call-with-git-that-hangs use)
    (call-with-folder
     (λ (folder)
       (define fake-git (build-path folder "bin" "git"))
       (make-directory (build-path folder "bin"))
       (display-to-file "#!/bin/sh\nfor last; do :; done\nmkdir \"$last\"\n/bin/sleep 60 &\necho $! > \"$last/child\"\nwait\n"
                        fake-git)
       (file-or-directory-permissions fake-git #o755)
       (parameterize ([current-environment-variables
                       (environment-variables-copy (current-environment-variables))])
         (putenv "PATH" (format "~a:/usr/bin:/bin" (build-path folder "bin")))
         (use folder)))))

  (test-case "cancelling stops git and leaves nothing behind"
    (call-with-git-that-hangs
     (λ (folder)
       (define location (build-path folder "repo"))
       (make-directory location)
       (define finished? #f)
       (define cancel (start-clone "template" (build-path location "app") (λ (_) (set! finished? #t))))
       (define (child)
         (match (names location)
           [(list workshop)
            (define file (build-path location workshop "clone" "child"))
            (and (file-exists? file)
                 (non-empty-string? (string-trim (file->string file)))
                 (string-trim (file->string file)))]
           [_ #f]))
       (define started (eventually? child))
       (check-pred string? started)
       (cancel)
       (check-equal? (names location) '())
       (sleep/yield 0.05)
       (check-false finished?)
       (check-true (eventually? (λ () (not (process-running? started)))))
       (cancel))))

  (test-case "a location that cannot be written to"
    (call-with-template
     (λ (folder template)
       (define location (build-path folder "read-only"))
       (make-directory location)
       (file-or-directory-permissions location #o555)
       (check-pred string? (clone-and-wait template (build-path location "app")))
       (file-or-directory-permissions location #o755)
       (check-equal? (names location) '()))))

  (test-case "names and locations that cannot be used"
    (call-with-folder
     (λ (folder)
       (define location (path->string folder))
       (make-directory (build-path folder "taken"))
       (display-to-file "" (build-path folder "file"))
       (check-equal? (target-problem "" location) "Enter a name")
       (for ([name '("a/b" "." ".." "a\u0000")])
         (check-regexp-match #rx"can't be used" (target-problem name location)))
       (for ([name '("taken" "file")])
         (check-regexp-match #rx"already exists" (target-problem name location)))
       (check-equal? (target-problem "app" "") "Enter a location")
       (check-regexp-match #rx"full path" (target-problem "app" "repo"))
       (check-equal? (target-problem "app" "/nowhere/else") "/nowhere/else doesn't exist")
       (check-false (target-problem "app" "~"))
       (check-false (target-problem "app" location))))))
