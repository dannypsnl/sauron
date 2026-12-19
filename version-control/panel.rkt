#lang racket/gui

(require framework
         sauron/theme
         sauron/cmd/execute
         sauron/version-control/parse-git
         sauron/log)

(provide version-control%)
(define version-control%
  (class panel:vertical-dragable%
    (super-new)

    ;;; commit editor
    (define editor-canvas (new themed-editor-canvas%
                            [parent this]
                            [style '(no-hscroll)]))
    (define commit-editor%
      (class racket:text%
        (super-new)
        (inherit get-text
                 erase)

        (define/override (on-char e)
          (match (send e get-key-code)
            [#\return #:when (send e get-meta-down)
             (run (list "git" "commit" "-m" (get-text)))
             (erase)
             ;;; after commit, we need to refresh files
             ; it's ok to commit without any ready files, in this case, all files be removed and added back later
             (for ([f (send files-zone get-children)])
               (send files-zone delete-child f))
             (update-status)]
            [else (super on-char e)]))))
    (define commit-message-editor (new commit-editor%))
    (send editor-canvas set-editor commit-message-editor)

    ;;; ready/changes zone
    (define zone (new panel:vertical-dragable% [parent this]))
    (send this set-percentages (list 1/3 2/3))
    (define button-zone (new horizontal-panel% [parent zone]))
    (define files-zone (new group-box-panel% [parent zone]
                         [label "files"]
                         [alignment '(left top)]))
    (send zone set-percentages (list 1/10 9/10))

    (new button% [parent button-zone]
      [label "select all"]
      [callback
       (λ (btn event)
         (for ([file-obj (send files-zone get-children)])
           (send file-obj add-to-ready)))])
    (new button% [parent button-zone]
      [label "unselect all"]
      [callback
       (λ (btn event)
         (for ([file-obj (send files-zone get-children)])
           (send file-obj remove-from-ready)))])
    (new button% [parent button-zone]
      [label "clean up"]
      [callback
       (λ (btn event)
         (run '("git" "reset" "--hard"))
         (run '("git" "clean" "-fd"))
         (for ([f (send files-zone get-children)])
           (send files-zone delete-child f)))])

    (define/public (update-status)
      ; show current status one file one line
      (run '("git" "status" "--short" "--untracked-files=all" "-z")
           (λ (out in err)
             (for ([output (string-split (port->string out) "\0")])
               (define-values (kind filename) (parse-git-output output))
               (new file-object% [parent files-zone]
                 [filename filename]
                 [λ-add-to-ready
                  (λ (this filename)
                    (log:debug "add ~a to ready" filename)
                    (run (list "git" "add" (build-path (preferences:get 'current-project) filename))))]
                 [λ-remove-from-ready
                  (λ (this filename)
                    (log:debug "remove ~a from ready" filename)
                    (run (list "git" "reset" "HEAD" (build-path (preferences:get 'current-project) filename))))]
                 [status kind])))))

    ;;; init
    (update-status)))

(define file-object%
  (class horizontal-panel%
    (init-field filename
                λ-add-to-ready
                λ-remove-from-ready
                status)
    (super-new [alignment '(left top)])

    (define/public (update-by-checkbox check-box)
      (if (send check-box get-value)
          (λ-add-to-ready this filename)
          (λ-remove-from-ready this filename)))

    (define check-box
      (new check-box% [parent this]
        [label filename]
        [value (match status
                 ['ready #t]
                 ['changes #f])]
        [callback
         (λ (check-box event)
           (update-by-checkbox check-box))]))

    (define/public (add-to-ready)
      (send check-box set-value #t)
      (update-by-checkbox check-box))
    (define/public (remove-from-ready)
      (send check-box set-value #f)
      (update-by-checkbox check-box))))

(module+ main
  (require racket/runtime-path)

  (define-runtime-path testing-dir ".")
  (unless (directory-exists? testing-dir)
    (error 'file "no such dir"))

  (preferences:set-default 'current-project testing-dir path-string?)
  (define test-frame (new frame%
                       [label "Version Control Panel"]
                       [width 300]
                       [height 600]))

  (define vc
    (new version-control%
      [parent test-frame]))

  (send test-frame center)
  (send test-frame show #t))

(module+ test
  (require rackunit)

  (test-case "file-object will be add to ready if clicked"
    (define frame (new frame% [label "test"]))
    (define ready-fo (new file-object% [parent frame]
                       [filename ""]
                       [λ-add-to-ready (λ (a b) (void))]
                       [λ-remove-from-ready (λ (a b) (error 'remove))]
                       [status 'ready]))
    (send ready-fo add-to-ready))
  (test-case "file-object will be remove from ready if not clicked"
    (define frame (new frame% [label "test"]))
    (define ready-fo (new file-object% [parent frame]
                       [filename ""]
                       [λ-add-to-ready (λ (a b) (error 'remove))]
                       [λ-remove-from-ready (λ (a b) (void))]
                       [status 'ready]))
    (send ready-fo remove-from-ready))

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
       (λ () (use (λ () (new version-control% [parent (new frame% [label "test"])]))))
       (λ () (delete-directory/files repository)))))

  (define (files-in panel)
    (if (is-a? panel file-object%)
        (list panel)
        (append-map files-in
                    (if (is-a? panel area-container<%>) (send panel get-children) '()))))

  (define (commit-with panel message)
    (define editor (send (first (send panel get-children)) get-editor))
    (send editor insert message)
    (send editor on-char (new key-event% [key-code #\return] [meta-down #t])))

  (for ([message '("don't panic"
                   "'; touch injected; '"
                   "$(touch injected) `touch injected` \"quoted\" 中文\n\nsecond paragraph"
                   "-m starts with a dash")])
    (test-case (format "the commit message is kept as typed: ~s" message)
      (call-with-repository
       (λ (open-panel)
         (display-to-file "" "a.txt")
         (git "add" "a.txt")
         (commit-with (open-panel) message)
         (check-equal? (string-trim (git "log" "--format=%B")) message)
         (check-false (file-exists? "injected"))))))

  (for ([name '("plain.txt" "two words.txt" "it's.txt" "中文.txt" "$(touch injected).txt")])
    (test-case (format "a file can be selected and unselected: ~a" name)
      (call-with-repository
       (λ (open-panel)
         (git "commit" "--allow-empty" "-m" "first")
         (display-to-file "" name)
         (define (staged) (git "diff" "--cached" "--name-only" "-z"))
         (define file (first (files-in (open-panel))))
         (send file add-to-ready)
         (check-equal? (staged) (string-append name "\0"))
         (send file remove-from-ready)
         (check-equal? (staged) "")
         (check-false (file-exists? "injected")))))))
