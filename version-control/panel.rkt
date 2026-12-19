#lang racket/gui

(require framework
         sauron/theme
         sauron/cmd/execute
         sauron/version-control/parse-git
         sauron/version-control/dialog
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
             (define committed (run (list "git" "commit" "-m" (get-text))))
             (if (result-succeeded? committed)
                 (erase)
                 (show-failure "Commit Failed" committed))
             ;;; after commit, we need to refresh files
             ; it's ok to commit without any ready files, in this case, all files be removed and added back later
             (refresh-files)]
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
         (clean-up))])

    (define (refresh-files)
      (for ([f (send files-zone get-children)])
        (send files-zone delete-child f))
      (update-status))

    (define (clean-up)
      (define tracked (run '("git" "status" "--short" "--untracked-files=no" "-z")))
      (define untracked (run '("git" "ls-files" "--others" "--exclude-standard" "--full-name" "-z")))
      (define unreadable (findf (negate result-succeeded?) (list tracked untracked)))
      (define files
        (remove-duplicates
          (append (map change-filename (parse-git-status (get-output-string (result-output tracked))))
                  (filter-not nested-repository? (string-split (get-output-string (result-output untracked)) "\0")))))
      (cond
        [unreadable (show-failure "Clean Up Failed" unreadable)]
        [(null? files) (refresh-files)]
        [(confirm? "Clean Up"
                   (format "Files to revert or delete: ~a\nTheir changes will be lost, this cannot be undone.\n\n~a"
                           (length files)
                           (string-join files "\n"))
                   "clean up"
                   #:style '(default=2 caution))
         (define failed
           (for*/first ([command '(("git" "clean" "-fd") ("git" "reset" "--hard"))]
                        [cleaned (in-value (run command))]
                        #:unless (result-succeeded? cleaned))
             cleaned))
         (when failed
           (show-failure "Clean Up Failed" failed))
         (refresh-files)]
        [else (void)]))

    (define/public (update-status)
      ; show current status one file one line
      (define status (run '("git" "status" "--short" "--untracked-files=all" "-z")))
      (for ([changed (parse-git-status (get-output-string (result-output status)))])
        (match-define (change _ staged filename renamed-from) changed)
        (define (path-of filename)
          (build-path (preferences:get 'current-project) filename))
        (new file-object% [parent files-zone]
          [filename filename]
          [λ-add-to-ready
           (λ (this filename)
             (log:debug "add ~a to ready" filename)
             (when renamed-from
               (run (list "git" "update-index" "--force-remove" "--" (path-of renamed-from))))
             (run (list "git" "add" (path-of filename))))]
          [λ-remove-from-ready
           (λ (this filename)
             (log:debug "remove ~a from ready" filename)
             (run (list* "git" "reset" "HEAD" "--" (path-of filename)
                         (if renamed-from (list (path-of renamed-from)) '()))))]
          [status (if (eq? staged 'all) 'ready 'changes)])))

    ;;; init
    (update-status)))

(define (nested-repository? untracked-path)
  (string-suffix? untracked-path "/"))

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
  (require rackunit
           "test-repository.rkt")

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

  (define (open-panel)
    (new version-control% [parent (new frame% [label "test"])]))

  (define (files-in panel)
    (if (is-a? panel file-object%)
        (list panel)
        (append-map files-in
                    (if (is-a? panel area-container<%>) (send panel get-children) '()))))

  (define (check-round-trip prepare #:name name #:selected selected #:unselected unselected)
    (call-with-repository
     (λ ()
       (display-to-file "1\n2\n3\n4\n" "old.txt")
       (git "add" "old.txt")
       (git "commit" "-m" "first")
       (prepare)
       (define (status) (string-split (git "status" "--short" "--untracked-files=all" "-z") "\0"))
       (define files (files-in (open-panel)))
       (check-equal? (map (λ (file) (get-field filename file)) files) (list name))
       (define file (first files))
       (send file add-to-ready)
       (check-equal? (status) selected)
       (send file remove-from-ready)
       (check-equal? (status) unselected)
       (send file add-to-ready)
       (check-equal? (status) selected))))

  (test-case "selecting a renamed file covers both of its names"
    (check-round-trip (λ () (git "mv" "old.txt" "new.txt"))
                      #:name "new.txt"
                      #:selected '("R  new.txt" "old.txt")
                      #:unselected '(" D old.txt" "?? new.txt")))
  (test-case "selecting a renamed and then modified file"
    (check-round-trip (λ ()
                        (git "mv" "old.txt" "new.txt")
                        (display-to-file "5\n" "new.txt" #:exists 'append))
                      #:name "new.txt"
                      #:selected '("R  new.txt" "old.txt")
                      #:unselected '(" D old.txt" "?? new.txt")))
  (test-case "selecting a file moved into a directory named after it"
    (check-round-trip (λ ()
                        (git "mv" "old.txt" "new.txt")
                        (make-directory "old.txt")
                        (git "mv" "new.txt" "old.txt/new.txt"))
                      #:name "old.txt/new.txt"
                      #:selected '("R  old.txt/new.txt" "old.txt")
                      #:unselected '(" D old.txt" "?? old.txt/new.txt")))
  (test-case "unselecting a copied file leaves its origin alone"
    (call-with-repository
     (λ ()
       (git "config" "status.renames" "copies")
       (display-to-file "1\n2\n3\n4\n" "origin.txt")
       (git "add" "origin.txt")
       (git "commit" "-m" "first")
       (copy-file "origin.txt" "copy.txt")
       (display-to-file "5\n" "origin.txt" #:exists 'append)
       (git "add" ".")
       (check-equal? (git "status" "--short" "-z") "C  copy.txt\0origin.txt\0M  origin.txt\0")
       (define files (files-in (open-panel)))
       (check-equal? (map (λ (file) (get-field filename file)) files) '("copy.txt" "origin.txt"))
       (send (first files) remove-from-ready)
       (check-equal? (git "status" "--short" "-z") "M  origin.txt\0?? copy.txt\0"))))
  (test-case "a conflict can be resolved by selecting the file"
    (call-with-repository
     (λ ()
       (git "commit" "--allow-empty" "-m" "first")
       (git "checkout" "-b" "theirs")
       (display-to-file "theirs" "both.txt")
       (git "add" "both.txt")
       (git "commit" "-m" "theirs")
       (git "checkout" "-b" "ours" "HEAD~1")
       (display-to-file "ours" "both.txt")
       (git "add" "both.txt")
       (git "commit" "-m" "ours")
       (check-exn exn:fail? (λ () (git "merge" "theirs")))
       (check-equal? (git "status" "--short" "-z") "AA both.txt\0")
       (send (first (files-in (open-panel))) add-to-ready)
       (check-equal? (git "status" "--short" "-z") "M  both.txt\0"))))
  (test-case "selecting a deleted file"
    (check-round-trip (λ () (git "rm" "old.txt"))
                      #:name "old.txt"
                      #:selected '("D  old.txt")
                      #:unselected '(" D old.txt")))

  (define (press label panel)
    (define button
      (let search ([area panel])
        (cond
          [(is-a? area button%) (and (equal? (send area get-label) label) area)]
          [(is-a? area area-container<%>) (ormap search (send area get-children))]
          [else #f])))
    (send button command (new control-event% [event-type 'button])))

  (define (call-with-changes use)
    (call-with-repository
     (λ ()
       (for ([name '("modified" "staged" "deleted" "renamed-from")])
         (display-to-file name name))
       (git "add" ".")
       (git "commit" "-m" "first")
       (display-to-file "changed" "modified" #:exists 'truncate)
       (display-to-file "changed" "staged" #:exists 'truncate)
       (display-to-file "ignored" ".gitignore")
       (git "add" "staged" ".gitignore")
       (git "rm" "deleted")
       (git "mv" "renamed-from" "renamed-to")
       (display-to-file "" "ignored")
       (make-directory "folder")
       (display-to-file "" "folder/untracked")
       (git "init" "nested")
       (use))))

  (define (snapshot)
    (list (git "status" "--short" "--untracked-files=all")
          (for/list ([path (in-directory #f (λ (path) (not (equal? path (string->path ".git")))))]
                     #:when (file-exists? path))
            (cons path (file->string path)))))

  (for ([(way answer) (hash "cancelled" 2 "closed" #f)])
    (test-case (format "clean up changes nothing when ~a" way)
      (call-with-changes
       (λ ()
         (define panel (open-panel))
         (define before (snapshot))
         (define listed (length (files-in panel)))
         (check-equal? (length (dialogs-during (λ () (press "clean up" panel)) #:answer answer)) 1)
         (check-equal? (snapshot) before)
         (check-equal? (length (files-in panel)) listed)))))

  (test-case "clean up lists what it removes and removes nothing else"
    (call-with-changes
     (λ ()
       (define panel (open-panel))
       (match-define (list (dialog title message buttons style))
         (dialogs-during (λ () (press "clean up" panel)) #:answer 1))
       (check-equal? title "Clean Up")
       (check-equal? buttons '("clean up" "Cancel" #f))
       (check-not-false (member 'default=2 style))
       (match-define (list* _ _ "" files) (string-split message "\n" #:trim? #f))
       (check-equal? (sort files string<?)
                     '(".gitignore" "deleted" "folder/untracked" "modified" "renamed-to" "staged"))
       (for ([name '("modified" "staged" "deleted" "renamed-from")])
         (check-equal? (file->string name) name))
       (check-false (file-exists? "renamed-to"))
       (check-false (directory-exists? "folder"))
       (check-true (directory-exists? "nested"))
       (check-true (file-exists? "ignored"))
       (check-equal? (map (λ (file) (get-field filename file)) (files-in panel))
                     '("ignored" "nested/")))))

  (test-case "clean up does not ask when there is nothing to remove"
    (call-with-repository
     (λ ()
       (git "init" "nested")
       (define panel (open-panel))
       (check-equal? (dialogs-during (λ () (press "clean up" panel))) '())
       (check-true (directory-exists? "nested")))))

  (test-case "clean up shows git's reason when it fails"
    (call-with-changes
     (λ ()
       (define panel (open-panel))
       (display-to-file "" ".git/index.lock")
       (match-define (list _ (dialog title message _ _))
         (dialogs-during (λ () (press "clean up" panel)) #:answer 1))
       (check-equal? title "Clean Up Failed")
       (check-regexp-match #rx"index.lock" message)
       (check-equal? (file->string "modified") "changed"))))

  (define (message-editor-of panel)
    (send (first (send panel get-children)) get-editor))

  (define (commit-with panel message)
    (define editor (message-editor-of panel))
    (send editor insert message)
    (send editor on-char (new key-event% [key-code #\return] [meta-down #t])))

  (for ([message '("don't panic"
                   "'; touch injected; '"
                   "$(touch injected) `touch injected` \"quoted\" 中文\n\nsecond paragraph"
                   "-m starts with a dash")])
    (test-case (format "the commit message is kept as typed: ~s" message)
      (call-with-repository
       (λ ()
         (display-to-file "" "a.txt")
         (git "add" "a.txt")
         (commit-with (open-panel) message)
         (check-equal? (string-trim (git "log" "--format=%B")) message)
         (check-false (file-exists? "injected"))))))

  (define (refuse-commits-with-hook)
    (define hook (build-path ".git" "hooks" "pre-commit"))
    (make-parent-directory* hook)
    (display-to-file "#!/bin/sh\necho refused by the hook >&2\nexit 1\n" hook #:exists 'truncate)
    (file-or-directory-permissions hook #o755))

  (define (check-failed-commit #:reason reason #:after prepare)
    (call-with-repository
     (λ ()
       (display-to-file "" "a.txt")
       (git "add" "a.txt")
       (prepare)
       (define panel (open-panel))
       (define dialogs (dialogs-during (λ () (commit-with panel "my message"))))
       (check-equal? (send (message-editor-of panel) get-text) "my message")
       (check-equal? (map dialog-title dialogs) '("Commit Failed"))
       (check-regexp-match reason (dialog-message (first dialogs)))
       (check-equal? (git "rev-list" "--all") ""))))

  (test-case "the message is kept when nothing is staged"
    (check-failed-commit #:after (λ () (git "reset"))
                         #:reason #rx"nothing added to commit"))
  (test-case "the message is kept when a hook refuses"
    (check-failed-commit #:after refuse-commits-with-hook
                         #:reason #rx"refused by the hook"))
  (test-case "the message is kept without an identity"
    (check-failed-commit #:after (λ ()
                                   (git "config" "--global" "--unset" "user.email")
                                   (git "config" "--global" "user.useConfigOnly" "true"))
                         #:reason #rx"no email was given"))
  (test-case "the message is cleared once committed"
    (call-with-repository
     (λ ()
       (display-to-file "" "a.txt")
       (git "add" "a.txt")
       (define panel (open-panel))
       (commit-with panel "my message")
       (check-equal? (send (message-editor-of panel) get-text) "")
       (check-equal? (files-in panel) '()))))

  (for ([name '("plain.txt" "two words.txt" "it's.txt" "中文.txt" "$(touch injected).txt")])
    (test-case (format "a file can be selected and unselected: ~a" name)
      (call-with-repository
       (λ ()
         (git "commit" "--allow-empty" "-m" "first")
         (display-to-file "" name)
         (define (staged) (git "diff" "--cached" "--name-only" "-z"))
         (define file (first (files-in (open-panel))))
         (send file add-to-ready)
         (check-equal? (staged) (string-append name "\0"))
         (send file remove-from-ready)
         (check-equal? (staged) "")
         (check-false (file-exists? "injected")))))))
