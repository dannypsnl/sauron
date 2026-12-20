#lang racket/gui

(provide terminal-key
         set-terminal-default!
         installed-terminals
         open-terminal!
         (struct-out app)
         (struct-out command))

(require framework/preferences
         "../cmd/execute.rkt")

(struct app (name) #:transparent)
(struct command (line) #:transparent)

(define terminal-key 'sauron:terminal)
(define (set-terminal-default!)
  (preferences:set-default terminal-key #f (or/c #f app? command?))
  (preferences:set-un/marshall
   terminal-key
   (match-lambda [(app name) (list 'app name)] [(command line) (list 'command line)] [_ #f])
   (match-lambda [(list 'app (? string? name)) (app name)] [(list 'command (? string? line)) (command line)] [_ #f])))

(define mac-apps '("Rex" "Ghostty" "iTerm" "Warp" "Terminal"))
(define app-folders
  (list "/Applications" (build-path (find-system-path 'home-dir) "Applications") "/System/Applications/Utilities"))
(define commands
  (case (system-type)
    [(windows) '("wt -d .")]
    [else '("ghostty" "kitty" "alacritty" "wezterm start --cwd ." "gnome-terminal" "konsole" "xterm")]))

(define (installed-terminals #:system [system (system-type)] #:app-folders [app-folders app-folders])
  (cond
    [(eq? system 'macosx)
     (for/list ([name (in-list mac-apps)]
                #:when (for/or ([folder (in-list app-folders)])
                         (directory-exists? (build-path folder (string-append name ".app")))))
       (app name))]
    [else
     (for/list ([line (in-list commands)] #:when (find-executable-path (first (string-split line))))
       (command line))]))

(define start-time 3000)

(define (open-terminal! terminal folder on-trouble #:post [post (λ (act) (queue-callback act))])
  (define started (current-inexact-milliseconds))
  (void
   (thread
    (λ ()
      (define trouble
        (with-handlers ([exn:fail? exn-message])
          (trouble-of (run (launch terminal folder) folder))))
      (when (and trouble (< (- (current-inexact-milliseconds) started) start-time))
        (post (λ () (on-trouble trouble))))))))

(define (launch terminal folder)
  (match terminal
    [(app name) (list "open" "-a" name (path->string (path->directory-path folder)))]
    [(command line) (shell-command line)]))

(define (shell-command line)
  (if (eq? (system-type) 'windows) (list "cmd.exe" "/c" line) (list "sh" "-c" line)))

(define (trouble-of finished)
  (match-define (result succeeded? output error-output) finished)
  (and (not succeeded?)
       (let ([reason (string-trim (get-output-string error-output))])
         (if (string=? reason "") "It ended right away." reason))))

(module+ test
  (require rackunit
           racket/async-channel)

  (define folder (normalize-path (make-temporary-directory)))

  (test-case "the chosen terminal is still known after a restart"
    (define file (make-temporary-file))
    (for ([terminal (list (app "Rex") (command "kitty \"a\""))])
      (define (with-saved-preferences act)
        (parameterize ([preferences:low-level-get-preference
                        (λ (name [default (λ () #f)]) (get-preference name default 'timestamp file))]
                       [preferences:low-level-put-preferences (λ (names values) (put-preferences names values #f file))]
                       [preferences:current-layer (preferences:new-layer (preferences:current-layer))])
          (set-terminal-default!)
          (act)))
      (with-saved-preferences (λ () (preferences:set terminal-key terminal)))
      (check-equal? (with-saved-preferences (λ () (preferences:get terminal-key))) terminal))
    (delete-file file))

  (test-case "only terminals that are installed are offered"
    (for ([name '("Ghostty.app" "Safari.app" "Rex.app")]) (make-directory (build-path folder name)))
    (check-equal? (installed-terminals #:system 'macosx #:app-folders (list folder (build-path folder "missing")))
                  (list (app "Rex") (app "Ghostty"))))

  (unless (eq? (system-type) 'windows)
    (define troubles (make-async-channel))
    (define (open-with line)
      (open-terminal! (command line) folder (λ (trouble) (async-channel-put troubles trouble)) #:post (λ (act) (act))))

    (test-case "a command starts in the folder of the project"
      (open-with "pwd -P > started; mv started where")
      (let wait ([tries 200])
        (unless (or (zero? tries) (file-exists? (build-path folder "where")))
          (sleep 0.05)
          (wait (sub1 tries))))
      (check-equal? (string->path (string-trim (file->string (build-path folder "where")))) folder)
      (check-false (sync/timeout 0.2 troubles)))

    (test-case "why a terminal did not start is told, not how it ended later"
      (open-with "echo no such terminal >&2; exit 1")
      (check-equal? (sync/timeout 10 troubles) "no such terminal")
      (open-with "sleep 3.2; exit 1")
      (check-false (sync/timeout 4 troubles))))

  (delete-directory/files folder))
