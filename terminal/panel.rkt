#lang racket/gui

(provide terminal-panel%
         terminal-supported?)

(require framework/preferences
         "keys.rkt"
         "pane.rkt"
         "pty.rkt"
         "rex.rkt"
         "shell.rkt"
         "../drawing/mixin.rkt"
         "../drawing/shortcut.rkt"
         "../overlay.rkt")

(define frame-time 16)
(define mac? (eq? (system-type 'os) 'macosx))
(define copy-key (shortcut #\c #:command? #t #:shift? (not mac?)))
(define paste-key (shortcut #\v #:command? #t #:shift? (not mac?)))

(define (current-folder)
  (define project (preferences:get 'current-project))
  (if (and project (directory-exists? project)) project (find-system-path 'home-dir)))

(define (channels color)
  (list (send color red) (send color green) (send color blue)))
(define (current-colors)
  (values (channels (background-color)) (channels (text-color))))

(define terminal-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field leave! [on-title-change void] [command #f])
    (super-new)
    (inherit open-drawing! add-canvas! redraw! focus-on! close-canvases! get-top-level-window)

    (define canvas #f)
    (define shell #f)
    (define open? #f)
    (define focused? #f)
    (define folder #f)

    (define last-redraw 0)
    (define redraw-waits? #f)
    (define redraw-timer
      (new timer%
           [notify-callback
            (λ ()
              (set! redraw-waits? #f)
              (set! last-redraw (current-inexact-milliseconds))
              (when open? (redraw! canvas)))]))
    (define (redraw-soon!)
      (unless redraw-waits?
        (set! redraw-waits? #t)
        (define elapsed (- (current-inexact-milliseconds) last-redraw))
        (send redraw-timer start (max 0 (exact-ceiling (- frame-time elapsed))) #t)))

    (define pane
      (new terminal-pane% [redraw (λ () (redraw! canvas))] [get-colors current-colors] [focused? (λ () focused?)]
           [call-with-emulator (λ (use) (and shell (send shell call-with-emulator use)))]
           [fit! (λ (columns rows) (fit! columns rows))]
           [send-arrows!
            (λ (steps)
              (define arrow (new key-event% [key-code (if (positive? steps) 'down 'up)]))
              (for ([_ (in-range (abs steps))])
                (type! (bytes-of arrow))))]))
    (define content (new vertical-panel% [parent this]))
    (define/public (get-pane) pane)
    (define/public (get-shell) shell)
    (define/public (get-canvas) canvas)
    (define/public (get-title)
      (format "~a — ~a" (if folder (folder-name folder) "") (if shell (send shell get-name) "")))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas
            (add-canvas! content pane #:on-double-click (λ (x y) (send pane select-word! x y)))))

    (define/public (open!)
      (set! open? #t)
      (open-drawing!)
      (redraw! canvas)
      (focus-on! canvas))
    (define/public (rest!)
      (set! open? #f))
    (define/public (close!)
      (rest!)
      (send redraw-timer stop)
      (stop-shell!)
      (close-canvases!))

    (define current-size #f)
    (define (fit! columns rows)
      (define size (list columns rows))
      (cond
        [(not shell) (when open? (start-shell! columns rows))]
        [(not (equal? size current-size)) (send shell resize! columns rows)])
      (set! current-size size))
    (define (start-shell! columns rows)
      (set! folder (current-folder))
      (define (tell-ended!)
        (queue-callback (λ () (when (eq? shell started) (ended!)))))
      (define started
        (if (and (not command) (rex-running?))
            (new rex-shell% [folder folder] [columns columns] [rows rows]
                 [on-change redraw-soon!] [on-exit tell-ended!] [default-colors current-colors])
            (new shell% [folder folder] [columns columns] [rows rows] [command (or command (list (login-shell) "-l"))]
                 [on-change redraw-soon!] [on-exit tell-ended!] [default-colors current-colors])))
      (set! shell started)
      (send pane follow!)
      (on-title-change))
    (define (stop-shell!)
      (when shell
        (send shell stop!)
        (set! shell #f)
        (send pane forget-selection!)))
    (define (ended!)
      (set! shell #f)
      (send pane forget-selection!)
      (leave!))

    (define (project-changed! _key _project)
      (queue-callback
       (λ ()
         (unless (or (not shell) (equal? folder (current-folder)))
           (stop-shell!)
           (redraw! canvas)))))
    (preferences:add-callback 'current-project project-changed! #t)

    (define (type! bytes)
      (when shell (send shell type! bytes)))
    (define (bytes-of event)
      (key->bytes event
                  #:application-arrows?
                  (and shell (send shell call-with-emulator (λ (emulator) (get-field application-arrows? emulator))))))
    (define (paste! text)
      (define bracketed?
        (and shell (send shell call-with-emulator (λ (emulator) (get-field bracketed-paste? emulator)))))
      (define typed (string->bytes/utf-8 (regexp-replace* #rx"\r?\n" (string-replace text "\e" "") "\r")))
      (type! (if bracketed? (bytes-append #"\e[200~" typed #"\e[201~") typed)))
    (define (come-back!)
      (send pane follow!)
      (send pane forget-selection!)
      (redraw! canvas))

    (define/public (press-key! receiver event)
      (cond
        [(or (not canvas) (not (eq? receiver canvas))) #f]
        [(pressed? copy-key event)
         (define text (send pane selected-text))
         (when text
           (send the-clipboard set-clipboard-string text (send event get-time-stamp)))
         #t]
        [(pressed? paste-key event)
         (paste! (send the-clipboard get-clipboard-string (send event get-time-stamp)))
         (come-back!)
         #t]
        [(bytes-of event)
         => (λ (bytes)
              (type! bytes)
              (come-back!)
              #t)]
        [else #f]))
    (define/override (on-subwindow-char receiver event)
      (or (press-key! receiver event) (super on-subwindow-char receiver event)))
    (define/override (on-subwindow-focus receiver on?)
      (super on-subwindow-focus receiver on?)
      (when (and canvas (eq? receiver canvas))
        (set! focused? on?)
        (redraw! canvas)))
    (define/public (in-use?)
      (and canvas (eq? canvas (send (get-top-level-window) get-edit-target-window))))))

(define (folder-name folder)
  (define-values (_base name _directory?) (split-path (simple-form-path folder)))
  (if (path? name) (path->string name) (path->string folder)))

(module+ test
  (require racket/system
           rackunit
           "../test-preferences.rkt"
           "../drawing/layout.rkt")

  (isolate-preferences!)
  (preferences:set-default 'current-project #f (λ (_) #t))

  (define fixed (type (λ (font text) (* 8 (string-length text))) (λ (font) 16)))
  (define left 0)
  (define (call-with-panel use #:command [command '("/bin/sh" "-i")])
    (define folder (make-temporary-directory))
    (preferences:set 'current-project (path->string folder))
    (set! left 0)
    (define frame (new frame% [label ""]))
    (define panel
      (new terminal-panel% [parent frame] [leave! (λ () (set! left (add1 left)))] [command command]))
    (dynamic-wind
     void
     (λ ()
       (send panel open!)
       (draw! panel)
       (use panel folder))
     (λ ()
       (send panel close!)
       (delete-directory/files folder))))
  (define (draw! panel #:width [width 656])
    (send (send panel get-pane) items fixed width 400 (current-inexact-milliseconds)))
  (define (texts panel #:width [width 656])
    (string-join (for*/list ([item (draw! panel #:width width)] #:when (clip? item) [text (clip-items item)] #:when (words? text))
                   (words-text text))
                 "\n"))
  (define (wait-until done? [what "it"])
    (or (for/or ([_ 500])
          (or (done?) (begin (yield) (sleep 0.01) #f)))
        (fail-check (format "~a did not happen" what))))
  (define (wait-for panel expected)
    (wait-until (λ () (regexp-match? expected (texts panel))) expected))
  (define (press! panel code #:on [receiver (send panel get-canvas)] #:control [control #f] #:command [command #f])
    (send panel press-key! receiver
          (new key-event% [key-code code] [control-down (or control (and command (not mac?)))]
               [meta-down (and command mac?)] [shift-down (and command (not mac?))])))
  (define (type! panel text)
    (for ([char text]) (press! panel (if (char=? char #\newline) #\return char))))
  (define (type-after-draw! panel text)
    (draw! panel)
    (type! panel text))
  (define (processes-in panel)
    (type! panel "echo shell:$$ && sleep 200 &\necho child:$!\n")
    (wait-for panel #rx"child:[0-9]+")
    (second (regexp-match #rx"child:([0-9]+)" (texts panel))))
  (define (gone? pid)
    (string=? "" (with-output-to-string (λ () (system* "/bin/ps" "-p" pid "-o" "pid=")))))

  (when terminal-supported?
    (test-case "keys typed in the terminal run commands in the folder of the project"
      (call-with-panel
       (λ (panel folder)
         (define name (path->string (file-name-from-path folder)))
         (type! panel "echo in:$(basename $(pwd))\n")
         (wait-for panel (regexp (string-append "in:" (regexp-quote name))))
         (check-equal? (send panel get-title) (string-append name " — sh")))))

    (test-case "without Rex the panel shows the login shell"
      (define server (getenv "REX_SERVER"))
      (putenv "REX_SERVER" "unix:///no/such/rex.sock")
      (call-with-panel #:command #f
       (λ (panel _folder)
         (check-equal? (send (send panel get-shell) get-name) (path->string (file-name-from-path (login-shell))))))
      (putenv "REX_SERVER" (or server "")))

    (test-case "keys on other widgets are not taken"
      (call-with-panel
       (λ (panel _folder)
         (check-false (press! panel #\a #:on panel))
         (when mac?
           (check-false (press! panel #\s #:command #t))))))

    (test-case "selected text is copied, and pasted as if it was typed"
      (call-with-panel
       (λ (panel _folder)
         (type! panel "PS1='$ '; clear; echo one'  'two\n")
         (wait-for panel #rx"one  two")
         (define before (send the-clipboard get-clipboard-string 0))
         (send the-clipboard set-clipboard-string "echo pas''ted\necho tw''ice" 0)
         (check-true (press! panel #\v #:command #t))
         (wait-for panel #rx"pasted")
         (wait-for panel #rx"echo tw''ice")
         (check-false (regexp-match? #rx"twice" (texts panel)))
         (define pane (send panel get-pane))
         (send pane press! 0 16)
         (send pane point! 400 16)
         (send pane release! 400 16)
         (check-true (press! panel #\c #:command #t))
         (check-equal? (send the-clipboard get-clipboard-string 0) (send pane selected-text))
         (check-regexp-match #rx"one  two" (send the-clipboard get-clipboard-string 0))
         (send the-clipboard set-clipboard-string before 0))))

    (test-case "the shell learns the new size of the panel"
      (call-with-panel
       (λ (panel _folder)
         (draw! panel #:width 416)
         (type! panel "stty size\n")
         (wait-until (λ () (regexp-match? #rx"24 50" (texts panel #:width 416))) "24 50"))))

    (test-case "when the shell exits the panel is left, opening it again starts a new one"
      (call-with-panel
       (λ (panel _folder)
         (type! panel "exit\n")
         (wait-until (λ () (= left 1)))
         (check-false (send panel get-shell))
         (send panel open!)
         (type-after-draw! panel "echo ag''ain\n")
         (wait-for panel #rx"again"))))

    (test-case "hiding the panel keeps the shell"
      (call-with-panel
       (λ (panel _folder)
         (define shell (send panel get-shell))
         (send panel rest!)
         (send panel open!)
         (draw! panel)
         (check-eq? (send panel get-shell) shell))))

    (test-case "another project gets a new shell in its folder, nothing of the old one is left"
      (call-with-panel
       (λ (panel _folder)
         (define child (processes-in panel))
         (define other (make-temporary-directory "other~a"))
         (preferences:set 'current-project (path->string other))
         (wait-until (λ () (not (send panel get-shell))))
         (type-after-draw! panel "echo in:$(basename $(pwd))\n")
         (wait-for panel #rx"in:other")
         (wait-until (λ () (gone? child)))
         (delete-directory other))))

    (test-case "closing the panel leaves no process"
      (define child #f)
      (call-with-panel (λ (panel _folder) (set! child (processes-in panel))))
      (wait-until (λ () (gone? child)))
      (check-equal? left 0))))
