#lang racket/base

(provide shell%
         login-shell
         end-shells!)

(require racket/class
         racket/list
         racket/path
         racket/set
         "emulator.rkt"
         "pty.rkt")

(define slice 8192)
(define running (mutable-seteq))

(define (login-shell)
  (define chosen (getenv "SHELL"))
  (if (and chosen (file-exists? chosen)) chosen "/bin/sh"))

(define (shell-environment)
  (define environment (environment-variables-copy (current-environment-variables)))
  (define (set-variable! name value) (environment-variables-set! environment name value))
  (set-variable! #"TERM" #"xterm-256color")
  (set-variable! #"COLORTERM" #"truecolor")
  (set-variable! #"TERM_PROGRAM" #"sauron")
  (set-variable! #"TERM_PROGRAM_VERSION" #f)
  (unless (for/or ([name '(#"LC_ALL" #"LC_CTYPE" #"LANG")]) (environment-variables-ref environment name))
    (set-variable! #"LANG" (if (eq? (system-type 'os) 'macosx) #"en_US.UTF-8" #"C.UTF-8")))
  environment)

(define shell%
  (class object%
    (init folder columns rows)
    (init-field on-change on-exit)
    (init [command (list (login-shell) "-l")]
          [default-colors (λ () (values '(0 0 0) '(255 255 255)))])
    (super-new)

    (define name (path->string (file-name-from-path (first command))))
    (define opened
      (open-terminal command #:in folder #:environment (shell-environment) #:columns columns #:rows rows))
    (define guard (make-semaphore 1))
    (define emulator
      (new emulator% [columns columns] [rows rows] [reply (λ (answer) (type! answer))]
           [default-colors default-colors]))
    (define stopped? #f)

    (define writer
      (thread
       (λ ()
         (with-handlers ([exn:fail? void])
           (let loop ()
             (write-bytes (thread-receive) (terminal-output opened))
             (flush-output (terminal-output opened))
             (loop))))))
    (define/public (type! bytes) (thread-send writer bytes void))

    (define reader
      (thread
       (λ ()
         (define buffer (make-bytes slice))
         (let loop ()
           (define count
             (with-handlers ([exn:fail? (λ (_) eof)])
               (read-bytes-avail! buffer (terminal-input opened))))
           (cond
             [(eof-object? count) (unless stopped? (stop!) (on-exit))]
             [else
              (call-with-emulator (λ (emulator) (send emulator feed! buffer 0 count)))
              (on-change)
              (loop)])))))

    (define/public (call-with-emulator use)
      (call-with-semaphore guard use #f emulator))
    (define/public (get-name) name)
    (define/public (resize! columns rows)
      (call-with-emulator (λ (emulator) (send emulator resize! columns rows)))
      (resize-terminal! opened columns rows))

    (define ending #f)
    (define/public (stop! #:patience [patience 500])
      (set! stopped? #t)
      (unless ending
        (set! ending
              (thread
               (λ ()
                 (end-terminal! opened #:patience patience)
                 (kill-thread writer)
                 (set-remove! running this)))))
      ending)

    (set-add! running this)))

(define (end-shells!)
  (for ([ending (in-list (for/list ([shell (in-list (set->list running))]) (send shell stop! #:patience 200)))])
    (sync/timeout 3 ending)))

(void (plumber-add-flush! (current-plumber) (λ (_) (end-shells!))))

(module+ test
  (require racket/file
           racket/port
           racket/string
           racket/system
           rackunit
           "screen.rkt")

  (define exits 0)
  (define (call-with-shell use #:command [command #f] #:folder [folder (find-system-path 'temp-dir)])
    (set! exits 0)
    (define shell
      (new shell% [folder folder] [columns 80] [rows 24] [on-change void] [on-exit (λ () (set! exits (add1 exits)))]
           [command (or command '("/bin/sh" "-i"))]))
    (dynamic-wind void (λ () (use shell)) (λ () (sync/timeout 5 (send shell stop!)))))
  (define (type! shell text) (send shell type! (string->bytes/utf-8 text)))
  (define (shown shell)
    (send shell call-with-emulator
          (λ (emulator)
            (define screen (send emulator get-screen))
            (send screen text-between
                  (send screen first-line-number) 0
                  (+ (send screen first-line-number) (send screen line-count) -1) (send screen get-columns)))))
  (define (shown-end shell)
    (send shell call-with-emulator
          (λ (emulator)
            (define screen (send emulator get-screen))
            (define last-line (+ (send screen first-line-number) (send screen line-count) -1))
            (send screen text-between (max 0 (- last-line 30)) 0 last-line (send screen get-columns)))))
  (define (wait-for shell expected #:for [seconds 15])
    (define deadline (+ (current-inexact-milliseconds) (* 1000 seconds)))
    (let wait ()
      (define text (shown shell))
      (cond
        [(regexp-match? expected text) #t]
        [(> (current-inexact-milliseconds) deadline) (fail-check (format "~s is not in ~s" expected text))]
        [else (sleep 0.02) (wait)])))
  (define (installed . names)
    (for*/first ([name names] [path (in-value (find-executable-path name))] #:when path) (path->string path)))

  (when terminal-supported?
    (test-case "every login shell that is installed shows a prompt, runs a command and ends"
      (for ([name '("fish" "zsh" "bash")] #:when (installed name))
        (define folder (make-temporary-directory))
        (call-with-shell #:folder folder #:command (list (installed name) "-l")
          (λ (shell)
            (type! shell "echo at; pwd; echo 中''文 $COLUMNS\r")
            (wait-for shell (regexp (regexp-quote (path->string (file-name-from-path folder)))))
            (wait-for shell #rx"\n中文 80")
            (type! shell "exit\r")
            (for ([_ 300] #:when (zero? exits)) (sleep 0.02))
            (check-equal? exits 1 name)))
        (delete-directory/files folder)))

    (test-case "a program that asks questions while it starts is answered"
      (call-with-shell
       (λ (shell)
         (type! shell "stty -echo raw; printf '\\033[6n'; dd bs=1 count=6 2>/dev/null | od -An -c; stty sane\r")
         (wait-for shell #rx"033 +\\[ +[0-9]+ +; +[0-9]+ +R"))))

    (test-case "a flood of output is read to its end, others get their turn meanwhile"
      (call-with-shell
       (λ (shell)
         (type! shell "i=0; while [ $i -lt 20 ]; do seq 1 20000; i=$((i+1)); done; echo do''ne\r")
         (define longest
           (let watch ([longest 0] [last (current-inexact-milliseconds)])
             (sleep 0.005)
             (define now (current-inexact-milliseconds))
             (send shell call-with-emulator void)
             (if (regexp-match? #rx"\ndone" (shown-end shell))
                 longest
                 (watch (max longest (- now last)) now))))
         (check-true (< longest 250) (format "~a ms without a turn" longest)))))

    (test-case "a full-screen program fills the screen, is resized, and gives the screen back"
      (define file (make-temporary-file "lines~a"))
      (display-lines-to-file (for/list ([i 200]) (format "line ~a" i)) file #:exists 'truncate)
      (call-with-shell
       (λ (shell)
         (type! shell (format "PS1='$ '; echo before; less ~a\r" file))
         (wait-for shell #rx"line 22\n")
         (check-false (regexp-match? #rx"before" (shown shell)))
         (send shell resize! 60 40)
         (wait-for shell #rx"line 38\n")
         (type! shell "G")
         (wait-for shell #rx"line 199\n")
         (type! shell "q")
         (wait-for shell #rx"before\n")
         (check-false (regexp-match? #rx"line 199" (shown shell)))))
      (delete-file file))

    (test-case "vim edits and saves a file"
      (define vim (installed "vim" "vi"))
      (when vim
        (define folder (make-temporary-directory))
        (define file (build-path folder "note"))
        (call-with-shell #:folder folder
         (λ (shell)
           (type! shell (format "PS1='$ '; ~a -u NONE note\r" vim))
           (wait-for shell #rx"~\n")
           (type! shell "ihello 中文\e")
           (wait-for shell #rx"hello 中文")
           (type! shell ":wq\r")
           (wait-for shell #rx"\n[$]\n\n")))
        (check-equal? (file->string file) "hello 中文\n")
        (delete-directory/files folder)))

    (test-case "when DrRacket exits, its shells and their programs are gone"
      (define pid #f)
      (call-with-shell
       (λ (shell)
         (type! shell "sleep 300 & echo pid:$! done\r")
         (wait-for shell #rx"pid:[0-9]+ done")
         (set! pid (second (regexp-match #rx"pid:([0-9]+) done" (shown shell))))
         (plumber-flush-all (current-plumber))
         (check-true (set-empty? running))
         (check-equal? (with-output-to-string (λ () (system* "/bin/ps" "-p" pid "-o" "pid="))) "")
         (check-equal? exits 0))))))
