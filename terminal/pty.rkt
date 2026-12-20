#lang racket/base

(provide open-terminal
         terminal?
         terminal-input
         terminal-output
         terminal-supported?
         resize-terminal!
         end-terminal!)

(require ffi/unsafe
         ffi/unsafe/port
         racket/list
         racket/match
         racket/port
         racket/string
         racket/system)

(define system (system-type 'os*))
(define terminal-supported? (and (memq system '(macosx linux)) #t))

(define-values (O_RDWR O_NOCTTY O_NONBLOCK)
  (if (eq? system 'macosx) (values 2 #x20000 #x4) (values 2 #x100 #x800)))
(define-values (F_SETFD FD_CLOEXEC F_GETFL F_SETFL) (values 2 1 3 4))
(define TIOCSWINSZ (if (eq? system 'macosx) #x80087467 #x5414))
(define spawn-flags
  (if (eq? system 'macosx)
      (bitwise-ior #x04 #x08 #x400 #x4000)
      (bitwise-ior #x04 #x08 #x80)))
(define-values (SIGHUP SIGKILL SIGCONT) (values 1 9 (if (eq? system 'macosx) 19 18)))
(define WNOHANG 1)
(define opaque-size 512)

(define-syntax-rule (define-c name type)
  (define name (get-ffi-obj 'name #f type (λ () #f))))
(define-c posix_openpt (_fun #:save-errno 'posix _int -> _int))
(define-c grantpt (_fun #:save-errno 'posix _int -> _int))
(define-c unlockpt (_fun #:save-errno 'posix _int -> _int))
(define-c ptsname (_fun _int -> _path))
(define-c open (_fun #:save-errno 'posix #:varargs-after 2 _path _int -> _int))
(define-c close (_fun _int -> _int))
(define-c fcntl (_fun #:varargs-after 2 _int _int _int -> _int))
(define-c ioctl (_fun #:varargs-after 2 _int _ulong _pointer -> _int))
(define-c kill (_fun _int _int -> _int))
(define-c waitpid (_fun _int _pointer _int -> _int))
(define-c tcgetpgrp (_fun _int -> _int))
(define-c sigfillset (_fun _pointer -> _int))
(define-c sigemptyset (_fun _pointer -> _int))
(define-c posix_spawn (_fun (pid : (_ptr o _int)) _pointer _pointer _pointer _pointer _pointer
                            -> (failure : _int) -> (if (zero? failure) pid (fail "posix_spawn" failure))))
(define-c posix_spawnattr_init (_fun _pointer -> _int))
(define-c posix_spawnattr_destroy (_fun _pointer -> _int))
(define-c posix_spawnattr_setflags (_fun _pointer _short -> _int))
(define-c posix_spawnattr_setsigdefault (_fun _pointer _pointer -> _int))
(define-c posix_spawnattr_setsigmask (_fun _pointer _pointer -> _int))
(define-c posix_spawn_file_actions_init (_fun _pointer -> _int))
(define-c posix_spawn_file_actions_destroy (_fun _pointer -> _int))
(define-c posix_spawn_file_actions_addopen (_fun _pointer _int _pointer _int _int -> _int))
(define-c posix_spawn_file_actions_adddup2 (_fun _pointer _int _int -> _int))

(struct terminal (master name pid input output [ended? #:mutable]))

(define (fail what number)
  (error 'terminal "~a failed, error ~a" what number))
(define (checked what result)
  (if (negative? result) (fail what (saved-errno)) result))

(define (open-terminal command #:in folder #:environment environment #:columns columns #:rows rows)
  (define master (checked "posix_openpt" (posix_openpt (bitwise-ior O_RDWR O_NOCTTY))))
  (with-handlers ([void (λ (e) (close master) (raise e))])
    (fcntl master F_SETFD FD_CLOEXEC)
    (checked "grantpt" (grantpt master))
    (checked "unlockpt" (unlockpt master))
    (define name (ptsname master))
    (define slave (checked "open" (open name (bitwise-ior O_RDWR O_NOCTTY))))
    (define pid
      (dynamic-wind
       void
       (λ ()
         (fcntl slave F_SETFD FD_CLOEXEC)
         (set-size! slave columns rows)
         (spawn (list* "/bin/sh" "-c" "cd \"$0\" || cd; exec \"$@\"" folder command) environment name))
       (λ () (close slave))))
    (fcntl master F_SETFL (bitwise-ior O_NONBLOCK (fcntl master F_GETFL 0)))
    (define-values (input output) (unsafe-file-descriptor->port master 'terminal '(read write)))
    (file-stream-buffer-mode output 'none)
    (terminal master name pid input output #f)))

(define (spawn command environment tty)
  (define allocated '())
  (define (allocate size)
    (define pointer (malloc 'raw size))
    (memset pointer 0 size)
    (set! allocated (cons pointer allocated))
    pointer)
  (define (c-string text)
    (define bytes (if (path? text) (path->bytes text) (if (string? text) (string->bytes/utf-8 text) text)))
    (define pointer (allocate (add1 (bytes-length bytes))))
    (memcpy pointer bytes (bytes-length bytes))
    pointer)
  (define (c-strings texts)
    (define pointer (allocate (* (add1 (length texts)) (ctype-sizeof _pointer))))
    (for ([text (in-list texts)] [index (in-naturals)])
      (ptr-set! pointer _pointer index (c-string text)))
    pointer)
  (define-values (attributes actions) (values (allocate opaque-size) (allocate opaque-size)))
  (define-values (every-signal no-signal) (values (allocate opaque-size) (allocate opaque-size)))
  (posix_spawnattr_init attributes)
  (posix_spawn_file_actions_init actions)
  (dynamic-wind
   void
   (λ ()
     (sigfillset every-signal)
     (sigemptyset no-signal)
     (posix_spawnattr_setflags attributes spawn-flags)
     (posix_spawnattr_setsigdefault attributes every-signal)
     (posix_spawnattr_setsigmask attributes no-signal)
     (posix_spawn_file_actions_addopen actions 0 (c-string tty) O_RDWR 0)
     (posix_spawn_file_actions_adddup2 actions 0 1)
     (posix_spawn_file_actions_adddup2 actions 0 2)
     (posix_spawn (c-string (first command)) actions attributes
                  (c-strings command)
                  (c-strings (for/list ([name (in-list (environment-variables-names environment))])
                               (bytes-append name #"=" (environment-variables-ref environment name))))))
   (λ ()
     (posix_spawn_file_actions_destroy actions)
     (posix_spawnattr_destroy attributes)
     (for-each free allocated))))

(define (set-size! descriptor columns rows)
  (define size (malloc 'raw 8))
  (for ([value (list rows columns 0 0)] [index (in-naturals)])
    (ptr-set! size _uint16 index value))
  (ioctl descriptor TIOCSWINSZ size)
  (free size))

(define (resize-terminal! opened columns rows)
  (unless (terminal-ended? opened)
    (set-size! (terminal-master opened) columns rows)))

(define (end-terminal! opened #:patience [patience 500])
  (unless (terminal-ended? opened)
    (define pid (terminal-pid opened))
    (define foreground (tcgetpgrp (terminal-master opened)))
    (define started-here (cons pid (remv pid (processes-on (terminal-name opened)))))
    (set-terminal-ended?! opened #t)
    (for ([group (in-list (remove-duplicates (list foreground pid)))] #:when (> group 1))
      (kill (- group) SIGHUP)
      (kill (- group) SIGCONT))
    (define deadline (+ (current-inexact-milliseconds) patience))
    (let wait ()
      (waitpid pid #f WNOHANG)
      (define left (filter alive? started-here))
      (cond
        [(null? left) (void)]
        [(< (current-inexact-milliseconds) deadline) (sleep 0.02) (wait)]
        [else (for ([process (in-list left)]) (kill process SIGKILL))]))
    (for ([_ (in-range 50)] #:break (not (zero? (waitpid pid #f WNOHANG))))
      (sleep 0.02))
    (close-output-port (terminal-output opened))
    (close-input-port (terminal-input opened))))

(define (alive? process) (zero? (kill process 0)))

(define (processes-on tty)
  (define listing
    (with-output-to-string
      (λ ()
        (parameterize ([current-error-port (open-output-nowhere)]
                       [current-input-port (open-input-bytes #"")])
          (system* "/bin/ps" "-t" (regexp-replace #rx"^/dev/" (path->string tty) "") "-o" "pid=")))))
  (filter (λ (process) (> process 1)) (filter-map string->number (string-split listing))))

(module+ test
  (require racket/file
           rackunit)

  (define home (find-system-path 'temp-dir))
  (define (call-with-terminal command use #:in [folder home] #:columns [columns 80] #:rows [rows 24])
    (define opened
      (open-terminal command #:in folder #:environment (current-environment-variables) #:columns columns #:rows rows))
    (dynamic-wind void (λ () (use opened)) (λ () (end-terminal! opened))))
  (define (type! opened text)
    (write-string text (terminal-output opened))
    (flush-output (terminal-output opened)))
  (define (read-until opened expected)
    (define result (sync/timeout 10 (regexp-match-evt expected (terminal-input opened))))
    (and result (bytes->string/utf-8 (last result) #\?)))
  (define (wait-until-gone process)
    (for/or ([_ 100])
      (or (not (alive? process)) (begin (sleep 0.02) #f))))

  (define (real-path path)
    (define output (open-output-string))
    (parameterize ([current-directory path] [current-output-port output])
      (system* "/bin/pwd" "-P"))
    (string-trim (get-output-string output)))

  (when terminal-supported?
    (test-case "a program runs in the folder it was told, and sees a terminal of the right size"
      (define folder (make-temporary-directory))
      (call-with-terminal #:in folder #:columns 91 #:rows 17
                          '("/bin/sh" "-c" "tty >/dev/null && echo \"at:$(pwd -P) $(stty size):end\"; sleep 5")
        (λ (opened)
          (check-equal? (read-until opened #rx"at:([^:]*):end")
                        (format "~a 17 91" (real-path folder)))))
      (delete-directory folder))

    (test-case "a resize is told to the program"
      (call-with-terminal '("/bin/sh" "-c" "trap 'stty size' WINCH; echo ready; while :; do sleep 0.05; done")
        (λ (opened)
          (read-until opened #rx"ready")
          (resize-terminal! opened 100 30)
          (check-equal? (read-until opened #rx"([0-9]+ [0-9]+)") "30 100"))))

    (test-case "ctrl+c interrupts the program that runs, not the shell"
      (call-with-terminal '("/bin/sh" "-i")
        (λ (opened)
          (type! opened "echo go; sleep 100\n")
          (read-until opened #rx"\ngo")
          (sleep 0.3)
          (type! opened "\3")
          (type! opened "echo al''ive\n")
          (check-equal? (read-until opened #rx"(alive)") "alive"))))

    (test-case "ending it ends every program that was started in it, also those that ignore it"
      (define pids
        (call-with-terminal
         '("/bin/sh" "-c" "(trap '' HUP; sleep 100) & a=$!; sleep 100 & echo \"pids:$$ $a $!:\"; wait")
         (λ (opened)
           (map string->number (string-split (read-until opened #rx"pids:([^:]*):"))))))
      (check-equal? (length pids) 3)
      (for ([pid pids])
        (check-not-false (wait-until-gone pid) (format "~a is still there" pid))))

    (test-case "a program that cannot be started ends the terminal"
      (call-with-terminal '("/no/such/program")
        (λ (opened)
          (check-not-false (read-until opened #rx"(such)")))))

    (test-case "no descriptors are left open"
      (define (descriptors) (length (directory-list "/dev/fd")))
      (call-with-terminal '("/bin/sh" "-c" "echo x") (λ (opened) (read-until opened #rx"(x)")))
      (define before (descriptors))
      (for ([_ 5])
        (call-with-terminal '("/bin/sh" "-c" "echo x") (λ (opened) (read-until opened #rx"(x)"))))
      (check-equal? (descriptors) before))))
