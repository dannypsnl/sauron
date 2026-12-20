#lang racket/base

(provide rex-shell%
         rex-running?)

(require json
         net/base64
         net/uri-codec
         racket/class
         racket/list
         racket/match
         racket/string
         racket/unix-socket
         "emulator.rkt"
         "websocket.rkt")

(define api-revision 31)
(define patience 10)
(define most-typed-at-once 16384)
(define terminal-name "com.superlogical.terminal")

(define (socket-path)
  (match (getenv "REX_SERVER")
    [(regexp #rx"^unix://(/.*)$" (list _ path)) (uri-decode path)]
    [_ (build-path (find-system-path 'home-dir) "Library" "Application Support" "rex" "server.sock")]))
(define (connect-to-rex) (unix-socket-connect (socket-path)))

(define (rex-running?)
  (with-handlers ([exn:fail? (λ (_) #f)])
    (define-values (in out) (connect-to-rex))
    (close-output-port out)
    (close-input-port in)
    #t))

(define control%
  (class object%
    (init-field socket)
    (super-new)
    (define waiting (make-hash))
    (define guard (make-semaphore 1))
    (define last-id 0)

    (define (send! message) (send socket send! (jsexpr->string message)))
    (send! (hasheq 'type "hello" 'api_revision api-revision 'client (hasheq 'kind "app" 'name "DrRacket")))
    (define reader
      (thread
       (λ ()
         (with-handlers ([exn:fail? void])
           (let loop ()
             (define message (send socket receive!))
             (unless (eof-object? message)
               (define received (string->jsexpr message))
               (when (equal? (hash-ref received 'type #f) "response")
                 (define answered
                   (call-with-semaphore guard (λ () (begin0 (hash-ref waiting (hash-ref received 'id) #f)
                                                            (hash-remove! waiting (hash-ref received 'id))))))
                 (when answered (channel-put answered received)))
               (loop)))))))

    (define/public (call! method payload)
      (define answer (make-channel))
      (define id
        (call-with-semaphore
         guard
         (λ ()
           (set! last-id (add1 last-id))
           (define id (number->string last-id))
           (hash-set! waiting id answer)
           id)))
      (send! (hasheq 'type "request" 'id id 'method method 'payload payload))
      (define received (sync/timeout patience answer (wrap-evt reader (λ (_) #f))))
      (unless received
        (error "Rex does not answer"))
      (match (hash-ref received 'error #f)
        [(? hash? trouble) (error (hash-ref trouble 'message))]
        [_ (hash-ref received 'payload (hasheq))]))

    (define/public (close!)
      (kill-thread reader)
      (send socket close!))))

(define rex-shell%
  (class object%
    (init folder columns rows)
    (init-field on-change on-exit [default-colors (λ () (values '(0 0 0) '(255 255 255)))] [connect connect-to-rex])
    (super-new)

    (define label (session-label folder))
    (define guard (make-semaphore 1))
    (define emulator
      (new emulator% [columns columns] [rows rows] [reply void] [default-colors default-colors]
           [on-message (λ (text) (obey! text))]))
    (define/public (call-with-emulator use) (call-with-semaphore guard use #f emulator))
    (define/public (get-name) "Rex")

    (define control #f)
    (define stream #f)
    (define session #f)
    (define block #f)
    (define nonce #f)
    (define stopped? #f)
    (define attached (make-semaphore 0))

    (define (open-socket path protocol)
      (define-values (in out) (connect))
      (new websocket% [in in] [out out] [path path] [protocol protocol]))
    (define (call! method . fields)
      (send control call! method (apply hasheq fields)))
    (define (call-terminal! method . fields)
      (call! (string-append terminal-name "." method)
             'session_id session 'block_id block 'args (apply hasheq fields)))

    (define layout
      (hasheq 'layout (hasheq 'block (hasheq 'flavor (string-append terminal-name ".shell")
                                             'options (hasheq 'cwd (path->string* folder))))))
    (define (find-session)
      (for/first ([known (in-list (hash-ref (call! "session.list") 'sessions))]
                  #:when (equal? (hash-ref known 'label) label))
        (hash-ref known 'session_id)))
    (define (create-session)
      (hash-ref (call! "session.create" 'label label 'initial_windows (list layout)) 'session_id))
    (define (find-terminal)
      (for/first ([known (in-list (hash-ref (call! "session.list_blocks" 'session_id session) 'blocks))]
                  #:when (equal? (hash-ref known 'creator_name #f) terminal-name))
        (hash-ref known 'block_id)))
    (define (create-terminal)
      (first (hash-ref (call! "session.new_window" 'session_id session 'layout (hash-ref layout 'layout)) 'block_ids)))

    (define (attach!)
      (set! control (new control% [socket (open-socket "/api/control" "rex.control.v1")]))
      (set! session (or (find-session) (create-session)))
      (call! "session.attach" 'session_id session)
      (set! block (or (find-terminal) (create-terminal)))
      (define-values (background foreground) (default-colors))
      (call-terminal! "set_theme" 'background (hex background) 'foreground (hex foreground))
      (take-size! columns rows))
    (define (take-size! columns rows)
      (call! "session.own_block" 'session_id session 'block_ids (list block))
      (call-terminal! "resize" 'columns columns 'rows rows))

    (define (open-stream!)
      (define ticket
        (hash-ref (call! "data.connect" 'session_id session 'block_id block 'data_ref_id "terminal"
                         'subprotocol "rex.data.terminal.v1")
                  'ticket))
      (set! stream (open-socket "/api/data" "rex.data.terminal.v1"))
      (send stream send! (bytes-append (bytes 1) (from-base64url ticket)))
      (define welcome (send stream receive!))
      (unless (and (bytes? welcome) (= (bytes-length welcome) 32))
        (error "Rex does not show this terminal"))
      (set! nonce (number->string (integer-bytes->integer welcome #f #f 24 32))))

    (define (after-snapshot)
      (define start (string->bytes/latin-1 (format "\e_rex1;~a;" nonce)))
      (let loop ([received #""])
        (match (regexp-match-positions (regexp-quote start) received)
          [(list (cons from _)) (subbytes received from)]
          [_
           (define more (send stream receive!))
           (if (eof-object? more) #"" (loop (bytes-append received more)))])))
    (define (contents)
      (hash-ref (call-terminal! "format" 'format "vt" 'extra_cursor #t 'extra_modes #t 'extra_style #t
                                'extra_charsets #t 'extra_scrolling_region #t)
                'content))
    (define (feed! bytes)
      (call-with-emulator (λ (emulator) (send emulator feed! bytes)))
      (on-change))

    (define (obey! text)
      (match (regexp-match #rx"^rex1;([0-9]+);(.*)$" text)
        [(list _ (== nonce) message)
         (match (string->jsexpr message)
           [(hash-table ['type "resize"] ['cols columns] ['rows rows] _ ...) (send emulator resize! columns rows)]
           [(hash-table ['type "child_exited"] _ ...) (thread close-terminal!)]
           [_ (void)])]
        [_ (void)]))

    (define (close-terminal!)
      (with-handlers ([exn:fail? void])
        (call! "block.close" 'session_id session 'block_id block)))

    (define (end-empty-session!)
      (with-handlers ([exn:fail? void])
        (unless (find-terminal)
          (call! "session.destroy" 'session_id session))))

    (define writer
      (thread
       (λ ()
         (with-handlers ([exn:fail? (λ (trouble) (tell! (exn-message trouble)))])
           (semaphore-wait attached)
           (let loop ()
             (match (thread-receive)
               [(? bytes? typed)
                (for ([part (in-list (parts-of (bytes->string/utf-8 (apply bytes-append typed (more-typed)) #\uFFFD)))])
                  (call-terminal! "write" 'data part))]
               [(cons columns rows) (take-size! columns rows)])
             (loop))))))
    (define (more-typed)
      (match (thread-try-receive)
        [#f '()]
        [(? bytes? typed) (cons typed (more-typed))]
        [other (thread-rewind-receive (list other)) '()]))
    (define/public (type! bytes) (thread-send writer bytes void))
    (define/public (resize! columns rows) (thread-send writer (cons columns rows) void))

    (define reader
      (thread
       (λ ()
         (with-handlers ([exn:fail? (λ (trouble) (tell! (exn-message trouble)))])
           (attach!)
           (open-stream!)
           (define rest (after-snapshot))
           (feed! (string->bytes/utf-8 (contents)))
           (feed! rest)
           (semaphore-post attached)
           (let loop ()
             (define received (send stream receive!))
             (unless (eof-object? received)
               (feed! received)
               (loop)))
           (unless stopped?
             (end-empty-session!)
             (stop!)
             (on-exit))))))
    (define (tell! trouble)
      (unless stopped?
        (feed! (string->bytes/utf-8 (format "\r\n~a\r\n" trouble)))))

    (define/public (stop!)
      (set! stopped? #t)
      (thread
       (λ ()
         (kill-thread writer)
         (when stream (send stream close!))
         (when control (send control close!)))))))

(define (session-label folder)
  (define path (path->string* folder))
  (define home (string-trim (path->string* (find-system-path 'home-dir)) "/" #:left? #f))
  (define short (string-append "DrRacket " (if (string-prefix? path (string-append home "/")) (string-append "~" (substring path (string-length home))) path)))
  (substring short (max 0 (- (string-length short) 128))))
(define (path->string* folder)
  (define path (if (path? folder) (path->string folder) folder))
  (if (string=? path "/") path (string-trim path "/" #:left? #f)))

(define (hex channels)
  (string-append* (for/list ([channel (in-list channels)])
                    (string-append (if (< channel 16) "0" "") (number->string channel 16)))))
(define (from-base64url text)
  (base64-decode (string->bytes/latin-1 (string-replace (string-replace text "-" "+") "_" "/"))))
(define (parts-of text)
  (if (<= (string-length text) most-typed-at-once)
      (list text)
      (cons (substring text 0 most-typed-at-once) (parts-of (substring text most-typed-at-once)))))

(module+ test
  (require rackunit
           "test-websocket.rkt")

  (define nonce 258)
  (define (message text) (string->bytes/utf-8 (format "\e_rex1;~a;~a\e\\" nonce text)))

  (define fake-rex%
    (class object%
      (init-field [sessions '()] [shown ""] [trouble #f])
      (super-new)
      (define calls '())
      (define stream-out #f)
      (define opened? (make-semaphore 0))
      (define terminals (if (null? sessions) '() '("block:1")))
      (define/public (get-calls) (reverse calls))
      (define/public (calls-of method) (for/list ([call (get-calls)] #:when (equal? (car call) method)) (cdr call)))
      (define/public (show! bytes) (write-bytes (frame 130 bytes) stream-out))
      (define/public (close-terminal!)
        (set! terminals '())
        (write-bytes (frame 136 #"") stream-out))
      (define/public (wait-until-open) (semaphore-wait opened?))
      (define/public (connect)
        (define-values (in server-out) (make-pipe))
        (define-values (server-in out) (make-pipe))
        (thread (λ ()
                  (case (accept-websocket! server-in server-out)
                    [("/api/control") (serve-control server-in server-out)]
                    [else (serve-stream server-in server-out)])))
        (values in out))
      (define (serve-control in out)
        (match (read-frame in)
          [(list 129 text)
           (define received (bytes->jsexpr text))
           (when (equal? (hash-ref received 'type) "request")
             (define-values (method payload) (values (hash-ref received 'method) (hash-ref received 'payload)))
             (set! calls (cons (cons method payload) calls))
             (define answer
               (if trouble (hasheq 'error (hasheq 'code "bad_request" 'message trouble)) (hasheq 'payload (answer-to method))))
             (write-bytes (frame 129 #"{\"type\":\"event\",\"event\":\"session_created\",\"seq\":1}") out)
             (write-bytes (frame 129 (jsexpr->bytes (hash-set* answer 'type "response" 'id (hash-ref received 'id)))) out))
           (serve-control in out)]
          [_ (void)]))
      (define (answer-to method)
        (match method
          ["session.list" (hasheq 'sessions (for/list ([label sessions]) (hasheq 'label label 'session_id (string-append "session:" label))))]
          ["session.create" (set! terminals '("block:1")) (hasheq 'session_id "session:new")]
          ["session.list_blocks"
           (hasheq 'blocks (for/list ([id terminals]) (hasheq 'block_id id 'creator_name "com.superlogical.terminal")))]
          ["data.connect" (hasheq 'ticket "AAECAwQFBgcICQoLDA0ODw")]
          ["com.superlogical.terminal.format" (hasheq 'content shown)]
          [_ (hasheq)]))
      (define (serve-stream in out)
        (check-equal? (read-frame in) (list 130 (apply bytes 1 (range 16))))
        (set! stream-out out)
        (write-bytes (frame 130 (bytes-append (bytes 129) (make-bytes 23) (integer->integer-bytes nonce 8 #f #f))) out)
        (show! #"GHOSTTY snapshot \e_re")
        (show! (bytes-append #"x" (message "{\"type\":\"resize\",\"cols\":30,\"rows\":5}")))
        (semaphore-post opened?))))

  (define folder (build-path (find-system-path 'home-dir) "repo" "shapes"))
  (define exits 0)
  (define (call-with-shell rex use)
    (set! exits 0)
    (define shell
      (new rex-shell% [folder folder] [columns 80] [rows 24] [on-change void] [on-exit (λ () (set! exits (add1 exits)))]
           [connect (λ () (send rex connect))]))
    (use shell)
    (thread-wait (send shell stop!)))
  (define (screen-of shell)
    (send shell call-with-emulator
          (λ (emulator)
            (define screen (send emulator get-screen))
            (list (send screen get-columns) (send screen get-rows)
                  (string-trim (send screen text-between 0 0 4 (send screen get-columns)))))))
  (define (check-becomes expected current)
    (let wait ([tries 300])
      (unless (or (zero? tries) (equal? (current) expected))
        (sleep 0.01)
        (wait (sub1 tries))))
    (check-equal? (current) expected))

  (test-case "the first terminal of a project starts in its folder, in a session named after it"
    (define rex (new fake-rex% [sessions '("other")]))
    (call-with-shell rex
      (λ (_shell)
        (send rex wait-until-open)
        (match-define (list created) (send rex calls-of "session.create"))
        (check-equal? (hash-ref created 'label) "DrRacket ~/repo/shapes")
        (check-equal? (hash-ref (hash-ref (hash-ref (hash-ref (first (hash-ref created 'initial_windows)) 'layout) 'block) 'options) 'cwd)
                      (path->string folder)))))

  (test-case "a terminal that still runs in Rex is shown again as it was, and goes on"
    (define rex (new fake-rex% [sessions '("other" "DrRacket ~/repo/shapes")] [shown "before\r\n"]))
    (call-with-shell rex
      (λ (shell)
        (check-becomes '(30 5 "before") (λ () (screen-of shell)))
        (check-equal? (send rex calls-of "session.create") '())
        (send rex show! #"after")
        (check-becomes '(30 5 "before\nafter") (λ () (screen-of shell)))))
    (check-equal? exits 0)
    (check-equal? (send rex calls-of "session.destroy") '()))

  (test-case "the terminal has the size Rex tells, a program that imitates Rex changes nothing"
    (define rex (new fake-rex%))
    (call-with-shell rex
      (λ (shell)
        (send rex wait-until-open)
        (send rex show! #"\e_rex1;7;{\"type\":\"resize\",\"cols\":3,\"rows\":3}\e\\ok")
        (check-becomes '(30 5 "ok") (λ () (screen-of shell)))
        (send rex show! (message "{\"type\":\"resize\",\"cols\":40,\"rows\":6}"))
        (check-becomes '(40 6 "ok") (λ () (screen-of shell))))))

  (test-case "what is typed before the terminal is there arrives once it is, in order, also long pastes"
    (define rex (new fake-rex%))
    (define long (make-string 40000 #\é))
    (call-with-shell rex
      (λ (shell)
        (send shell type! #"ls")
        (send shell type! #"\r")
        (send shell resize! 50 10)
        (send shell type! (string->bytes/utf-8 long))
        (check-becomes (string-append "ls\r" long)
                       (λ () (string-append* (for/list ([call (send rex calls-of "com.superlogical.terminal.write")])
                                               (hash-ref (hash-ref call 'args) 'data)))))
        (check-equal? (for/list ([call (send rex calls-of "com.superlogical.terminal.resize")])
                        (hash-ref (hash-ref call 'args) 'columns))
                      '(80 50)))))

  (test-case "when the shell ends, the panel is told and no empty session stays"
    (define rex (new fake-rex%))
    (call-with-shell rex
      (λ (shell)
        (send rex wait-until-open)
        (send rex close-terminal!)
        (check-becomes 1 (λ () exits))
        (check-equal? (send rex calls-of "session.destroy") (list (hasheq 'session_id "session:new"))))))

  (test-case "what Rex complains about is shown in the terminal"
    (define rex (new fake-rex% [trouble "too many sessions"]))
    (call-with-shell rex
      (λ (shell)
        (check-becomes '(80 24 "too many sessions") (λ () (screen-of shell)))))))
