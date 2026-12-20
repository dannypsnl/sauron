#lang racket/base

(provide websocket%)

(require racket/class
         racket/list
         racket/random
         net/base64
         file/sha1)

(define key-suffix #"258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
(define-values (continuation-frame text-frame binary-frame close-frame ping-frame pong-frame)
  (values 0 1 2 8 9 10))

(define websocket%
  (class object%
    (init-field in out)
    (init path protocol)
    (super-new)

    (define key (base64-encode (crypto-random-bytes 16) #""))
    (for ([line (in-list (list (format "GET ~a HTTP/1.1" path) "Host: localhost" "Upgrade: websocket" "Connection: Upgrade"
                               (format "Sec-WebSocket-Key: ~a" key) "Sec-WebSocket-Version: 13"
                               (format "Sec-WebSocket-Protocol: ~a" protocol) ""))])
      (write-string line out)
      (write-string "\r\n" out))
    (flush-output out)
    (define answer
      (let loop ()
        (define line (read-line in 'return-linefeed))
        (cond
          [(eof-object? line) (error 'websocket "the connection was closed")]
          [(string=? line "") '()]
          [else (cons line (loop))])))
    (unless (and (pair? answer) (regexp-match? #rx"^HTTP/1.1 101" (first answer)))
      (error 'websocket "refused: ~a" (if (pair? answer) (first answer) "no answer")))
    (define expected (base64-encode (sha1-bytes (bytes-append key key-suffix)) #""))
    (unless (for/or ([line (in-list answer)])
              (regexp-match? (regexp (string-append "^(?i:sec-websocket-accept): *" (regexp-quote (bytes->string/latin-1 expected)) " *$")) line))
      (error 'websocket "the answer is not from a websocket"))

    (define writing (make-semaphore 1))
    (define (write-frame! kind payload)
      (define size (bytes-length payload))
      (define mask (crypto-random-bytes 4))
      (define masked (bytes-copy payload))
      (for ([byte (in-bytes payload)] [index (in-naturals)])
        (bytes-set! masked index (bitwise-xor byte (bytes-ref mask (bitwise-and index 3)))))
      (call-with-semaphore
       writing
       (λ ()
         (write-byte (bitwise-ior 128 kind) out)
         (cond
           [(< size 126) (write-byte (+ 128 size) out)]
           [(< size 65536) (write-byte 254 out) (write-bytes (integer->integer-bytes* size 2) out)]
           [else (write-byte 255 out) (write-bytes (integer->integer-bytes* size 8) out)])
         (write-bytes mask out)
         (write-bytes masked out)
         (flush-output out))))

    (define/public (send! message)
      (if (string? message)
          (write-frame! text-frame (string->bytes/utf-8 message))
          (write-frame! binary-frame message)))

    (define (read-exactly size)
      (define read (if (zero? size) #"" (read-bytes size in)))
      (if (and (bytes? read) (= (bytes-length read) size)) read (raise-ended)))
    (define (read-size short)
      (case short
        [(126) (integer-bytes->integer (read-exactly 2) #f #t)]
        [(127) (integer-bytes->integer (read-exactly 8) #f #t)]
        [else short]))

    (define/public (receive!)
      (let/ec return
        (let loop ([kind #f] [parts '()])
          (define head (read-byte in))
          (define second-byte (if (eof-object? head) head (read-byte in)))
          (when (eof-object? second-byte) (return eof))
          (define frame (bitwise-and head 15))
          (define payload (read-exactly (read-size (bitwise-and second-byte 127))))
          (cond
            [(= frame close-frame) (return eof)]
            [(= frame ping-frame) (write-frame! pong-frame payload) (loop kind parts)]
            [(= frame pong-frame) (loop kind parts)]
            [else
             (define message-kind (if (= frame continuation-frame) kind frame))
             (define all (cons payload parts))
             (cond
               [(zero? (bitwise-and head 128)) (loop message-kind all)]
               [else
                (define message (apply bytes-append (reverse all)))
                (return (if (eqv? message-kind text-frame) (bytes->string/utf-8 message #\uFFFD) message))])]))))

    (define/public (close!)
      (with-handlers ([exn:fail? void])
        (write-frame! close-frame (integer->integer-bytes 1000 2 #f #t)))
      (close-output-port out)
      (close-input-port in))))

(define (raise-ended) (error 'websocket "the connection ended in the middle of a message"))
(define (integer->integer-bytes* size width) (integer->integer-bytes size width #f #t))

(module+ test
  (require rackunit
           "test-websocket.rkt")

  (define (call-with-websocket use #:accept [accept values])
    (define-values (from-server server-out) (make-pipe))
    (define-values (server-in to-server) (make-pipe))
    (define server (thread (λ () (accept-websocket! server-in server-out #:accept accept))))
    (define socket (new websocket% [in from-server] [out to-server] [path "/x"] [protocol "p"]))
    (thread-wait server)
    (use socket server-out server-in))
  (test-case "messages of every size arrive, also in parts, until the connection is closed"
    (call-with-websocket
     (λ (socket server-out _in)
       (define long (make-bytes 70000 7))
       (for ([sent (list (frame 129 #"hi \344\270\255") (frame 130 (subbytes long 0 300)) (frame 130 long)
                         (frame 2 #"ab") (frame 137 #"still there?") (frame 128 #"cd") (frame 136 #""))])
         (write-bytes sent server-out))
       (check-equal? (for/list ([_ 5]) (send socket receive!))
                     (list "hi 中" (subbytes long 0 300) long #"abcd" eof)))))

  (test-case "what is sent is masked, and a ping is answered with its own words"
    (call-with-websocket
     (λ (socket server-out server-in)
       (send socket send! "中")
       (send socket send! (make-bytes 200 1))
       (write-bytes (bytes-append (frame 137 #"still there?") (frame 129 #"x")) server-out)
       (send socket receive!)
       (check-equal? (for/list ([_ 3]) (read-frame server-in))
                     (list (list 129 #"\344\270\255") (list 130 (make-bytes 200 1)) (list 138 #"still there?"))))))

  (test-case "a server that is no websocket is refused"
    (check-exn #rx"not from a websocket" (λ () (call-with-websocket void #:accept (λ (_) #"other"))))))
