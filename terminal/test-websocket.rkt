#lang racket/base

(provide accept-websocket!
         frame
         read-frame)

(require file/sha1
         net/base64
         racket/list)

(define (accept-websocket! in out #:accept [accept values])
  (define request
    (let loop ()
      (define line (read-line in 'return-linefeed))
      (if (string=? line "") '() (cons line (loop)))))
  (define key (for/or ([line request]) (cond [(regexp-match #rx"^Sec-WebSocket-Key: (.*)$" line) => second] [else #f])))
  (define accepted
    (accept (base64-encode (sha1-bytes (string->bytes/latin-1 (string-append key "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))) #"")))
  (write-bytes (bytes-append #"HTTP/1.1 101 Switching Protocols\r\nsec-websocket-accept: " accepted #"\r\n\r\n") out)
  (second (regexp-match #rx"^GET ([^ ]*)" (first request))))

(define (frame first-byte payload)
  (define size (bytes-length payload))
  (bytes-append (bytes first-byte)
                (cond [(< size 126) (bytes size)]
                      [(< size 65536) (bytes-append (bytes 126) (integer->integer-bytes size 2 #f #t))]
                      [else (bytes-append (bytes 127) (integer->integer-bytes size 8 #f #t))])
                payload))

(define (read-frame in)
  (define kind (read-byte in))
  (cond
    [(eof-object? kind) (list 136 #"")]
    [else
     (define short (- (read-byte in) 128))
     (define size (if (= short 126) (integer-bytes->integer (read-bytes 2 in) #f #t) short))
     (define mask (read-bytes 4 in))
     (define payload (if (zero? size) #"" (read-bytes size in)))
     (list kind (apply bytes (for/list ([byte payload] [index (in-naturals)])
                               (bitwise-xor byte (bytes-ref mask (modulo index 4))))))]))
