#lang racket/gui

(provide current-message-box
         show-failure)

(require sauron/cmd/execute)

(define current-message-box (make-parameter message-box/custom))

(define (show-failure title result)
  (define reason
    (string-trim (string-append (get-output-string (result-error-output result))
                                (get-output-string (result-output result)))))
  ((current-message-box) title reason "ok" #f #f #f '(default=1 stop))
  (void))
