#lang racket/gui

(provide current-message-box
         confirm?
         show-notice
         show-failure)

(require sauron/cmd/execute)

(define current-message-box (make-parameter message-box/custom))

(define (confirm? title message action #:style [style '(no-default)])
  (equal? 1 ((current-message-box) title message action "cancel" #f #f style)))

(define (show-notice title message)
  ((current-message-box) title message "ok" #f #f #f '(default=1))
  (void))

(define (show-failure title result)
  (define reason
    (string-trim (string-append (get-output-string (result-error-output result))
                                (get-output-string (result-output result)))))
  ((current-message-box) title reason "ok" #f #f #f '(default=1 stop))
  (void))
