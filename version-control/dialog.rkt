#lang racket/gui

(provide current-message-box
         confirm?)

(define current-message-box (make-parameter message-box/custom))

(define (confirm? title message action #:style [style '(no-default)])
  (equal? 1 ((current-message-box) title message action "Cancel" #f #f style)))
