#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define toggle-window-key (shortcut #\m #:command? #t))
(define open-key (shortcut #\return))
(define remove-key (shortcut #\backspace #:command? #t))
(define rename-key (shortcut #\r #:command? #t))
(define open-folder-key (shortcut #\o #:command? #t))
(define new-project-key (shortcut #\n #:command? #t))
(define create-key (shortcut #\return #:command? #t))
(define back-key (shortcut 'escape))
