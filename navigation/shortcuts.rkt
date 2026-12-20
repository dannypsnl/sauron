#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define toggle-window-key (shortcut #\b #:command? #t))
(define back-key (shortcut #\b #:command? #t #:shift? #t))
(define forward-key (shortcut #\j #:command? #t #:shift? #t))
(define go-key (shortcut #\return))
