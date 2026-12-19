#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define commit-key (shortcut #\return #:command? #t))
(define outgoing-key (shortcut #\k #:command? #t #:shift? #t))
(define incoming-key (shortcut #\p #:command? #t #:shift? #t))
(define toggle-window-key (shortcut #\k #:command? #t))
(define stage-key (shortcut #\space))
(define open-key (shortcut #\return))
