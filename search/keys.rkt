#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define find-key (shortcut #\f #:command? #t))
(define next-key (shortcut #\g #:command? #t))
(define previous-key (shortcut #\g #:command? #t #:shift? #t))
(define case-key (shortcut #\c #:command? #t #:option? #t))
(define words-key (shortcut #\w #:command? #t #:option? #t))
(define regexp-key (shortcut #\x #:command? #t #:option? #t))
(define selection-key (shortcut #\l #:command? #t #:option? #t))
(define enter-key (shortcut #\return))
(define command+enter-key (shortcut #\return #:command? #t))
(define shift+enter-key (shortcut #\return #:shift? #t))
(define replace-key (shortcut #\h #:command? #t #:shift? #t))
(define other-field-key (shortcut #\tab))
(define leave-key (shortcut 'escape))
