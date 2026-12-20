#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define back-key (shortcut #\b #:command? #t #:shift? #t))
(define forward-key (shortcut #\j #:command? #t #:shift? #t))
(define side-panel-key (shortcut #\y #:command? #t #:shift? (eq? (system-type) 'windows)))
