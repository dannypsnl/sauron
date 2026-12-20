#lang racket/base

(provide (all-defined-out))

(require "../drawing/shortcut.rkt")

(define commit-key (shortcut #\return #:command? #t))
(define leave-key (shortcut 'escape))
(define stage-key (shortcut #\space))
(define open-key (shortcut #\return))
