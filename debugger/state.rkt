#lang racket/base

(provide (struct-out breakpoint)
         (struct-out call)
         (struct-out variable))

(struct breakpoint (owner position file line code column) #:transparent)
(struct call (code file line) #:transparent)
(struct variable (name value kind) #:transparent)
