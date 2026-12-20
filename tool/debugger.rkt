#lang racket/base
(provide tool@)
(require racket/class
         racket/unit
         drracket/tool
         "../debugger/breakpoint-table.rkt"
         "../debugger/frame.rkt")

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (in-module-language? definitions)
    (is-a? (drracket:language-configuration:language-settings-language (send definitions get-next-settings))
           drracket:module-language:module-language<%>))

  (define (phase1)
    (drracket:get/extend:extend-tab breakpoint-table-mixin)
    (drracket:get/extend:extend-unit-frame (debugger-frame-mixin in-module-language?)))
  (define (phase2) (void)))
