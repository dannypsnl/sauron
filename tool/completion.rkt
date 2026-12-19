#lang racket/base
(provide tool@)
(require racket/unit
         drracket/tool
         "../completion-menu.rkt")

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (phase1)
    (drracket:get/extend:extend-definitions-text completion-menu-mixin)
    (drracket:get/extend:extend-interactions-text completion-menu-mixin))
  (define (phase2) (void)))
