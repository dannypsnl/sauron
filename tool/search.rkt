#lang racket/base
(provide tool@)
(require racket/unit
         drracket/tool
         "../search/marks.rkt")

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (phase1)
    (drracket:get/extend:extend-definitions-text searched-text-mixin)
    (drracket:get/extend:extend-interactions-text searched-text-mixin))
  (define (phase2) (void)))
