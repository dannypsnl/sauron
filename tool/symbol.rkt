#lang racket/base
(provide tool@)
(require racket/unit
         drracket/tool
         "../symbol/popup.rkt")

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (phase1)
    (drracket:get/extend:extend-definitions-text symbol-popup-mixin)
    (drracket:get/extend:extend-interactions-text symbol-popup-mixin))
  (define (phase2) (void)))
