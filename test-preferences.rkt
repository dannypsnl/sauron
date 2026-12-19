#lang racket/base
(provide isolate-preferences!)
(require framework/preferences)

(define (isolate-preferences!)
  (preferences:low-level-get-preference (λ (_name [default (λ () #f)]) (default)))
  (preferences:low-level-put-preferences void)
  (preferences:current-layer (preferences:new-layer (preferences:current-layer))))
