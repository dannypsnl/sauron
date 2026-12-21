#lang racket/base
(provide isolate-preferences!
         call-with-isolated-preferences
         call-with-extra-keys
         look-of-drracket?)
(require racket/class
         racket/gui/base
         framework/preferences
         (only-in framework keymap:get-user))

(define (look-of-drracket? name)
  (regexp-match? #rx"framework:(color-scheme|white-on-black|standard-style-list)" (symbol->string name)))

(define (isolate-preferences! #:except [read? (λ (_name) #f)])
  (define read-preference (preferences:low-level-get-preference))
  (preferences:low-level-get-preference
   (λ (name [default (λ () #f)])
     (if (read? name) (read-preference name default) (default))))
  (preferences:low-level-put-preferences void)
  (preferences:current-layer (preferences:new-layer (preferences:current-layer))))

(define (call-with-isolated-preferences use)
  (parameterize ([preferences:low-level-get-preference (λ (_name [default (λ () #f)]) (default))]
                 [preferences:low-level-put-preferences void]
                 [preferences:current-layer (preferences:new-layer (preferences:current-layer))])
    (use)))

(define (call-with-extra-keys keys use)
  (define extra (new keymap%))
  (send extra add-function "nothing" void)
  (for ([key (in-list keys)])
    (send extra map-function key "nothing"))
  (dynamic-wind
   (λ () (send (keymap:get-user) chain-to-keymap extra #t))
   use
   (λ () (send (keymap:get-user) remove-chained-keymap extra))))
