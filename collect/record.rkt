#lang racket/base
(provide make-record
         (struct-out record))
(require data/interval-map)

(define (make-record #:doc [doc (make-interval-map)]
                     #:defs [defs (make-interval-map)]
                     #:requires [requires (make-hash)]
                     #:refs [refs (hash)])
  (record doc
          defs
          requires
          refs))

(struct record
  (doc
    defs
    requires
    refs)
  #:transparent)
