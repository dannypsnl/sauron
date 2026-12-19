#lang racket/base
(provide make-record
         (struct-out record)
         (struct-out file-references))
(require data/interval-map)

(define (make-record #:doc [doc (make-interval-map)]
                     #:defs [defs (make-interval-map)]
                     #:requires [requires (make-hash)]
                     #:refs [refs (hash)]
                     #:text [text #""])
  (record doc
          defs
          requires
          refs
          text))

(struct record
  (doc
    defs
    requires
    refs
    text)
  #:transparent)

(struct file-references (path text spans) #:transparent)
