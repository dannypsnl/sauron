#lang racket/base
(provide make-record
         (struct-out record)
         (struct-out file-references)
         (struct-out file-requires))
(require data/interval-map)

(define (make-record #:doc [doc (make-interval-map)]
                     #:defs [defs (make-interval-map)]
                     #:requires [requires (make-hash)]
                     #:refs [refs (hash)]
                     #:binders [binders (make-interval-map)]
                     #:text [text #""])
  (record doc
          defs
          requires
          refs
          binders
          text))

(struct record
  (doc
    defs
    requires
    refs
    binders
    text)
  #:transparent)

(struct file-references (path text spans) #:transparent)
(struct file-requires (path text spans) #:transparent)
