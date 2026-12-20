#lang racket/gui

(module+ main
  (require "frame.rkt")

  (define file
    (command-line #:program "editor" #:args (file) (path->complete-path file)))
  (define frame (new editor-frame% [file file] [width 900] [height 700]))
  (send frame open-drawing!)
  (send frame show #t))
