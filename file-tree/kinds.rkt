#lang racket/base

(provide kind-of-file)

(define (kind-of-file name)
  (cond
    [(regexp-match? #rx"^[.]git" name) 'git]
    [(regexp-match? #px"(?i:[.](rkt[ld]?|scrbl|ss|scm|rhm|js|ts|jsx|tsx|css|html|json|py|rb|rs|go|c|h|cc|cpp|hpp|java|sh|lean))$" name) 'code]
    [(regexp-match? #px"(?i:[.](md|txt|log|org|tex))$" name) 'text]
    [else 'document]))
