#lang racket/base

(provide parse-git-status
         (struct-out change))

(require racket/match
         racket/string)

(struct change (kind staged filename renamed-from) #:transparent)

(define (parse-git-status output)
  (let parse ([fields (string-split output "\0")])
    (match fields
      ['() '()]
      [(cons (regexp #px"^([ MTADRCU?!])([ MTADRCUm?!]) (.+)$" (list _ index work-tree filename)) rest)
       (define states (list index work-tree))
       (define kind (kind-of states))
       (define (listed renamed-from)
         (change kind (staged-of kind states) filename renamed-from))
       (cond
         [(member "R" states) (cons (listed (car rest)) (parse (cdr rest)))]
         [(member "C" states) (cons (listed #f) (parse (cdr rest)))]
         [else (cons (listed #f) (parse rest))])]
      [(cons entry _) (error 'unknown-format entry)])))

(define (kind-of states)
  (cond
    [(or (member "U" states) (member states '(("A" "A") ("D" "D")))) 'conflict]
    [(member "R" states) 'renamed]
    [(or (equal? states '("?" "?")) (member "A" states) (member "C" states)) 'added]
    [(member "D" states) 'deleted]
    [else 'modified]))

(define (staged-of kind states)
  (match states
    [_ #:when (eq? kind 'conflict) 'none]
    [(list (or " " "?") _) 'none]
    [(list _ " ") 'all]
    [_ 'part]))

(module+ test
  (require rackunit)

  (test-case "parse git: the old path of a rename or a copy is not an entry"
    (check-equal? (parse-git-status "R  new\0old\0C  copy\0origin\0RM b\0a\0 D gone\0UU both\0?? z\0")
                  (list (change 'renamed 'all "new" "old")
                        (change 'added 'all "copy" #f)
                        (change 'renamed 'part "b" "a")
                        (change 'deleted 'none "gone" #f)
                        (change 'conflict 'none "both" #f)
                        (change 'added 'none "z" #f))))

  (test-case "parse git: file names are kept as they are"
    (for ([name '("two words" " leading" "trailing " "a -> b" "line\nbreak" "中文" "\"quoted\"")])
      (check-equal? (parse-git-status (format " M ~a\0" name))
                    (list (change 'modified 'none name #f)))))

  (test-case "parse git: unknown format"
    (check-exn exn:fail? (λ () (parse-git-status "fatal: not a status")))))
