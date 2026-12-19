#lang racket/base

(provide parse-git-status
         (struct-out change))

(require racket/match
         racket/string)

(struct change (status filename renamed-from) #:transparent)

(define (parse-git-status output)
  (let parse ([fields (string-split output "\0")])
    (match fields
      ['() '()]
      [(cons (regexp #px"^([ MTADRCU?!])([ MTADRCUm?!]) (.+)$" (list _ index work-tree filename)) rest)
       (define status (if (equal? work-tree " ") 'ready 'changes))
       (define states (list index work-tree))
       (cond
         [(member "R" states) (cons (change status filename (car rest)) (parse (cdr rest)))]
         [(member "C" states) (cons (change status filename #f) (parse (cdr rest)))]
         [else (cons (change status filename #f) (parse rest))])]
      [(cons entry _) (error 'unknown-format entry)])))

(module+ test
  (require rackunit)

  (define (status-of state)
    (define moved? (regexp-match? #rx"[RC]" state))
    (change-status (car (parse-git-status (format "~a file\0~a" state (if moved? "old\0" ""))))))

  (for ([state '("M " "T " "A " "D " "R " "C ")])
    (test-case (format "parse git: ready ~s" state)
      (check-equal? (status-of state) 'ready)))

  (for ([state (append '(" M" " T" " A" " D" " R" " C" " m" " ?" "??")
                       (for*/list ([index '("M" "T" "A" "R" "C")] [work-tree '("M" "T" "D")])
                         (string-append index work-tree))
                       '("DD" "AU" "UD" "UA" "DU" "AA" "UU"))])
    (test-case (format "parse git: changes ~s" state)
      (check-equal? (status-of state) 'changes)))

  (test-case "parse git: the old path of a rename or a copy is not an entry"
    (check-equal? (parse-git-status "R  new\0old\0C  copy\0origin\0RM b\0a\0?? z\0")
                  (list (change 'ready "new" "old")
                        (change 'ready "copy" #f)
                        (change 'changes "b" "a")
                        (change 'changes "z" #f))))

  (test-case "parse git: file names are kept as they are"
    (for ([name '("two words" " leading" "trailing " "a -> b" "line\nbreak" "中文" "\"quoted\"")])
      (check-equal? (parse-git-status (format " M ~a\0" name)) (list (change 'changes name #f)))))

  (test-case "parse git: nothing changed"
    (check-equal? (parse-git-status "") '()))

  (test-case "parse git: unknown format"
    (check-exn exn:fail? (λ () (parse-git-status "fatal: not a status")))))
