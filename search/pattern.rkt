#lang racket/base

(provide (struct-out query)
         compile-query
         not-text
         find-matches
         replacement
         match-at-or-after
         match-before
         shift-matches
         shift-range
         within)

(require racket/list
         racket/match
         racket/string
         racket/vector)

(struct query (text case? words? regexp?) #:transparent)

(define not-text #\uFFFC)
(define between-words "[][\\s(){}\"'`,;:.#@|\\\\，。、；：！？「」『』（）]")
(define word-start (format "(?:^|(?<=~a)|(?=~a))" between-words between-words))
(define word-end (format "(?:$|(?=~a)|(?<=~a))" between-words between-words))

(define (compile-query asked)
  (match-define (query text case? words? regexp?) asked)
  (cond
    [(string=? text "") #f]
    [else
     (with-handlers ([exn:fail? (λ (e) (reason-of e))])
       (define pattern (if regexp? (begin (pregexp text) text) (regexp-quote text)))
       (define cased (format "(?~a:~a)" (if case? "-i" "i") pattern))
       (pregexp (if words? (string-append word-start cased word-end) cased)))]))

(define (reason-of problem)
  (define reason (first (string-split (exn-message problem) "\n")))
  (string-replace (regexp-replace #rx"^[a-z-]+: " reason "") "`" ""))

(define (find-matches text pattern)
  (define length (string-length text))
  (define (line-end from)
    (let search ([at from])
      (if (or (= at length) (char=? (string-ref text at) #\newline)) at (search (add1 at)))))
  (define (text-only? found)
    (for/and ([character (in-string text (car found) (cdr found))])
      (not (char=? character not-text))))
  (let search ([start 0] [found '()])
    (define end (line-end start))
    (define in-line
      (for/fold ([found found]) ([position (in-list (regexp-match-positions* pattern text start end))]
                                 #:when (< (car position) (cdr position))
                                 #:when (text-only? position))
        (cons position found)))
    (if (= end length)
        (list->vector (reverse in-line))
        (search (add1 end) in-line))))

(define (replacement text pattern found template)
  (match-define (cons start end) found)
  (define (line-edge from step edge at)
    (let search ([position from])
      (if (or (= position edge) (char=? (string-ref text (+ position at)) #\newline)) position (search (+ position step)))))
  (define line-start (line-edge start -1 0 -1))
  (define line-end (line-edge end 1 (string-length text) 0))
  (define replaced
    (regexp-replace pattern (substring text start line-end) template
                    (string->bytes/utf-8 (substring text line-start start))))
  (substring replaced 0 (- (string-length replaced) (- line-end end))))

(define (count-until matches reached?)
  (let search ([low 0] [high (vector-length matches)])
    (define middle (quotient (+ low high) 2))
    (cond
      [(= low high) low]
      [(reached? (vector-ref matches middle)) (search low middle)]
      [else (search (add1 middle) high)])))

(define (match-at-or-after matches position)
  (define index (count-until matches (λ (found) (> (cdr found) position))))
  (and (positive? (vector-length matches)) (if (= index (vector-length matches)) 0 index)))

(define (match-before matches position)
  (define index (count-until matches (λ (found) (>= (car found) position))))
  (and (positive? (vector-length matches)) (sub1 (if (zero? index) (vector-length matches) index))))

(define (within range matches)
  (match-define (cons start end) range)
  (vector-filter (λ (found) (and (<= start (car found)) (<= (cdr found) end))) matches))

(define (shift-range range start change)
  (match-define (cons from to) range)
  (cons (if (<= from start) from (max start (+ from change)))
        (if (< to start) to (max start (+ to change)))))

(define (shift-matches matches edits)
  (define (shift found start change)
    (match-define (cons from to) found)
    (cond
      [(>= start to) found]
      [(<= (if (negative? change) (- start change) start) from) (cons (+ from change) (+ to change))]
      [else #f]))
  (define (shift-all found)
    (for/fold ([found found]) ([edit (in-list edits)] #:break (not found))
      (shift found (car edit) (cdr edit))))
  (if (null? edits)
      matches
      (vector-filter values (vector-map shift-all matches))))

(module+ test
  (require rackunit)

  (define (found text asked #:case? [case? #f] #:words? [words? #f] #:regexp? [regexp? #f])
    (for/list ([position (find-matches text (compile-query (query asked case? words? regexp?)))])
      (substring text (car position) (cdr position))))
  (define (positions text asked #:words? [words? #f] #:regexp? [regexp? #f])
    (vector->list (find-matches text (compile-query (query asked #f words? regexp?)))))

  (test-case "without regular expressions every character stands for itself"
    (check-equal? (found "(f . x) f.x fax" "f.x") '("f.x"))
    (check-equal? (positions "a\\1 (b" "\\1 (") '((1 . 5))))

  (test-case "a whole word is a whole Racket name"
    (check-equal? (positions "set set! set-a! (set) \"set\" a/set set." "set" #:words? #t)
                  '((0 . 3) (17 . 20) (23 . 26) (34 . 37)))
    (check-equal? (positions "面積 總面積 面積圖，面積。" "面積" #:words? #t) '((0 . 2) (11 . 13)))
    (check-equal? (positions "(define a) (defined b)" "(define" #:words? #t) '((0 . 7)))
    (check-equal? (found "ab a abc" "a|ab" #:words? #t #:regexp? #t) '("ab" "a")))

  (test-case "a regular expression works line by line"
    (check-equal? (positions "one\ntwo\none two" "^\\w+" #:regexp? #t) '((0 . 3) (4 . 7) (8 . 11)))
    (check-equal? (positions "one\ntwo\none two" "two$" #:regexp? #t) '((4 . 7) (12 . 15)))
    (check-equal? (positions "a\n\nb" "\\s*" #:regexp? #t) '()))

  (test-case "parts of the match can be used in what replaces it, as in regexp-replace"
    (define (replaced text asked template #:words? [words? #f])
      (define pattern (compile-query (query asked #t words? #t)))
      (for/list ([found (find-matches text pattern)])
        (replacement text pattern found template)))
    (check-equal? (replaced "area-1 x\narea-2" "(\\w+)-(\\d)" "\\2-\\1") '("1-area" "2-area"))
    (check-equal? (replaced "ab" "." "<&\\0\\&\\\\>") '("<aa&\\>" "<bb&\\>"))
    (check-equal? (replaced "面積 1 2" "(?<=面積 )(\\d)" "n\\1") '("n1"))
    (check-equal? (replaced "aa a" "^(a)" "\\1b") '("ab"))
    (check-equal? (replaced "ab abc" "(a|ab)" "<\\1>" #:words? #t) '("<ab>"))))
