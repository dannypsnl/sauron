#lang racket/base

(provide search-view
         least-width
         one-row
         two-rows
         box-top
         box-height
         box-radius)

(require racket/match
         "keys.rkt"
         "../drawing/layout.rkt")

(define-values (one-row second-row) (values 38 32))
(define two-rows (+ one-row second-row))
(define-values (box-top box-height box-radius) (values 6 26 5))
(define-values (button-size icon-size gap) (values 24 16 2))
(define toggle-step (+ button-size gap))
(define box-right (+ (* 3 toggle-step) 4))
(define after-box (+ box-right 8))
(define least-width 362)

(define (search-view type width height
                     #:replace? replace? #:selection selection #:case? case? #:words? words? #:regexp? regexp?
                     #:trouble trouble #:asked? asked? #:index index #:count count
                     #:hovered hovered)
  (define-values (middle replace-middle)
    (let ([middle (/ box-height 2)]) (values (+ box-top middle) (+ one-row middle))))
  (define (square x middle value on? shown-tip)
    (define top (- middle (/ button-size 2)))
    (define background (cond [on? 'selected] [(equal? hovered value) 'hovered] [else #f]))
    (append (if background (list (fill x top button-size button-size 4 background)) '())
            (list (tipped x top button-size button-size shown-tip)
                  (target x top button-size button-size value))))
  (define (picture x middle value kind on? shown-tip)
    (append (square x middle value on? shown-tip)
            (list ((if on? lit-icon icon) (+ x (/ (- button-size icon-size) 2)) middle icon-size kind))))
  (define (letters x value text on? shown-tip)
    (define text-width ((type-measure type) 'ui text))
    (define left (+ x (/ (- button-size text-width) 2)))
    (append (square x middle value on? shown-tip)
            (list (words left middle text 'ui (if on? 'accent-text 'dim)))
            (if (eq? value 'words)
                (list (fill left (+ middle 8) text-width 1 0 (if on? 'accent-text 'dim)))
                '())))
  (define close-left (- width 8 button-size))
  (define divider (+ after-box (* 2 toggle-step) 4))
  (define arrows (+ divider 5))
  (define count-left (+ arrows (* 2 toggle-step) 6))
  (define-values (told color)
    (cond
      [trouble (values trouble 'danger)]
      [(not asked?) (values "" 'dim)]
      [index (values (format "~a/~a" (add1 index) count) 'dim)]
      [else (values "No results" 'danger)]))
  (define told-room (- close-left count-left 8))
  (append
   (end-of-box box-top)
   (letters 0 'case "Aa" case? (tip "Match Case" case-key))
   (letters toggle-step 'words "wd" words? (tip "Match Whole Words" words-key))
   (letters (* 2 toggle-step) 'regexp ".*" regexp? (tip "Use Regular Expressions" regexp-key))
   (picture after-box middle 'replace 'replace replace? (tip "Toggle Replace" replace-key))
   (let ([x (+ after-box toggle-step)])
     (if (eq? selection 'none)
         (list (icon (+ x (/ (- button-size icon-size) 2)) middle icon-size 'selection)
               (tipped x (- middle (/ button-size 2)) button-size button-size
                       (tip "Select code first to search only there" selection-key)))
         (picture x middle 'selection 'selection (eq? selection 'on) (tip "Toggle Search Selection" selection-key))))
   (list (fill divider (- middle 8) 1 16 0 'border))
   (picture arrows middle 'previous 'previous #f (tip "Previous Match" previous-key))
   (picture (+ arrows toggle-step) middle 'next 'next #f (tip "Next Match" next-key))
   (list (words count-left middle (shorten type 'ui told told-room 'end) 'ui color))
   (if trouble (list (tipped count-left box-top told-room box-height (tip trouble #f))) '())
   (picture close-left middle 'close 'close #f (tip "Close" leave-key))
   (if replace?
       (append
        (end-of-box one-row)
        (picture after-box replace-middle 'replace-next 'replace-next #f (tip "Replace Next Match" enter-key))
        (picture (+ after-box toggle-step) replace-middle 'replace-all 'replace-all #f
                 (tip "Replace All Matches" command+enter-key)))
       '())
   (list (separator (sub1 height) width))))

(define (end-of-box top)
  (list (fill -20 top (+ box-right 20) box-height box-radius 'border)
        (fill -19 (add1 top) (+ box-right 18) (- box-height 2) (sub1 box-radius) 'background)))

(module+ test
  (require racket/list
           rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 16)))
  (define (view #:width [width 360] #:trouble [trouble #f] #:asked? [asked? #t] #:index [index #f] #:count [count 0]
                #:words? [words? #f] #:replace? [replace? #f]
                #:selection [selection 'off])
    (search-view fixed width (if replace? two-rows one-row) #:replace? replace? #:selection selection #:case? #f #:words? words? #:regexp? #f
                 #:trouble trouble #:asked? asked? #:index index #:count count #:hovered #f))
  (define (told items)
    (words-text (last (filter words? items))))
  (define (tips items)
    (for/list ([item items] #:when (tipped? item)) (tip-text (tipped-tip item))))

  (test-case "the bar tells which match is the current one, that there is none, or what is wrong"
    (check-equal? (told (view #:index 0 #:count 8)) "1/8")
    (check-equal? (told (view)) "No results")
    (check-equal? (told (view #:asked? #f)) "")
    (check-equal? (told (view #:width 600 #:trouble "missing closing square bracket")) "missing closing square bracket"))

  (test-case "a long reason is shortened before the cross, the tip has all of it"
    (define items (view #:width least-width #:trouble "missing closing square bracket"))
    (check-regexp-match #rx"…$" (told items))
    (check-not-false (member "missing closing square bracket" (tips items))))

  (test-case "every control has a tip and can be clicked, also in the narrowest bar"
    (define items (view #:width least-width #:index 9999 #:count 99999 #:replace? #t))
    (check-equal? (tips items)
                  '("Match Case" "Match Whole Words" "Use Regular Expressions" "Toggle Replace"
                    "Toggle Search Selection" "Previous Match" "Next Match" "Close" "Replace Next Match" "Replace All Matches"))
    (for ([item items] #:when (tipped? item))
      (match-define (tipped left top width height _) item)
      (check-true (<= 0 left (+ left width) least-width))
      (check-not-false (target-at items (+ left 12) (+ top 12)))))

  (test-case "a toggle that is on looks different"
    (check-not-equal? (view #:words? #t) (view)))

  (test-case "without a selection its button does nothing and tells why"
    (define items (view #:selection 'none))
    (define shown (findf (λ (item) (and (tipped? item) (regexp-match? #rx"^Select code" (tip-text (tipped-tip item))))) items))
    (check-not-false shown)
    (check-false (target-at items (+ (tipped-x shown) 12) (+ (tipped-y shown) 12)))))
