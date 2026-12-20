#lang racket/base

(provide branch-choices
         choices-view
         choices-extent
         offset-to-show-choice
         (struct-out choice))

(require racket/list
         racket/math
         racket/string
         "../drawing/layout.rkt")

(struct choice (kind name) #:transparent)

(define icon-size 15)
(define name-left (+ margin icon-size 8))

(define (branch-choices branches typed)
  (define wanted (string-trim typed))
  (define found (filter (λ (name) (string-contains? (string-downcase name) (string-downcase wanted))) branches))
  (append (for/list ([name (in-list found)]) (choice 'switch name))
          (if (or (string=? wanted "") (member wanted branches))
              '()
              (list (choice 'create (string-normalize-spaces wanted #px"\\s+" "-"))))))

(define (choice-height type) (+ (row-height type) 2))

(define (choices-extent type count height)
  (values height (* count (choice-height type))))

(define (offset-to-show-choice type index height scroll)
  (define top (* index (choice-height type)))
  (max (min scroll top) (- (+ top (choice-height type)) height)))

(define (choices-view type width height
                      #:choices choices #:message message #:current current #:selected selected #:hovered hovered #:scroll scroll)
  (define each (choice-height type))
  (define-values (viewport content) (choices-extent type (length choices) height))
  (define hidden (min (length choices) (max 0 (exact-floor (/ scroll each)))))
  (define shown (take-at-most (drop choices hidden) (+ 2 (exact-ceiling (/ height each)))))
  (append
   (if (null? choices)
       (wrapped-words type message margin each (max 1 (- width (* 2 margin))) 'ui 'dim)
       '())
   (list (clip 0 0 width height
               (append*
                (for/list ([shown-choice (in-list shown)] [index (in-naturals hidden)])
                  (choice-items type shown-choice (- (* index each) scroll) width each
                                #:current? (equal? (choice-name shown-choice) current)
                                #:selected? (= index selected) #:hovered? (equal? shown-choice hovered))))))
   (scrollbar width 0 viewport content scroll 'thumb hovered)))

(define (choice-items type shown top width height #:current? current? #:selected? selected? #:hovered? hovered?)
  (define middle (+ top (/ height 2)))
  (define label
    (if (eq? (choice-kind shown) 'create)
        (format "Create “~a”" (choice-name shown))
        (choice-name shown)))
  (define note (if current? "current" ""))
  (define note-width (if current? (+ ((type-measure type) 'small note) 8) 0))
  (append
   (cond
     [selected? (list (fill 4 top (- width 8) height 4 'selected))]
     [hovered? (list (fill 4 top (- width 8) height 4 'hovered))]
     [else '()])
   (if (eq? (choice-kind shown) 'create) '() (list (icon margin middle icon-size 'git)))
   (list (words (if (eq? (choice-kind shown) 'create) margin name-left) middle
                (shorten type 'ui label (max 0 (- width name-left margin note-width)) 'end) 'ui 'text))
   (if current? (list (words (- width margin note-width -8) middle note 'small 'dim)) '())
   (list (target 0 top width height shown))))

(define (take-at-most items most)
  (if (> (length items) most) (take items most) items))

(module+ test
  (require rackunit)

  (define branches '("main" "feature/search" "Search-bar"))
  (define (offered typed)
    (for/list ([offer (in-list (branch-choices branches typed))]) (list (choice-kind offer) (choice-name offer))))

  (test-case "typing narrows the branches, a name that does not exist can be created"
    (check-equal? (offered "") '((switch "main") (switch "feature/search") (switch "Search-bar")))
    (check-equal? (offered "search") '((switch "feature/search") (switch "Search-bar") (create "search")))
    (check-equal? (offered " main ") '((switch "main")))
    (check-equal? (offered "fix it  now") '((create "fix-it-now"))))

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 16.5)))
  (define many (for/list ([i 1000]) (choice 'switch (format "branch-~a" i))))

  (test-case "only visible branches are laid out, the chosen one among them"
    (for ([index '(0 500 999)])
      (define scroll (offset-to-show-choice fixed index 200.0 0.0))
      (define shown
        (for*/list ([item (choices-view fixed 300.0 200.0 #:choices many #:message "" #:current "main" #:selected index #:hovered #f #:scroll scroll)]
                    #:when (clip? item) [inner (clip-items item)] #:when (target? inner))
          inner))
      (check-true (< (length shown) 20))
      (define chosen (findf (λ (found) (equal? (target-value found) (list-ref many index))) shown))
      (check-true (<= 0 (target-y chosen) (- 200 (target-height chosen)))))))
