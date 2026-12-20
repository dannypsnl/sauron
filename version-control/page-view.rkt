#lang racket/base

(provide page-view
         page-extent)

(require racket/list
         racket/match
         "../drawing/layout.rkt"
         "model.rkt"
         "repository.rkt"
         "shortcuts.rkt"
         "diff.rkt")

(define gap 10)
(define cross-width 24)

(struct numbering (old new cells))

(define numberings (make-weak-hasheq))
(define (numbering-of rows)
  (hash-ref! numberings rows
             (λ ()
               (define (digits number) (if number (string-length (number->string number)) 0))
               (for/fold ([old 0] [new 0] [cells 0] #:result (numbering old new cells))
                         ([line (in-vector rows)] #:when (diff-line? line))
                 (values (max old (digits (diff-line-old line)))
                         (max new (digits (diff-line-new line)))
                         (max cells (for/sum ([char (in-string (diff-line-text line))])
                                      (if (char<? char #\u1100) 1 2))))))))

(define (digit-width type) ((type-measure type) 'code "0"))

(define (text-left type rows)
  (match-define (numbering old new _) (numbering-of rows))
  (define (column digits) (if (zero? digits) 0 (+ gap (* digits (digit-width type)))))
  (+ margin (column old) (column new) (if (= old new 0) 0 (+ gap gap))))

(define (page-row-height type rows)
  (if (and (positive? (vector-length rows)) (commit? (vector-ref rows 0)))
      (row-height type)
      ((type-line-height type) 'code)))

(define (page-extent type rows width height)
  (define content-width
    (+ (text-left type rows) margin (* (digit-width type) (numbering-cells (numbering-of rows)))))
  (values (max 0 (- height header-height))
          (+ (* (vector-length rows) (page-row-height type rows)) gap)
          (max 0 (- content-width width))))

(define (page-view type width height shown #:hovered hovered #:scroll scroll #:scroll-x scroll-x)
  (match-define (page key title detail offered rows note) shown)
  (define-values (viewport content _) (page-extent type rows width height))
  (append
   (header-items type key title detail offered hovered width)
   (list (clip 1 header-height (- width 1) viewport
               (append (row-items type rows width viewport scroll scroll-x)
                       (if note
                           (wrapped-words type note 40 (+ header-height (* viewport 1/3)) (- width 80) 'ui 'dim)
                           '()))))
   (scrollbar width header-height viewport content scroll 'thumb hovered)))

(define (header-items type key title detail offered hovered width)
  (define middle (/ header-height 2))
  (define cross-left (- width margin cross-width))
  (define button-items
    (if offered
        (button type (action-label offered) (- cross-left gap) middle 'go-ahead
                #:tip (tip (if (eq? key 'outgoing) "Send these commits to the remote" "Bring these commits into the branch") #f)
                #:look (if (action-enabled? offered) 'primary 'disabled) #:hovered hovered)
        '()))
  (define right (- (if offered (fill-x (first button-items)) cross-left) gap))
  (define title-items
    (cond
      [(not title) '()]
      [(string? key) (path-words type key margin middle (- right margin) 'bold)]
      [else (list (words margin middle (shorten type 'bold title (- right margin) 'end) 'bold 'text))]))
  (define detail-left
    (for/fold ([left margin]) ([item (in-list title-items)])
      (+ left ((type-measure type) 'bold (words-text item)))))
  (append
   (list (fill 0 0 width header-height 0 'header)
         (separator (sub1 header-height) width))
   title-items
   (if detail
       (list (words (+ detail-left gap) middle
                    (shorten type 'small (string-append "← " detail) (- right detail-left gap) 'start) 'small 'dim))
       '())
   button-items
   (cross-items type cross-left middle hovered)))

(define (cross-items type left middle hovered)
  (define top (- middle (/ cross-width 2)))
  (append
   (if (eq? hovered 'leave) (list (fill left top cross-width cross-width 5 'hovered)) '())
   (list (words (+ left (/ (- cross-width ((type-measure type) 'ui "✕")) 2)) middle "✕" 'ui 'dim)
         (tipped left top cross-width cross-width (tip "Back to the code" leave-key))
         (target left top cross-width cross-width 'leave))))

(define (row-items type rows width viewport scroll scroll-x)
  (define height (page-row-height type rows))
  (define first-row (floor (/ scroll height)))
  (define last-row (min (vector-length rows) (ceiling (/ (+ scroll viewport) height))))
  (define visible
    (for/list ([index (in-range (inexact->exact first-row) (inexact->exact last-row))])
      (cons (+ header-height (- (* index height) scroll)) (vector-ref rows index))))
  (define left (text-left type rows))
  (append
   (append* (for/list ([placed (in-list visible)])
              (match-define (cons top row) placed)
              (if (commit? row)
                  (commit-items type row top height width)
                  (gutter-items type row (numbering-of rows) top height width left))))
   (list (clip left header-height (- width left) viewport
               (for/list ([placed (in-list visible)] #:when (diff-line? (cdr placed)))
                 (match-define (cons top (diff-line kind _ _ text)) placed)
                 (words (- left scroll-x) (+ top (/ height 2)) text 'code
                        (if (memq kind '(hunk remark)) 'dim 'text)))))))

(define (gutter-items type line numbering top height width left)
  (match-define (diff-line kind old new _) line)
  (define middle (+ top (/ height 2)))
  (define (number-item number right)
    (define text (number->string number))
    (words (- right ((type-measure type) 'code text)) middle text 'code 'faint))
  (define signs-left (- left gap gap))
  (define new-digits (numbering-new numbering))
  (append
   (case kind
     [(added) (list (fill 0 top width height 0 'added-tint)
                    (words (+ signs-left 8) middle "+" 'code 'added))]
     [(removed) (list (fill 0 top width height 0 'removed-tint)
                      (words (+ signs-left 8) middle "-" 'code 'deleted))]
     [(hunk) (list (fill 0 top width height 0 'header)
                   (words margin middle "⋯" 'code 'faint))]
     [else '()])
   (if old
       (list (number-item old (if (zero? new-digits) signs-left (- signs-left gap (* new-digits (digit-width type))))))
       '())
   (if new (list (number-item new signs-left)) '())))

(define (commit-items type row top height width)
  (match-define (commit hash subject origin) row)
  (define middle (+ top (/ height 2)))
  (define measure (type-measure type))
  (define origin-width (measure 'small origin))
  (define subject-left (+ margin (measure 'code hash) gap))
  (define origin-left (- width margin origin-width))
  (define origin-fits? (> (- origin-left subject-left) (* 2 origin-width)))
  (list* (words margin middle hash 'code 'accent-text)
         (words subject-left middle
                (shorten type 'ui subject (- (if origin-fits? origin-left width) subject-left gap) 'end) 'ui 'text)
         (if origin-fits? (list (words origin-left middle origin 'small 'dim)) '())))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 17)))
  (define long-diff
    (for/vector ([i (in-range 1 10001)])
      (case (modulo i 3)
        [(0) (diff-line 'added #f i "(added)")]
        [(1) (diff-line 'removed i #f "(removed)")]
        [else (diff-line 'context i i "(context)")])))
  (define (view rows #:title [title "Title"] #:key [key 'outgoing] #:detail [detail #f] #:action [offered #f]
                #:note [note #f] #:scroll [scroll 0] #:scroll-x [scroll-x 0] #:width [width 500])
    (page-view fixed width 400 (page key title detail offered rows note)
               #:hovered #f #:scroll scroll #:scroll-x scroll-x))
  (define (flatten-clips items)
    (append-map (λ (item) (if (clip? item) (flatten-clips (clip-items item)) (list item))) items))
  (define (all-words items) (filter words? (flatten-clips items)))
  (define (texts items) (map words-text (all-words items)))
  (test-case "only visible lines of a long diff are laid out"
    (define-values (viewport content content-x) (page-extent fixed long-diff 500 400))
    (check-equal? content-x 0)
    (for ([scroll (list 0 1234.5 (- content viewport))] [shown '("1" "74" "10000")])
      (define items (view long-diff #:scroll scroll))
      (check-true (<= (length (flatten-clips items)) 150))
      (check-not-false (member shown (texts items))))))
