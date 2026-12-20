#lang racket/base

(provide list-view
         list-extent
         form-header-view
         form-labels-view
         choose-button-view
         form-view
         form-extent
         offset-to-show
         search-height
         field-height
         label-width
         above-fields
         choose-width
         (struct-out removal))

(require racket/list
         "../drawing/field.rkt"
         "../drawing/layout.rkt"
         "home.rkt"
         "new-project.rkt"
         "projects.rkt"
         "shortcuts.rkt"
         "templates.rkt")

(struct removal (project) #:transparent)

(define-values (search-height field-height label-width choose-width) (values 44 42 80 98))
(define-values (footer-height around-rows gap above-fields) (values 44 6 10 6))
(define field-text-left (+ label-width boxed-text-left))

(define (list-row-height type) (+ ((type-line-height type) 'ui) 12))

(define (rows-extent type count height)
  (values (max 0 height) (+ (* count (list-row-height type)) (* 2 around-rows))))

(define (offset-to-show type index viewport scroll)
  (define height (list-row-height type))
  (define bottom (+ (* (add1 index) height) (* 2 around-rows)))
  (max (min scroll (* index height)) (- bottom viewport)))

(define (rows-view type rows row-items width top height #:selected selected #:hovered hovered #:scroll scroll)
  (define-values (viewport content) (rows-extent type (length rows) height))
  (define row-height (list-row-height type))
  (cons
   (clip 0 top width viewport
         (for/fold ([items '()]) ([row (in-list rows)]
                                  [row-top (in-range (- (+ top around-rows) scroll) +inf.0 row-height)]
                                  #:when (< (- top row-height) row-top (+ top viewport)))
           (define background
             (cond [(equal? row selected) 'selected]
                   [(member hovered (list row (removal row))) 'hovered]
                   [else #f]))
           (append items
                   (if background (list (fill 4 row-top (- width 8) row-height 4 background)) '())
                   (list (target 0 row-top width row-height row))
                   (row-items row row-top (+ row-top (/ row-height 2))))))
   (scrollbar width top viewport content scroll 'thumb hovered)))

(define (footer-view type width height status status-color buttons)
  (define left (for/fold ([left (- width margin)]) ([item (in-list buttons)] #:when (fill? item)) (min left (fill-x item))))
  (define top (- height footer-height))
  (append (list (fill 0 top width footer-height 0 'header)
                (separator top width)
                (words margin (+ top (/ footer-height 2))
                       (shorten type 'small status (- left margin gap) 'end) 'small status-color))
          buttons))

(define (list-extent type found height)
  (rows-extent type (length found) (- height 1 footer-height)))

(define (list-view type width height #:found found #:selected selected #:missing missing #:typed typed
                   #:hovered hovered #:scroll scroll)
  (define measure (type-measure type))
  (define right (- width margin))
  (define rows-height (- height 1 footer-height))
  (define (button-at label right value shown-tip look)
    (button type label right (- height (/ footer-height 2)) value #:tip shown-tip #:look look #:hovered hovered))
  (define new-button
    (button-at "New Project…" right 'new-project (tip "Create a project from a template" new-project-key) 'primary))
  (define open-button
    (button-at "Open Folder…" (- (fill-x (first new-button)) 8) 'open-folder
               (tip "Open a folder and add it to this list" open-folder-key) 'plain))

  (define (project-items p top middle)
    (define-values (note note-color)
      (cond
        [(member hovered (list p (removal p))) (values "✕" (if (equal? hovered (removal p)) 'text 'dim))]
        [(project-missing? p) (values "folder not found" 'danger)]
        [(current-project? p) (values "current" 'faint)]
        [else (values "" 'faint)]))
    (define note-left (- right (measure 'small note)))
    (define name (shorten type 'bold (project-name p) (- note-left margin gap) 'end))
    (define folder-left (+ margin (measure 'bold name) gap))
    (define-values (remove-left row-height) (values (- right 18) (list-row-height type)))
    (append
     (list (words margin middle name 'bold (if (project-missing? p) 'faint 'text))
           (words note-left middle note 'small note-color))
     (if (> (- note-left folder-left gap) (* 4 margin))
         (list (words folder-left middle
                      (shorten type 'ui (abbreviate-home (project-path p)) (- note-left folder-left gap) 'start)
                      'ui (if (project-missing? p) 'faint 'dim)))
         '())
     (list (tipped remove-left top (- width remove-left) row-height
                   (tip "Remove from this list, the folder is kept" remove-key))
           (target remove-left top (- width remove-left) row-height (removal p)))))

  (define count (length found))
  (append
   (list (separator 0 width))
   (rows-view type found project-items width 1 rows-height
              #:selected selected #:hovered hovered #:scroll scroll)
   (if (empty? found)
       (wrapped-words type (if (string=? typed "") "No projects yet" (format "No project matches “~a”" typed))
                      24 (* rows-height 2/5) (- width 48) 'ui 'dim)
       '())
   (footer-view type width height
                (if missing
                    (format "~a does not exist" (abbreviate-home (project-path missing)))
                    (format "~a project~a" count (if (= count 1) "" "s")))
                (if missing 'danger 'faint)
                (append open-button new-button))))

(define (form-header-view type width hovered)
  (define middle (/ header-height 2))
  (define title "New Project")
  (define title-left (+ margin 16))
  (define back-width (+ title-left ((type-measure type) 'bold title) margin))
  (list (fill 0 0 width header-height 0 'header)
        (separator (sub1 header-height) width)
        (words margin middle "‹" 'bold (if (eq? hovered 'back) 'text 'dim))
        (words title-left middle title 'bold 'text)
        (tipped 0 0 back-width header-height (tip "Back to the projects" back-key))
        (target 0 0 back-width header-height 'back)))

(define (form-labels-view)
  (for/list ([label '("Name" "Location")] [row (in-naturals)])
    (words margin (* (+ row 1/2) field-height) label 'ui 'dim)))

(define (choose-button-view type width hovered)
  (button type "Choose…" (- width margin) (/ field-height 2) 'choose
          #:tip (tip "Choose the folder the project goes into" open-folder-key) #:look 'outlined #:hovered hovered))

(define (status-lines type shown width)
  (define room (- width field-text-left margin))
  (define line-height ((type-line-height type) 'small))
  (if (status-problem? shown)
      (wrapped-words type (status-text shown) field-text-left 0 room 'small 'danger #:align 'left)
      (list (words field-text-left (/ line-height 2) (shorten type 'small (status-text shown) room 'start) 'small 'dim))))
(define (rows-top type shown width)
  (+ (* (length (status-lines type shown width)) ((type-line-height type) 'small)) 12
     ((type-line-height type) 'small) 10))
(define (form-extent type templates shown width height)
  (rows-extent type (length templates) (- height footer-height (rows-top type shown width))))

(define (form-view type width height #:templates templates #:selected selected #:status shown #:ready? ready?
                   #:hovered hovered #:scroll scroll)
  (define measure (type-measure type))
  (define top (rows-top type shown width))
  (define label-height ((type-line-height type) 'small))
  (define names-width (apply max (map (λ (t) (measure 'bold (template-name t))) templates)))
  (define description-left (+ margin (min names-width (* width 1/3)) (* 2 margin)))
  (define (template-items t _top middle)
    (list (words margin middle (shorten type 'bold (template-name t) (- description-left margin gap) 'end) 'bold 'text)
          (words description-left middle
                 (shorten type 'ui (template-description t) (- width description-left margin) 'end) 'ui 'dim)))
  (append
   (status-lines type shown width)
   (list (separator (- top label-height 10) width)
         (words margin (- top (/ label-height 2)) "TEMPLATE" 'small 'faint))
   (rows-view type templates template-items width top (- height footer-height top)
              #:selected selected #:hovered hovered #:scroll scroll)
   (footer-view type width height "" 'faint
                (button type "Create" (- width margin) (- height (/ footer-height 2)) 'create
                        #:tip (tip "Create the project and open it" create-key)
                        #:look (if ready? 'primary 'disabled) #:hovered hovered))))
