#lang racket/gui

(provide with-search-bar)

(require framework
         string-constants
         "bar.rkt"
         "button.rkt"
         "keys.rkt"
         "marks.rkt"
         "pattern.rkt"
         "search.rkt"
         "../drawing/shortcut.rkt"
         "../overlay.rkt")

(define (with-search-bar frame%)
  (class* frame% (search-host<%>)
    (define finder (new search% [on-change (λ () (when bar (send bar search-changed!)))]))
    (define bar #f)
    (define button #f)
    (define show-code! void)
    (define get-code void)
    (super-new)
    (inherit edit-menu:get-show/hide-replace-item get-text-to-search)
    (define/private (get-focused-text) (or (get-text-to-search) (get-code)))

    (define/public (get-search-bar) bar)
    (define/public (add-search-bar! tab-row #:get-code get-tab #:show-code! [show-tab! void])
      (set!-values (get-code show-code!) (values get-tab show-tab!))
      (set! bar (new search-bar% [parent (send tab-row get-parent)] [style '(deleted)]
                     [search finder] [leave! (λ () (hide-search))]))
      (define-values (key prefix) (menu-shortcut replace-key))
      (send (edit-menu:get-show/hide-replace-item) set-shortcut key)
      (send (edit-menu:get-show/hide-replace-item) set-shortcut-prefix prefix)
      (set! button (new search-button% [parent (send tab-row get-end)]
                        [open? (λ () (not (search-hidden?)))]
                        [toggle! (λ () (if (search-hidden?) (open-search! #:focus? #t) (hide-search)))])))

    (define/private (selected-words)
      (define text (get-focused-text))
      (define selected (send text get-text (send text get-start-position) (send text get-end-position)))
      (and (non-empty-string? selected) (not (string-contains? selected "\n")) selected))

    (define/private (focus-text! text)
      (define canvas (send text get-canvas))
      (when canvas (send canvas focus)))

    (define/private (open-search! #:focus? [focus? #f])
      (define selected (selected-words))
      (show-code!)
      (send bar show! #t)
      (send button refresh)
      (send finder search-in! (get-focused-text))
      (when focus?
        (when selected (send bar look-for! selected))
        (send bar focus-field!)))

    (define/override (on-subwindow-char receiver event)
      (cond
        [(not (and bar (send bar owns? receiver))) (super on-subwindow-char receiver event)]
        [(send bar press-key! receiver event) #t]
        [(plain-character? event) #f]
        [else (super on-subwindow-char receiver event)]))

    (define/override (hide-search)
      (unless (search-hidden?)
        (send bar show! #f)
        (send button refresh)
        (define text (send finder get-text))
        (send finder search-in! #f)
        (focus-text! text)))
    (define/override (search-hidden?) (not (and bar (send bar shown?))))
    (define/override (unhide-search focus? #:new-search-string-from-selection? [_from-selection? #f])
      (when (search-hidden?) (open-search! #:focus? focus?)))
    (define/override (unhide-search-and-toggle-focus #:new-search-string-from-selection? [_from-selection? #f])
      (cond
        [(and (not (search-hidden?)) (send bar focused?))
         (focus-text! (get-focused-text))]
        [else (open-search! #:focus? #t)]))
    (define/override (edit-menu:find-callback _item _event)
      (if (and (not (search-hidden?)) (send bar focused?))
          (hide-search)
          (open-search! #:focus? #t))
      #t)

    (define/override (search direction)
      (when (search-hidden?) (open-search!))
      (if (non-empty-string? (query-text (send finder get-query)))
          (send finder step! direction)
          (send bar focus-field!)))

    (define/override (edit-menu:find-case-sensitive-callback _item _event)
      (send bar act! 'case))
    (define/override (edit-menu:find-case-sensitive-on-demand item)
      (send item check (preferences:get 'framework:case-sensitive-search?)))

    (define/override (get-replace-visible?) (and bar (send bar replace-shown?)))
    (define/override (set-replace-visible? on?) (send bar show-replace! on?))
    (define/override (edit-menu:show/hide-replace-callback _item _event)
      (define show? (or (search-hidden?) (not (get-replace-visible?))))
      (when (search-hidden?) (open-search! #:focus? #t))
      (set-replace-visible? show?)
      #t)
    (define/override (edit-menu:show/hide-replace-on-demand item)
      (send item set-label (if (replacing?) (string-constant hide-replace-menu-item) (string-constant show-replace-menu-item))))
    (define/override (edit-menu:replace-on-demand item) (send item enable (replacing?)))
    (define/override (edit-menu:replace-all-on-demand item) (send item enable (replacing?)))
    (define/private (replacing?) (and (not (search-hidden?)) (get-replace-visible?)))
    (define/override (search-replace) (when (replacing?) (send bar act! 'replace-next)))
    (define/override (replace-all) (when (replacing?) (send bar act! 'replace-all)))

    (define/public (focus-moved-to! text)
      (unless (search-hidden?)
        (send finder search-in! text)))
    (define/override (change-to-tab tab)
      (super change-to-tab tab)
      (focus-moved-to! (get-focused-text)))
    (define/augment (on-close)
      (inner (void) on-close)
      (send finder search-in! #f)
      (send bar close-canvases!))))

(module+ test
  (require rackunit
           "../navigation/tab-row.rkt"
           "../test-preferences.rkt")

  (isolate-preferences!)
  (preferences:set 'framework:exit-when-no-frames #f)

  (define searched-text% (searched-text-mixin (text:searching-mixin racket:text%)))
  (define searched-frame%
    (with-search-bar
     (class frame:searchable%
       (super-new)
       (inherit get-area-container get-text-to-search)
       (define code (get-text-to-search))
       (define/override (get-editor%) searched-text%)
       (define/override (show on?) (void))
       (define/override (on-subwindow-char receiver event)
         (or (send (keymap:get-user) handle-key-event receiver event)
             (super on-subwindow-char receiver event)))
       (define/public (change-to-tab _tab) (void)))))

  (define (call-with-frame content use)
    (define frame (new searched-frame% [filename #f]))
    (define code (send frame get-editor))
    (define row (new tab-row% [parent (send frame get-area-container)]))
    (send frame add-search-bar! row #:get-code (λ () code))
    (send code insert content)
    (send code set-position 0)
    (use frame code (send frame get-search-bar) row)
    (send frame on-close))

  (define (choose! frame label)
    (define item
      (for/first ([item (in-list (send (send frame get-edit-menu) get-items))]
                  #:when (and (is-a? item labelled-menu-item<%>) (equal? (send item get-plain-label) label)))
        item))
    (send item command (new control-event% [event-type 'menu])))
  (define (settle! bar)
    (for ([_ 500] #:when (send (get-field search bar) looking?))
      (sleep 0.01)
      (let handle-events ()
        (when (yield) (handle-events)))))
  (define (field-canvas bar) (send (send bar get-field-editor) get-canvas))
  (define (press! bar key #:shift? [shift? #f])
    (send (send bar get-top-level-window) on-subwindow-char (field-canvas bar)
          (new key-event% [key-code key] [shift-down shift?]))
    (settle! bar))
  (define (replacement-canvas bar) (send (send bar get-replacement-editor) get-canvas))
  (define (press-replacing! bar key #:command? [command? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (send (send bar get-top-level-window) on-subwindow-char (replacement-canvas bar)
          (new key-event% [key-code key] [meta-down (and command? mac?)] [control-down (and command? (not mac?))]))
    (settle! bar))

  (define (selection code)
    (send code get-text (send code get-start-position) (send code get-end-position)))

  (test-case "Find opens the bar with the selected words and searches for them"
    (call-with-frame "area shape area"
      (λ (frame code bar _row)
        (check-true (send frame search-hidden?))
        (send code set-position 5 10)
        (choose! frame "Find")
        (settle! bar)
        (check-false (send frame search-hidden?))
        (check-equal? (send (send bar get-field-editor) get-text) "shape")
        (check-equal? (selection code) "shape"))))

  (define (field bar) (send (send bar get-field-editor) get-text))
  (define (type! bar text)
    (send (send bar get-field-editor) fill! text)
    (settle! bar))
  (define (marked code bar)
    (for/list ([found (send (get-field search bar) get-matches)])
      (send code get-text (car found) (cdr found))))

  (test-case "a selection over several lines is not searched for"
    (call-with-frame "area\nshape"
      (λ (frame code bar _row)
        (send code select-all)
        (choose! frame "Find")
        (check-equal? (field bar) ""))))

  (test-case "selected words are searched for as they are, also while regular expressions are used"
    (call-with-frame "f.x fax"
      (λ (frame code bar _row)
        (send bar act! 'regexp)
        (send code set-position 0 3)
        (choose! frame "Find")
        (settle! bar)
        (check-equal? (field bar) "f\\.x")
        (check-equal? (marked code bar) '("f.x")))))

  (test-case "enter and shift+enter go through the matches, escape closes the bar and leaves the caret at the match"
    (call-with-frame "one two one two one"
      (λ (frame code bar _row)
        (choose! frame "Find")
        (type! bar "one")
        (press! bar #\return)
        (check-equal? (send code get-start-position) 8)
        (press! bar #\return)
        (press! bar #\return #:shift? #t)
        (check-equal? (send code get-start-position) 8)
        (press! bar 'escape)
        (check-true (send frame search-hidden?))
        (check-equal? (send code get-start-position) 8)
        (choose! frame "Find Next")
        (settle! bar)
        (check-false (send frame search-hidden?))
        (check-equal? (send code get-start-position) 16)
        (choose! frame "Find Previous")
        (check-equal? (send code get-start-position) 8))))

  (test-case "case is shared by the bar, the menu and the preference"
    (call-with-frame "Area area"
      (λ (frame code bar _row)
        (choose! frame "Find")
        (type! bar "area")
        (check-equal? (marked code bar) '("Area" "area"))
        (choose! frame "Find Case Sensitive")
        (settle! bar)
        (check-equal? (marked code bar) '("area"))
        (send bar act! 'case)
        (settle! bar)
        (check-equal? (marked code bar) '("Area" "area"))
        (check-false (preferences:get 'framework:case-sensitive-search?)))))

  (test-case "the keys of the toggles work in the bar"
    (call-with-frame "set set!"
      (λ (frame code bar _row)
        (define mac? (eq? (system-type 'os) 'macosx))
        (define (toggle! key)
          (send frame on-subwindow-char (field-canvas bar)
                (new key-event% [key-code key] [alt-down #t] [meta-down mac?] [control-down (not mac?)]))
          (settle! bar))
        (choose! frame "Find")
        (type! bar "set")
        (toggle! #\w)
        (check-equal? (marked code bar) '("set"))
        (toggle! #\w)
        (type! bar "set.")
        (check-equal? (marked code bar) '())
        (toggle! #\x)
        (check-equal? (marked code bar) '("set " "set!")))))

  (test-case "keys that are bound for the code are left alone in the bar"
    (call-with-frame "(area)"
      (λ (frame code bar _row)
        (define taken '())
        (for ([key '("(" "d:enter" "c:enter")])
          (send (keymap:get-user) add-function key (λ _ (set! taken (cons key taken))))
          (send (keymap:get-user) map-function key key))
        (choose! frame "Show Replace")
        (check-false (send frame on-subwindow-char (field-canvas bar) (new key-event% [key-code #\(])))
        (type! bar "area")
        (press-replacing! bar #\return #:command? #t)
        (check-equal? (send code get-text) "()")
        (check-equal? taken '()))))

  (test-case "the button opens and closes the bar"
    (call-with-frame "area"
      (λ (frame code bar row)
        (define button (first (send (send row get-end) get-children)))
        (define (click!)
          (for ([kind '(enter left-down left-up leave)])
            (send button on-event (new mouse-event% [event-type kind]))))
        (click!)
        (check-false (send frame search-hidden?))
        (click!)
        (check-true (send frame search-hidden?)))))

  (test-case "another text is searched when the focus moves there, the one before loses its marks"
    (call-with-frame "area"
      (λ (frame code bar _row)
        (define other (new searched-text%))
        (send other insert "another area")
        (choose! frame "Find")
        (type! bar "area")
        (send frame focus-moved-to! other)
        (settle! bar)
        (check-eq? (send (get-field search bar) get-text) other)
        (check-equal? (marked other bar) '("area")))))

  (test-case "Show Replace opens the bar with the replace field, enter there replaces, c+enter replaces all"
    (call-with-frame "one two one two one"
      (λ (frame code bar _row)
        (choose! frame "Show Replace")
        (check-false (send frame search-hidden?))
        (check-true (send bar replace-shown?))
        (type! bar "one")
        (send (send bar get-replacement-editor) fill! "1")
        (press-replacing! bar #\return)
        (check-equal? (send code get-text) "1 two one two one")
        (press-replacing! bar #\return #:command? #t)
        (check-equal? (send code get-text) "1 two 1 two 1")
        (choose! frame "Show Replace")
        (check-false (send bar replace-shown?))
        (check-false (send frame search-hidden?)))))

  (test-case "Replace and Replace All in the menu work while the replace field is shown"
    (call-with-frame "one two one"
      (λ (frame code bar _row)
        (define (usable? label)
          (define item
            (findf (λ (item) (and (is-a? item labelled-menu-item<%>) (equal? (send item get-plain-label) label)))
                   (send (send frame get-edit-menu) get-items)))
          (send item on-demand)
          (send item is-enabled?))
        (choose! frame "Find")
        (check-equal? (map usable? '("Replace" "Replace All")) '(#f #f))
        (send bar act! 'replace)
        (check-equal? (map usable? '("Replace" "Replace All")) '(#t #t))
        (type! bar "one")
        (choose! frame "Replace")
        (settle! bar)
        (check-equal? (send code get-text) " two one")
        (choose! frame "Replace All")
        (check-equal? (send code get-text) " two "))))

  (test-case "selected lines can be searched, the search goes through the whole code again when the bar is closed"
    (call-with-frame "one\none two\none"
      (λ (frame code bar _row)
        (send code set-position 4 11)
        (choose! frame "Find")
        (type! bar "one")
        (check-equal? (marked code bar) '("one" "one" "one"))
        (send bar act! 'selection)
        (settle! bar)
        (check-equal? (marked code bar) '("one"))
        (check-equal? (send code get-start-position) 4)
        (press! bar 'escape)
        (choose! frame "Find Next")
        (settle! bar)
        (check-equal? (marked code bar) '("one" "one" "one")))))

  (test-case "the key in the tip of the replace button is the key in the menu"
    (call-with-frame ""
      (λ (frame _code _bar _row)
        (define item (send frame edit-menu:get-show/hide-replace-item))
        (define-values (key prefix) (menu-shortcut replace-key))
        (check-equal? (send item get-shortcut) key)
        (check-equal? (send item get-shortcut-prefix) prefix)))))
