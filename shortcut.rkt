#lang s-exp framework/keybinding-lang

(require net/sendurl
         syntax/parse/define
         "navigation/history.rkt"
         "navigation/window.rkt"
         "collect/api.rkt"
         "references/window.rkt"
         "version-control/window.rkt"
         "project/window.rkt")

(define-syntax-parser cmd/ctrl+
                      [(_ key fn) #'(keybinding (c+ key) fn)])
(define-syntax-parser opt/alt+
                      [(_ key fn) #'(keybinding (o+ key) fn)])

(define (c+ key)
  (match (system-type 'os)
    ;; `d` is command
    ['macosx (format "d:~a" key)]
    ;; `c` is ctrl
    [_ (format "c:~a" key)]))
(define (o+ key)
  (match (system-type 'os)
    ;; `a` is option
    ['macosx (format "a:~a" key)]
    ;; `~c:m` is alt or meta
    [_ (string-append "~c:m:" key)]))
(define (send-command command editor event)
  (send (send editor get-keymap) call-function command editor event #t))

;;; the receiver of a keybinding can be any editor or window that has focus, e.g. the file
;;; tree, so bindings check what they get before using it
; code-editor? : definitions or interactions of DrRacket
(define (code-editor? receiver)
  (and (is-a? receiver racket:text<%>)
       (object-method-arity-includes? receiver 'get-tab 0)))
(define (sexp-navigable? receiver)
  (and (is-a? receiver racket:text<%>)
       (not (send receiver is-stopped?))))
(define ((when-code-editor f) editor event)
  (when (code-editor? editor) (f editor event)))
(define ((when-text f) editor event)
  (when (is-a? editor text%) (f editor event)))
; receiver-frame : the top-level window that the receiver belongs to
(define (receiver-frame receiver)
  (cond
    [(is-a? receiver window<%>) (send receiver get-top-level-window)]
    [(and (is-a? receiver editor<%>) (send receiver get-canvas))
     => (λ (canvas) (send canvas get-top-level-window))]
    [else #f]))

;;; c+e run REPL
(cmd/ctrl+ "e" (when-code-editor (λ (editor event) (send-command "run" editor event))))
;;; c+enter run selected, enclosed, or nearest expression
(cmd/ctrl+ "enter" (when-code-editor (λ (editor _event)
                                       (define shift-focus? #f)
                                       (define sp (send editor get-start-position))
                                       (cond
                                         [(not (= sp (send editor get-end-position)))
                                          ;; we have a selection, send that to REPL
                                          (send-range-to-repl editor (send editor get-start-position) (send editor get-end-position) shift-focus?)]
                                         [(not (sexp-navigable? editor)) (void)]
                                         [(send editor find-up-sexp sp)
                                          ;; we are inside some expression;
                                          ;; find the enclosing expression
                                          (define pos (send editor find-up-sexp sp))
                                          (send-range-to-repl editor
                                                              pos
                                                              (send editor get-forward-sexp pos)
                                                              shift-focus?)]
                                         [else
                                          ;; we are in the top-level, try best to find a next (foward) or previous (backward) expression
                                          (define fw (send editor get-forward-sexp sp))
                                          (define bw (send editor get-backward-sexp sp))
                                          (cond
                                            ; no proper expression can be sent to REPL, do nothing
                                            [(and (not fw) (not bw)) (void)]
                                            [(not fw) (send-range-to-repl editor bw (send editor get-forward-sexp bw) shift-focus?)]
                                            [else (send-range-to-repl editor (send editor get-backward-sexp fw) fw shift-focus?)])]))))

(define (send-range-to-repl editor start end shift-focus?)
  #|
  start to end is the fragment (should be an expression) be sent to REPL
  shift-focus? is #t, the focus will move to REPL panel
  |#
  (unless (= start end) ;; don't send empty regions
    (define ints (send (send editor get-tab) get-ints))
    (define frame (send (send editor get-tab) get-frame))
    ;; copy the expression over to the interactions window
    (send editor move/copy-to-edit
          ints start end
          (send ints last-position)
          #:try-to-move? #f)

    ;; erase any trailing whitespace
    (let loop ()
      (define last-pos (- (send ints last-position) 1))
      (when (last-pos . > . 0)
        (define last-char (send ints get-character last-pos))
        (when (char-whitespace? last-char)
          (send ints delete last-pos (+ last-pos 1))
          (loop))))

    ;; put back a single newline
    (send ints insert
          "\n"
          (send ints last-position)
          (send ints last-position))

    ;; make sure the interactions is visible
    ;; and run the submitted expression
    (send frame ensure-rep-shown ints)
    (when shift-focus? (send (send ints get-canvas) focus))
    (send ints do-submission)))

;;; f2 rename identifier
(keybinding "f2"
            (when-code-editor
              (λ (editor event)
                (unless (and (object-method-arity-includes? editor 'rename-at-cursor 0)
                             (send editor rename-at-cursor))
                  (send-command "Rename Identifier" editor event)))))
;;; c+s save file
(cmd/ctrl+ "s"
           (λ (editor event)
             (when (object-method-arity-includes? editor 'set-needs-execution-message 1)
               (define filename (send editor get-filename))
               (if filename
                   ; if file exists
                   (send editor save-file)
                   ; else invoke the finder helper to store file
                   (let ([project-dir (preferences:get 'current-project)])
                     (define filename (if project-dir
                                          (finder:put-file "Untitled" (if (path? project-dir)
                                                                          project-dir
                                                                          (string->path project-dir)))
                                          (finder:put-file)))
                     (when filename
                       (send editor save-file filename)))))))
;;; c+x cut line if no selection, else cut selection
(cmd/ctrl+ "x"
           (when-text
             (λ (editor event)
               (let* ([s (send editor get-start-position)]
                      [e (send editor get-end-position)]
                      [select? (not (= s e))])
                 (unless select?
                   (let* ([start-line (send editor position-line (send editor get-start-position))]
                          [end-line (send editor position-line (send editor get-end-position))]
                          [start (send editor line-start-position start-line)]
                          [end (send editor line-end-position end-line)])
                     (send editor set-position start end)))
                 (send-command "cut-clipboard" editor event)))))
;;; c+click
; 1. jump to definition (on a binding/reference)
; 2. show references of current definition (on a definition)
(define (jump-to-definition-or-references editor event)
  (define filename (send editor get-filename))
  (define start-pos (send editor get-start-position))
  (cond
    [(and filename (get-def filename start-pos))
     (define id (get-def filename start-pos))
     (show-references filename id)]
    [else
     (define tab (send editor get-tab))
     (and
       (send-command "Jump to Definition (in Other File)" editor event)
       (send-command "Jump to Binding Occurrence" editor event))
     (define stayed?
       (and (eq? tab (send (send tab get-frame) get-current-tab))
            (<= (send editor get-start-position) start-pos (send editor get-end-position))))
     (when (and filename stayed? (not (analyzed? filename)))
       (show-not-analyzed filename))]))
(define (jump-from-click editor event)
  (define-values (x y) (send editor dc-location-to-editor-location (send event get-x) (send event get-y)))
  (define on-text? (box #f))
  (define clicked (send editor find-position x y #f on-text?))
  (send editor set-position clicked)
  (when (unbox on-text?)
    (remembering-place (λ () (jump-to-definition-or-references editor event)))))
(cmd/ctrl+ "leftbutton" (when-code-editor jump-from-click))
(cmd/ctrl+ "b" (λ (editor event) (show-navigation-window)))
(cmd/ctrl+ "s:b" (λ (editor event) (go-back!)))
(cmd/ctrl+ "s:j" (λ (editor event) (go-forward!)))

;;; c+s+t reopen the recently closed tab
(cmd/ctrl+ "s:t"
           (λ (editor event)
             (define frame (receiver-frame editor))
             (when (and frame (object-method-arity-includes? frame 'reopen-closed-tab 0))
               (send frame reopen-closed-tab))))

;;; delete whole thing from current position to the start of line
(cmd/ctrl+ "backspace"
           (when-text
             (λ (editor event)
               (define end (send editor get-start-position))
               (define line (send editor position-line end))
               (define start (send editor line-start-position line))
               (send editor delete start end))))

;;; delete previous sexp
(opt/alt+
  "backspace"
  (λ (editor event)
    (if (sexp-navigable? editor)
        (let* ([cur-pos (send editor get-start-position)]
               [pre-sexp-pos (send editor get-backward-sexp cur-pos)])
          ; ensure pre-sexp existed
          (when pre-sexp-pos
            (send editor delete pre-sexp-pos cur-pos)))
        (send (if (object-method-arity-includes? editor 'get-editor 0) (send editor get-editor) editor)
              delete
              'start))))

;;; comment/uncomment selected text, if no selected text, target is current line
(cmd/ctrl+
  "semicolon"
  (when-code-editor
    (λ (editor event)
      ; NOTE: get-start-position and get-end-position would have same value when no selected text
      ; following code comment all lines of selected text(or automatically select cursor line)
      (let* ([start-line (send editor position-line (send editor get-start-position))]
             [end-line (send editor position-line (send editor get-end-position))]
             [start (send editor line-start-position start-line)]
             [end (send editor line-end-position end-line)]
             [selected-text (send editor get-text start end)])
        (if (string-contains? selected-text ";")
            (send editor uncomment-selection start end)
            (send editor comment-out-selection start end))
        (send editor set-position start)))))

(cmd/ctrl+ "k" (λ (editor event) (show-version-control)))
(cmd/ctrl+ "s:k" (λ (editor event) (show-version-control 'outgoing)))
(cmd/ctrl+ "s:p" (λ (editor event) (show-version-control 'incoming)))

(cmd/ctrl+ "m" (λ (editor event) (show-project-window)))

(cmd/ctrl+ "d"
           (when-code-editor
             (λ (editor event)
               (define filename-<?> (send editor get-filename))
               (when filename-<?>
                 ;;; FIXME: this should also works for untitled file
                 (define doc-page-<?> (get-doc filename-<?> (send editor get-start-position)))
                 (when doc-page-<?>
                   (send-url doc-page-<?> #f))))))

(keybinding "(" (λ (editor event) (send-command "insert-()-pair" editor event)))
(keybinding "[" (λ (editor event) (send-command "insert-[]-pair" editor event)))
(keybinding "{" (λ (editor event) (send-command "insert-{}-pair" editor event)))
(keybinding "\"" (λ (editor event) (send-command "insert-\"\"-pair" editor event)))

(module+ test
  (require (only-in (submod "..") [#%keymap shortcuts])
           rackunit
           "test-preferences.rkt"
           "test-screen.rkt")

  (isolate-preferences!)

  (define mac? (eq? (system-type 'os) 'macosx))
  (define directory (normalize-path (make-temporary-directory)))
  (preferences:set-default 'current-project (path->string directory) path-string?)
  (define shapes (build-path directory "shapes.rkt"))
  (display-lines-to-file
   '("#lang racket/base" "(define area 1)" "(define scale 2)" "(list scale area)" "area") shapes)

  (define code%
    (class racket:text%
      (init-field tab)
      (inherit get-keymap get-text get-start-position set-position)
      (super-new)
      (field [asked-of-drracket '()] [renamable? #t] [renamed-inline? #f])
      (define/public (get-tab) tab)
      (define/public (rename-at-cursor)
        (set! renamed-inline? renamable?)
        renamable?)

      (define (like-drracket! command act)
        (send (get-keymap) add-function command
              (λ (_editor _event)
                (set! asked-of-drracket (append asked-of-drracket (list command)))
                (act))))
      (define (select-definition!)
        (define names (regexp-match-positions* #px"[a-z]+" (get-text)))
        (define caret (get-start-position))
        (define name
          (for/first ([span (in-list names)] #:when (<= (car span) caret (cdr span)))
            (get-text (car span) (cdr span))))
        (when name
          (match-define (cons start end)
            (findf (λ (span) (equal? name (get-text (car span) (cdr span)))) names))
          (set-position start end)))
      (like-drracket! "Jump to Definition (in Other File)" void)
      (like-drracket! "Jump to Binding Occurrence" select-definition!)
      (like-drracket! "Rename Identifier" void)))

  (define fake-tab%
    (class object%
      (init-field frame)
      (super-new)
      (define code (new code% [tab this]))
      (define/public (get-frame) frame)
      (define/public (get-defs) code)))
  (define fake-frame%
    (class frame:text%
      (super-new)
      (define tab (new fake-tab% [frame this]))
      (define/override (show on?) (void))
      (define/public (get-current-tab) tab)
      (define/public (get-tabs) (list tab))
      (define/public (change-to-tab _tab) (void))))

  (define (call-with-code use)
    (define frame (new fake-frame%))
    (define code (send (send frame get-current-tab) get-defs))
    (send code load-file shapes)
    (send code set-admin (new test-screen%))
    (send code set-filename #f)
    (send (group:get-the-frame-group) set-active-frame frame)
    (use code)
    (send (group:get-the-frame-group) remove-frame frame))

  (define (press! code key #:command? [command? #f] #:shift? [shift? #f])
    (send shortcuts handle-key-event code
          (new key-event% [key-code key] [shift-down shift?]
               [meta-down (and command? mac?)] [control-down (and command? (not mac?))])))
  (define (cmd+click! code position #:right [right 0])
    (define-values (x y) (values (box 0) (box 0)))
    (send code position-location position x y)
    (send shortcuts handle-mouse-event code
          (new mouse-event% [event-type 'left-down] [left-down #t]
               [x (exact-round (+ (unbox x) right 2))] [y (exact-round (+ (unbox y) 4))]
               [meta-down mac?] [control-down (not mac?)])))

  (define (place-of code rx) (caar (regexp-match-positions rx (send code get-text))))
  (define (caret code) (send code get-start-position))
  (define (window-called label)
    (findf (λ (window) (equal? (send window get-label) label)) (get-top-level-windows)))
  (define (check-opens label act!)
    (check-false (window-called label))
    (act!)
    (define opened (window-called label))
    (check-not-false opened)
    (when opened
      (send opened dismiss!)
      (send opened close-canvases!)))

  (test-case "cmd+click jumps to the definition of the clicked name, not of the name at the caret"
    (call-with-code
     (λ (code)
       (send code set-position (place-of code #rx"scale area"))
       (cmd+click! code (place-of code #rx"area\\)"))
       (check-equal? (caret code) (place-of code #rx"area 1")))))

  (test-case "cmd+click beside the text moves the caret there and does not jump"
    (call-with-code
     (λ (code)
       (define end-of-line (+ (place-of code #rx"area\n$") 4))
       (cmd+click! code end-of-line #:right 100)
       (check-equal? (caret code) end-of-line)
       (check-equal? (get-field asked-of-drracket code) '()))))

  (test-case "cmd+click on a definition opens its references, also when the caret is on another name"
    (await-record shapes)
    (call-with-code
     (λ (code)
       (send code set-filename shapes)
       (send code set-position (place-of code #rx"scale 2"))
       (check-opens "References: area" (λ () (cmd+click! code (place-of code #rx"area 1"))))
       (check-equal? (get-field asked-of-drracket code) '()))))

  (test-case "cmd+shift+b goes back to the clicked name, cmd+shift+j goes forward to the definition"
    (call-with-code
     (λ (code)
       (define-values (clicked definition)
         (values (place-of code #rx"area\\)") (place-of code #rx"area 1")))
       (cmd+click! code clicked)
       (press! code #\b #:command? #t #:shift? #t)
       (check-equal? (caret code) clicked)
       (press! code #\j #:command? #t #:shift? #t)
       (check-equal? (caret code) definition))))

  (test-case "f2 renames inline, and asks DrRacket only when that is not possible"
    (call-with-code
     (λ (code)
       (press! code 'f2)
       (check-true (get-field renamed-inline? code))
       (check-equal? (get-field asked-of-drracket code) '())
       (set-field! renamable? code #f)
       (press! code 'f2)
       (check-equal? (get-field asked-of-drracket code) '("Rename Identifier")))))

  (test-case "cmd+b opens the window to go to a definition or a file"
    (call-with-code
     (λ (code)
       (check-opens "Go to Definition or File" (λ () (press! code #\b #:command? #t))))))

  (delete-directory/files directory))
