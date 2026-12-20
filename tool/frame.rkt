#lang racket
(provide tool@)
(require drracket/tool
         framework
         racket/gui/base

         "../drawing/shortcut.rkt"
         "../navigation/controls.rkt"
         "../navigation/history.rkt"
         "../navigation/shortcuts.rkt"
         "../navigation/tab-row.rkt"
         "../project/projects.rkt"
         "../project/tracker.rkt"
         "../project/window.rkt"
         "../search/frame.rkt"
         "../side-panel/buttons.rkt"
         "../side-panel/menu.rkt"
         "../side-panel/panel.rkt"
         "../terminal/frame.rkt"
         "../terminal/open.rkt"
         "../log.rkt")

(define shown-key 'sauron:file-tree-shown?)
(define share-key 'sauron:file-tree-share)

(define side-by-side%
  (class panel:horizontal-dragable%
    (inherit get-percentages)
    (super-new)
    (define/augment (get-default-percentages count)
      (define share (preferences:get share-key))
      (if (= count 2) (list share (- 1 share)) (build-list count (λ (_) (/ count)))))
    (define/augment (after-percentage-change)
      (define shares (get-percentages))
      (when (= (length shares) 2)
        (preferences:set share-key (first shares)))
      (inner (void) after-percentage-change))))

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (phase1)
    (preferences:set-default 'current-project
                             #f
                             (λ (v) (or (path-string? v) (false? v))))
    (preferences:add-callback 'current-project
                              (λ (_ new-dir)
                                (log:info "current project is ~a" new-dir)))
    (start-project-tracker!)
    (set-terminal-default!)
    (preferences:set-default shown-key #t boolean?)
    (preferences:set-default share-key 1/5 (λ (share) (and (rational? share) (< 0 share 1))))
    (track-recent-projects!))
  (define (phase2) (void))

  (define drracket-frame-mixin
    (mixin (drracket:unit:frame<%> (class->interface drracket:unit:frame%)) ()
      (inherit change-to-file find-matching-tab get-current-tab
               get-definitions-canvas open-in-new-tab)
      (define side-by-side #f)
      (define side-panel #f)
      (define editors #f)
      (define tab-row #f)
      (define refresh-buttons! void)
      (super-new)
      (set! refresh-buttons!
            (add-side-panel-buttons! (send this get-info-panel) #:key side-panel-key
                                     #:get-shown (λ () (and (side-panel-shown?) (send side-panel get-shown)))
                                     #:toggle! (λ (page) (toggle-side-panel! page))))
      (unbind-cmd+k! (send this get-menu-bar))

      (define/public (focus-code!) (focus-editor!))
      (define/private (focus-editor!)
        (send (get-definitions-canvas) focus))
      (define/override (change-to-tab tab)
        (send side-panel show-code!)
        (super change-to-tab tab))
      (define/private (open-from-side-panel! path)
        (define tab (find-matching-tab path))
        (cond
          [tab (change-to-tab tab)]
          [(untouched? (send (get-current-tab) get-defs)) (change-to-file path)]
          [else (open-in-new-tab path)])
        (focus-editor!))
      (define/private (untouched? definitions)
        (not (or (send definitions get-filename)
                 (send definitions is-modified?)
                 (send definitions can-do-edit-operation? 'undo #t)
                 (send definitions can-do-edit-operation? 'redo #t))))

      (define/override (update-save-message)
        (super update-save-message)
        (for ([panel (in-list (remq tab-row (send editors get-children)))])
          (send tab-row take-tabs! panel))
        (send side-panel follow! (send (send (get-current-tab) get-defs) get-filename))
        (send side-panel refresh!))
      (define/override (on-subwindow-char receiver event)
        (send side-panel press-key! receiver event (λ () (super on-subwindow-char receiver event))))
      (define/override (update-save-button)
        (super update-save-button)
        (unless (send (send (get-current-tab) get-defs) is-modified?)
          (send side-panel refresh!)))
      (define/override (on-activate active?)
        (super on-activate active?)
        (when active?
          (send side-panel refresh!)))

      (define/private (side-panel-shown?)
        (and (memq side-panel (send side-by-side get-children)) #t))
      (define/private (toggle-side-panel! page)
        (cond
          [(and (side-panel-shown?) (eq? page (send side-panel get-shown)))
           (preferences:set shown-key #f)
           (place-side-panel!)
           (send side-panel rest!)
           (focus-editor!)]
          [else (in-side-panel! (λ () (send side-panel show-page-of! page)))]))
      (define/private (place-side-panel!)
        (send side-by-side change-children
              (λ (_) (if (preferences:get shown-key) (list side-panel editors) (list editors))))
        (refresh-buttons!))
      (define/private (in-side-panel! act!)
        (preferences:set shown-key #t)
        (unless (side-panel-shown?)
          (place-side-panel!))
        (act!))

      (define/override (show on?)
        (super show on?)
        (when (and on? (preferences:get shown-key))
          (queue-callback (λ () (when (send this is-shown?) (send side-panel open!))) #f)))
      (define/augment (on-close)
        (inner (void) on-close)
        (send side-panel close!))

      (define/override (get-definitions/interactions-panel-parent)
        (set! side-by-side (new side-by-side% [parent (super get-definitions/interactions-panel-parent)]))
        (set! side-panel
              (new side-panel% [parent side-by-side]
                [open-file (λ (path) (remembering-place (λ () (open-from-side-panel! path))))]
                [switch-project! show-project-window]
                [on-turn (λ () (refresh-buttons!))]
                [focus-code! (λ () (focus-editor!))]
                [get-editors all-definitions]
                [get-code-panel (λ () (send (get-definitions-canvas) get-parent))]))
        (set! editors (new vertical-panel% [parent side-by-side]))
        (set! tab-row (new tab-row% [parent editors]))
        (place-side-panel!)
        (define-values (side-panel-letter side-panel-prefix) (menu-shortcut side-panel-key))
        (new menu-item% [parent (send this get-show-menu)]
          [label "Show/Hide Side Panel"]
          [callback (λ (c e) (toggle-side-panel! (send side-panel get-shown)))]
          ;;; c+b show/hide side panel
          [shortcut side-panel-letter]
          [shortcut-prefix side-panel-prefix])

        (add-version-control-items!
         (send this get-show-menu)
         (λ (direction) (in-side-panel! (λ () (send side-panel show-changes! direction)))))
        (add-history-items! (send this get-show-menu))

        (send this add-terminal-button! (send tab-row get-end))
        (send this add-search-bar! tab-row
              #:get-code (λ () (send (get-definitions-canvas) get-editor))
              #:show-code! (λ () (send side-panel show-code!)))
        editors)))

  (define (all-definitions)
    (for*/list ([frame (in-list (send (group:get-the-frame-group) get-frames))]
                #:when (is-a? frame drracket:unit:frame%)
                [tab (in-list (send frame get-tabs))])
      (send tab get-defs)))

  (drracket:get/extend:extend-unit-frame (compose1 terminal-frame-mixin with-search-bar drracket-frame-mixin)))
