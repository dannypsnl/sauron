#lang racket
(provide tool@)
(require drracket/tool
         framework
         racket/gui/base

         "../file-tree/panel.rkt"
         "../navigation/controls.rkt"
         "../navigation/history.rkt"
         "../project/projects.rkt"
         "../project/tracker.rkt"
         "../project/window.rkt"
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
    (preferences:set-default shown-key #t boolean?)
    (preferences:set-default share-key 1/5 (λ (share) (and (rational? share) (< 0 share 1))))
    (track-recent-projects!))
  (define (phase2) (void))

  (define drracket-frame-mixin
    (mixin (drracket:unit:frame<%> (class->interface drracket:unit:frame%)) ()
      (inherit change-to-file change-to-tab find-matching-tab get-current-tab
               get-definitions-canvas open-in-new-tab)
      (define side-by-side #f)
      (define file-tree #f)
      (define editors #f)
      (super-new)
      (add-history-buttons! (send (send this get-button-panel) get-parent))

      (define/private (focus-editor!)
        (send (get-definitions-canvas) focus))
      (define/private (open-from-tree! path)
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
        (send file-tree follow! (send (send (get-current-tab) get-defs) get-filename)))

      (define/private (toggle-file-tree!)
        (define shown? (not (preferences:get shown-key)))
        (preferences:set shown-key shown?)
        (place-file-tree!)
        (cond
          [shown?
           (send file-tree open!)
           (send (send (send file-tree get-search) get-canvas) focus)]
          [else
           (send file-tree rest!)
           (focus-editor!)]))
      (define/private (place-file-tree!)
        (send side-by-side change-children
              (λ (_) (if (preferences:get shown-key) (list file-tree editors) (list editors)))))

      (define/override (show on?)
        (super show on?)
        (when (and on? (preferences:get shown-key))
          (queue-callback (λ () (when (send this is-shown?) (send file-tree open!))) #f)))
      (define/augment (on-close)
        (inner (void) on-close)
        (send file-tree close!))

      (define/override (get-definitions/interactions-panel-parent)
        (set! side-by-side (new side-by-side% [parent (super get-definitions/interactions-panel-parent)]))
        (set! file-tree
              (new file-tree-panel% [parent side-by-side]
                [open-file (λ (path) (remembering-place (λ () (open-from-tree! path))))]
                [switch-project! show-project-window]
                [leave! (λ () (focus-editor!))]
                [get-editors all-definitions]))
        (set! editors (new vertical-panel% [parent side-by-side]))
        (place-file-tree!)
        (new menu-item% [parent (send this get-show-menu)]
          [label "Show/Hide File Tree"]
          [callback (λ (c e) (toggle-file-tree!))]
          ;;; c+y   show/hide file tree (on Linux, MacOS)
          ;;; c+s+y show/hide file tree (on Windows)
          [shortcut #\y]
          [shortcut-prefix (case (system-type)
                             [(windows) '(ctl shift)]
                             [else (get-default-shortcut-prefix)])])

        (add-navigation-items! (send this get-show-menu))

        (let ([edit-menu (send this get-edit-menu)])
          (for ([item (send edit-menu get-items)]
                #:when (and (is-a? item labelled-menu-item<%>) (equal? "Find" (send item get-label))))
            (send item delete))
          (new menu-item% [parent edit-menu]
            [label "Find"]
            [callback (λ (c e)
                        (if (send this search-hidden?)
                            (send this unhide-search-and-toggle-focus
                                  #:new-search-string-from-selection? #t)
                            (send this hide-search)))]
            ;;; c+f search text
            [shortcut #\f]
            [shortcut-prefix (get-default-shortcut-prefix)]))

        editors)))

  (define (all-definitions)
    (for*/list ([frame (in-list (send (group:get-the-frame-group) get-frames))]
                #:when (is-a? frame drracket:unit:frame%)
                [tab (in-list (send frame get-tabs))])
      (send tab get-defs)))

  (drracket:get/extend:extend-unit-frame drracket-frame-mixin))
