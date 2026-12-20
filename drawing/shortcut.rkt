#lang racket/base

(provide shortcut
         pressed?
         menu-shortcut
         shortcut-label)

(require racket/class
         racket/string)

(struct keys (key command? shift? option?) #:transparent)
(define (shortcut key #:command? [command? #f] #:shift? [shift? #f] #:option? [option? #f])
  (keys key command? shift? option?))

(define mac? (eq? (system-type 'os) 'macosx))

(define (pressed? expected event)
  (define (pressed-key? key)
    (equal? (keys-key expected)
            (cond [(eq? key 'numpad-enter) #\return] [(char? key) (char-downcase key)] [else key])))
  (and (or (pressed-key? (send event get-key-code))
           (and (keys-option? expected) (pressed-key? (letter-on-key (send event get-other-altgr-key-code)))))
       (eq? (keys-option? expected) (send event get-alt-down))
       (eq? (keys-command? expected) (if mac? (send event get-meta-down) (send event get-control-down)))
       (eq? (keys-shift? expected) (send event get-shift-down))))

(define (letter-on-key key)
  (if (and (char? key) (char<=? #\u1 key #\u1A))
      (integer->char (+ 96 (char->integer key)))
      key))

(define (menu-shortcut shown)
  (values (keys-key shown)
          (append (if (keys-option? shown) (list (if mac? 'option 'alt)) '())
                  (if (keys-shift? shown) '(shift) '())
                  (if (keys-command? shown) (list (if mac? 'cmd 'ctl)) '()))))

(define (shortcut-label shown #:mac? [mac? mac?])
  (define key
    (case (keys-key shown)
      [(#\return) (if mac? "↩" "Enter")]
      [(#\space) "Space"]
      [(escape) (if mac? "⎋" "Esc")]
      [(#\backspace) (if mac? "⌫" "Backspace")]
      [(f2) "F2"]
      [else (string (char-upcase (keys-key shown)))]))
  (define modifiers
    (append (if (and mac? (keys-option? shown)) '("⌥") '())
            (if (and mac? (keys-shift? shown)) '("⇧") '())
            (if (keys-command? shown) (list (if mac? "⌘" "Ctrl")) '())
            (if (and (not mac?) (keys-option? shown)) '("Alt") '())
            (if (and (not mac?) (keys-shift? shown)) '("Shift") '())))
  (string-join (append modifiers (list key)) (if mac? "" "+")))

(module+ test
  (require racket/gui/base
           rackunit)

  (test-case "shortcuts are written the way each system writes them"
    (define push (shortcut #\k #:command? #t #:shift? #t))
    (check-equal? (shortcut-label push #:mac? #t) "⇧⌘K")
    (check-equal? (shortcut-label push #:mac? #f) "Ctrl+Shift+K")
    (check-equal? (shortcut-label (shortcut 'f2)) "F2")
    (check-equal? (shortcut-label (shortcut #\return #:command? #t) #:mac? #t) "⌘↩")
    (check-equal? (shortcut-label (shortcut #\backspace #:command? #t) #:mac? #t) "⌘⌫")
    (define words (shortcut #\w #:command? #t #:option? #t))
    (check-equal? (shortcut-label words #:mac? #t) "⌥⌘W")
    (check-equal? (shortcut-label words #:mac? #f) "Ctrl+Alt+W"))

  (define (press key #:option? [option? #f] #:plain-key [plain-key #f])
    (define event
      (new key-event% [key-code key] [alt-down option?] [meta-down mac?] [control-down (not mac?)]))
    (send event set-other-altgr-key-code plain-key)
    event)

  (test-case "with option, a key is the letter on it, whatever character it types"
    (define copy (shortcut #\c #:command? #t))
    (define match-case (shortcut #\c #:command? #t #:option? #t))
    (check-true (pressed? match-case (press #\c #:option? #t)))
    (check-true (pressed? match-case (press #\ç #:option? #t #:plain-key #\c)))
    (check-true (pressed? match-case (press #\ç #:option? #t #:plain-key #\u3)) "as macOS sends it")
    (check-false (pressed? match-case (press #\c)))
    (check-true (pressed? copy (press #\c)))
    (check-false (pressed? copy (press #\c #:option? #t)))))
