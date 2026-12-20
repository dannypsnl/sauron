#lang racket/base

(provide shortcut
         pressed?
         menu-shortcut
         shortcut-label)

(require racket/class
         racket/string)

(struct keys (key command? shift?) #:transparent)
(define (shortcut key #:command? [command? #f] #:shift? [shift? #f])
  (keys key command? shift?))

(define mac? (eq? (system-type 'os) 'macosx))

(define (pressed? expected event)
  (define key (send event get-key-code))
  (and (equal? (keys-key expected)
               (cond [(eq? key 'numpad-enter) #\return] [(char? key) (char-downcase key)] [else key]))
       (eq? (keys-command? expected) (if mac? (send event get-meta-down) (send event get-control-down)))
       (eq? (keys-shift? expected) (send event get-shift-down))))

(define (menu-shortcut shown)
  (values (keys-key shown)
          (append (if (keys-shift? shown) '(shift) '())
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
    (append (if (and mac? (keys-shift? shown)) '("⇧") '())
            (if (keys-command? shown) (list (if mac? "⌘" "Ctrl")) '())
            (if (and (not mac?) (keys-shift? shown)) '("Shift") '())))
  (string-join (append modifiers (list key)) (if mac? "" "+")))

(module+ test
  (require rackunit)

  (test-case "shortcuts are written the way each system writes them"
    (define push (shortcut #\k #:command? #t #:shift? #t))
    (check-equal? (shortcut-label push #:mac? #t) "⇧⌘K")
    (check-equal? (shortcut-label push #:mac? #f) "Ctrl+Shift+K")
    (check-equal? (shortcut-label (shortcut 'f2)) "F2")
    (check-equal? (shortcut-label (shortcut #\return #:command? #t) #:mac? #t) "⌘↩")
    (check-equal? (shortcut-label (shortcut #\backspace #:command? #t) #:mac? #t) "⌘⌫")))
