#lang racket/base

(provide attach-input-method!
         detach-input-method!
         take-unfinished!)

(require ffi/unsafe
         ffi/unsafe/objc)

(define-cstruct _rectangle ([x _double] [y _double] [width _double] [height _double]))
(define-cstruct _range ([location _ulong] [length _ulong]))
(import-class NSString NSAttributedString)
(define _NSString
  (make-ctype _id
              (λ (string) (tell NSString stringWithUTF8String: #:type _string/utf-8 string))
              (λ (text) (tell #:type _string/utf-8 text UTF8String))))

(struct composer (show! commit! caret-rectangle [text #:mutable] [from #:mutable] [size #:mutable] [key-composed? #:mutable]))

(define not-found #x7FFFFFFFFFFFFFFF)
(define composers (make-hasheqv))
(define (address-of view) (cast view _id _intptr))
(define (composer-of view) (hash-ref composers (address-of view) #f))
(define (composing? composer) (and composer (composer-text composer) #t))

(define (string-of text)
  (define attributed? (tell #:type _BOOL text isKindOfClass: (tell NSAttributedString class)))
  (cast (if attributed? (tell text string) text) _id _NSString))
(define (units string)
  (for/sum ([char (in-string string)]) (if (char>? char #\uFFFF) 2 1)))
(define (characters-before string count)
  (let loop ([at 0] [seen 0])
    (if (or (>= seen count) (= at (string-length string)))
        at
        (loop (add1 at) (+ seen (if (char>? (string-ref string at) #\uFFFF) 2 1))))))

(define (compose! composer string from size)
  (set-composer-text! composer (and (not (string=? string "")) string))
  (set-composer-from! composer from)
  (set-composer-size! composer size)
  (define-values (first-character end) (values (characters-before string from) (characters-before string (+ from size))))
  ((composer-show! composer) string first-character (- end first-character)))

(define (hand-over! composer string)
  (compose! composer "" 0 0)
  ((composer-commit! composer) string))

(define (take-unfinished! view)
  (define found (composer-of view))
  (define text (and found (composer-text found)))
  (when text
    (set-composer-text! found #f)
    (tellv (tell view inputContext) discardMarkedText)
    (tellv view unmarkText))
  text)

(define composing-view-class #f)

(define (make-composing-view-class superclass)
  (define-objc-class SauronComposingView superclass
    []
    [-a _void (keyDown: [_id event])
        (define found (composer-of self))
        (set-composer-key-composed?! found #f)
        (super-tell #:type _void keyDown: event)
        (set-composer-key-composed?! found #f)]
    [-a _void (setMarkedText: [_id text] selectedRange: [_range selected])
        (define-values (found string) (values (composer-of self) (string-of text)))
        (when (or (composing? found) (not (string=? string "")))
          (set-composer-key-composed?! found #t)
          (super-tell #:type _void setMarkedText: #:type _NSString "" selectedRange: #:type _range (make-range 0 0))
          (when (string=? string "")
            (super-tell #:type _void unmarkText))
          (compose! found string (range-location selected) (range-length selected)))]
    [-a _void (insertText: [_id text])
        (define found (composer-of self))
        (cond
          [(or (composing? found) (composer-key-composed? found))
           (super-tell #:type _void setMarkedText: #:type _NSString "" selectedRange: #:type _range (make-range 0 0))
           (super-tell #:type _void unmarkText)
           (hand-over! found (string-of text))]
          [else (super-tell #:type _void insertText: text)])]
    [-a _void (unmarkText)
        (define found (composer-of self))
        (super-tell #:type _void unmarkText)
        (when (composing? found)
          (hand-over! found (composer-text found)))]
    [-a _BOOL (resignFirstResponder)
        (define text (take-unfinished! self))
        (when text
          (hand-over! (composer-of self) text))
        (super-tell #:type _BOOL resignFirstResponder)]
    [-a _BOOL (hasMarkedText) (composing? (composer-of self))]
    [-a _range (markedRange)
        (define text (composer-text (composer-of self)))
        (if text (make-range 0 (units text)) (make-range not-found 0))]
    [-a _range (selectedRange)
        (define found (composer-of self))
        (if (composing? found) (make-range (composer-from found) (composer-size found)) (make-range 0 0))]
    [-a _id (attributedSubstringFromRange: [_range wanted]) #f]
    [-a _rectangle (firstRectForCharacterRange: [_range wanted])
        (on-screen self ((composer-caret-rectangle (composer-of self))))])
  SauronComposingView)

(define (on-screen view place)
  (define-values (x y width height) (apply values (map real->double-flonum place)))
  (define bounds (tell #:type _rectangle view bounds))
  (define from-edge
    (if (tell #:type _BOOL view isFlipped) y (- (rectangle-height bounds) y height)))
  (tell #:type _rectangle (tell view window)
        convertRectToScreen: #:type _rectangle
        (tell #:type _rectangle view
              convertRect: #:type _rectangle (make-rectangle x from-edge width height)
              toView: #f)))

(define (attach-input-method! view #:show! show! #:commit! commit! #:caret-rectangle caret-rectangle)
  (unless composing-view-class
    (set! composing-view-class (make-composing-view-class (object_getClass view))))
  (hash-set! composers (address-of view)
             (composer show! commit! caret-rectangle #f 0 0 #f))
  (object_setClass view composing-view-class))

(define (detach-input-method! view)
  (hash-remove! composers (address-of view)))
