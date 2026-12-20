#lang racket/base

(provide icons%)

(require racket/class
         racket/match
         skia)

(define grid 16)

(define shapes
  (hasheq
   'folder
   '("M2 4.5C2 3.7 2.7 3 3.5 3H6L7.8 5H12.5C13.3 5 14 5.7 14 6.5V11.5C14 12.3 13.3 13 12.5 13H3.5C2.7 13 2 12.3 2 11.5Z"
     #f)
   'open-folder
   '("M2 11.5V4.5C2 3.7 2.7 3 3.5 3H6L7.8 5H11.5C12.3 5 13 5.7 13 6.5V7.5"
     "M5.4 7H13.9C14.6 7 15.1 7.7 14.9 8.3L13.8 12.6C13.6 13.2 13.1 13.6 12.5 13.6H3.2C2.4 13.6 1.9 12.9 2.1 12.2L4 8C4.2 7.4 4.8 7 5.4 7Z")
   'code
   '("M6 3H5.5C4.7 3 4 3.7 4 4.5V6.5C4 7.3 3.3 8 2.5 8C3.3 8 4 8.7 4 9.5V11.5C4 12.3 4.7 13 5.5 13H6M10 3H10.5C11.3 3 12 3.7 12 4.5V6.5C12 7.3 12.7 8 13.5 8C12.7 8 12 8.7 12 9.5V11.5C12 12.3 11.3 13 10.5 13H10"
     #f)
   'text
   '("M3 4H13M3 8H13M3 12H9" #f)
   'book
   '("M8 4.2C6.8 3.3 5 3 2.5 3V12C5 12 6.8 12.3 8 13.2C9.2 12.3 11 12 13.5 12V3C11 3 9.2 3.3 8 4.2ZM8 4.2V13.2"
     "M2.5 3C5 3 6.8 3.3 8 4.2V13.2C6.8 12.3 5 12 2.5 12Z")
   'document
   '("M4 3.5C4 2.9 4.4 2.5 5 2.5H9L12 5.5V12.5C12 13.1 11.6 13.5 11 13.5H5C4.4 13.5 4 13.1 4 12.5ZM9 2.5V5.5H12"
     #f)
   'git
   '("M5 2.5V9.8M5 9.8A1.8 1.8 0 1 0 5 13.4A1.8 1.8 0 1 0 5 9.8M11.5 5.5C11.5 8 9 8.2 5 9.4"
     "M11.5 2.2A1.9 1.9 0 1 0 11.5 6A1.9 1.9 0 1 0 11.5 2.2Z")
   'previous '("M10 3.5L5.5 8L10 12.5" #f)
   'next '("M6 3.5L10.5 8L6 12.5" #f)
   'close '("M4 4L12 12M12 4L4 12" #f)
   'replace '("M3 7V5.5C3 4.4 3.9 3.5 5 3.5H12.5M10.3 1.3L12.5 3.5L10.3 5.7M13 9V10.5C13 11.6 12.1 12.5 11 12.5H3.5M5.7 10.3L3.5 12.5L5.7 14.7" #f)
   'selection '("M2.5 3.5H13.5M5.5 8H13.5M5.5 12.5H10.5" #f)
   'replace-next '("M2.5 3H7.5V7H2.5ZM5 9.5V12.5H13M10.8 10.3L13 12.5L10.8 14.7" #f)
   'replace-all '("M2.5 3H6.5V7H2.5ZM9 3H13V7H9ZM4.5 9.5V12.5H13M10.8 10.3L13 12.5L10.8 14.7" #f)))

(define icons%
  (class object%
    (init-field line fill)
    (super-new)
    (define paths
      (for/hasheq ([(kind parts) (in-hash shapes)])
        (values kind (for/list ([part (in-list parts)]) (and part (svg-path->path part))))))

    (define/public (draw! canvas kind x y size #:line [line line])
      (match-define (list drawn filled) (hash-ref paths kind))
      (canvas-save! canvas)
      (canvas-translate! canvas x y)
      (canvas-scale! canvas (/ size grid) (/ size grid))
      (draw-path! canvas drawn line)
      (when filled
        (draw-path! canvas filled fill))
      (canvas-restore! canvas))

    (define/public (close!)
      (skia-close! line)
      (for* ([parts (in-hash-values paths)] [part (in-list parts)] #:when part)
        (skia-close! part)))))
