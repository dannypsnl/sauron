#lang racket/base

(provide breakpoint-table-mixin)

(require racket/class)

(define (breakpoint-table-mixin tab%)
  (if (method-in-interface? 'get-breakpoints (class->interface tab%))
      (class tab%
        (inherit-field breakpoints)
        (super-new)
        (set! breakpoints (make-hasheqv)))
      tab%))

(module+ test
  (require rackunit)

  (define tab%
    (class object%
      (super-new)
      (field [breakpoints (make-hash)])
      (define/public (get-breakpoints) breakpoints)))

  (test-case "breakpoints stay readable after a running program, which reads them all the time, is paused or stopped"
    (for* ([end! (list break-thread kill-thread)] [_ 60])
      (define breakpoints (send (new (breakpoint-table-mixin tab%)) get-breakpoints))
      (hash-set! breakpoints 7 #t)
      (define program
        (thread (λ () (with-handlers ([exn:break? void]) (let loop () (hash-ref breakpoints 7 #f) (loop))))))
      (sleep 0.002)
      (end! program)
      (thread-wait program)
      (check-not-false (sync/timeout 5 (thread (λ () (for ([(_position _state) (in-hash breakpoints)]) (void))))))))

  (test-case "a DrRacket without its debugger keeps its tab"
    (check-eq? (breakpoint-table-mixin object%) object%)))
