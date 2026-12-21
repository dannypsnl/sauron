#lang racket/gui
(provide start-tracking
         collect-worker-count
         update
         forget
         await-record
         requires-to
         get-doc
         references-at
         references-to
         analyzed?
         unfinished-count)
(require data/queue
         data/interval-map
         compiler/module-suffix
         "collector.rkt"
         "record.rkt"
         "../log.rkt"
         "../project/raco-mod.rkt")

; NOTE: on a 10-core M-series Mac (Racket 9.3 CS, 154 files), throughput with c parallel
; workers was 4.8/6.3/7.6/8.6/8.8/9.1/8.9/8.4 files/s for c = 1/2/3/4/5/6/8/10: expansion
; stops scaling near 1.9x, while a GUI-demanded file waits ~(1+c)/X(c), so c = 4 keeps 94%
; of peak throughput at 557ms instead of 818ms (c = 6) or 1036ms (c = 10)
(define collect-worker-count (make-parameter (min 4 (processor-count))))

(define store (box (hash)))
(define lock (make-semaphore 1))
(define jobs (make-semaphore 0))
(define urgent (make-queue))
(define normal (make-queue))
(define queued (make-hash))
(define running (make-hash))
(define rerun (make-hash))
(define generations (make-hash))
(define waiters (make-hash))
(define workers #f)

(define-syntax-rule (locked body ...)
  (call-with-semaphore lock (λ () body ...)))

(define (start-tracking directory ignore?)
  ; NOTE: `fold-files` reduces about 100MB compare with `find-files`
  ; this is reasonable, since `find-files` build a huge list
  (fold-files (lambda (path kind acc)
                (cond
                  [(ignore? path) (values acc #f)]
                  [(and (eq? kind 'file)
                        (for/or ([ext (get-module-suffixes)])
                          (path-has-extension? path (bytes-append #"." ext))))
                   (update path)
                   acc]
                  [else acc]))
              #f
              directory
              #t))

(define (ensure-workers!/locked)
  (unless workers
    (define pool (make-parallel-thread-pool (collect-worker-count)))
    (set! workers
          (for/list ([_ (in-range (collect-worker-count))])
            (thread #:pool pool work-loop)))))

(define (enqueue!/locked path priority)
  (ensure-workers!/locked)
  (hash-set! queued path priority)
  (enqueue! (if (eq? priority 'urgent) urgent normal) path)
  (semaphore-post jobs))

(define (update path)
  (locked
    (cond
      [(hash-ref running path #f) (hash-set! rerun path #t)]
      [(hash-ref queued path #f) (void)]
      [else (enqueue!/locked path 'normal)])))

(define (demand!/locked path)
  (unless (or (hash-ref running path #f)
              (eq? (hash-ref queued path #f) 'urgent))
    (enqueue!/locked path 'urgent)))

(define (forget path)
  (locked
    (hash-remove! queued path)
    (hash-remove! rerun path)
    (hash-update! generations path add1 0)
    (set-box! store (hash-remove (unbox store) path))
    (wake!/locked path)))

(define (wake!/locked path)
  (for ([s (hash-ref waiters path '())])
    (semaphore-post s))
  (hash-remove! waiters path))

(define (take-job!)
  (semaphore-wait jobs)
  (locked
    (define path (dequeue! (if (queue-empty? urgent) normal urgent)))
    (and (hash-ref queued path #f)
         (begin
           (hash-remove! queued path)
           (hash-set! running path #t)
           (cons path (hash-ref generations path 0))))))

(define (run-job! path generation)
  (define rec
    (with-handlers ([exn:fail? (λ (e)
                                 (log:error "collect ~a failed: ~a" path (exn-message e))
                                 #f)])
      (call-in-project-environment path (λ () (collect-from path (make-base-namespace))))))
  (locked
    (hash-remove! running path)
    (when (and rec (= generation (hash-ref generations path 0)))
      (set-box! store (hash-set (unbox store) path rec)))
    (wake!/locked path)
    (when (hash-ref rerun path #f)
      (hash-remove! rerun path)
      (enqueue!/locked path 'normal))))

(define (work-loop)
  (match (take-job!)
    [(cons path generation) (run-job! path generation)]
    [#f (void)])
  (work-loop))

(define (await-record path)
  (define pending
    (locked
      (and (not (hash-ref (unbox store) path #f))
           (let ([s (make-semaphore 0)])
             (hash-update! waiters path (λ (ss) (cons s ss)) '())
             (demand!/locked path)
             s))))
  (when pending (semaphore-wait pending))
  (hash-ref (unbox store) path #f))

(define (lookup path select)
  (match (hash-ref (unbox store) path #f)
    [#f (locked (demand!/locked path)) #f]
    [rec (select rec)]))

(define (get-doc path pos)
  (lookup path (λ (rec) (interval-map-ref (record-doc rec) pos #f))))

(define (references-at path pos)
  (lookup path
          (λ (rec)
            (cond
              [(interval-map-ref (record-defs rec) pos #f)
               => (λ (id) (cons id (references-to path id)))]
              [(interval-map-ref (record-binders rec) pos #f)
               => (match-lambda
                    [(cons name spans)
                     (cons name
                           (list (file-references path (bytes->string/utf-8 (record-text rec)) spans)))])]
              [else #f]))))

(define (analyzed? path)
  (hash-has-key? (unbox store) path))
(define (unfinished-count)
  (locked (+ (hash-count queued) (hash-count running))))

(define (references-to path id)
  (for*/list ([(file rec) (in-hash (unbox store))]
              [references (in-value (hash-ref (record-refs rec) (list path id) #f))]
              #:when references)
    (file-references file
                     (bytes->string/utf-8 (record-text rec))
                     (for/list ([reference (in-set references)]) (rest reference)))))

(define (requires-to wanted?)
  (for*/list ([(file rec) (in-hash (unbox store))]
              [spans (in-value (for*/list ([(required locations) (in-hash (record-requires rec))]
                                           #:when (wanted? required)
                                           [location (in-set locations)])
                                 (append location (list required))))]
              #:unless (null? spans))
    (file-requires file (bytes->string/utf-8 (record-text rec)) (sort spans < #:key first))))

(module+ test
  (require rackunit
           racket/runtime-path)

  (define-runtime-path file-collector "collector.rkt")
  (define-runtime-path file-record "record.rkt")
  (define collector-path (normalize-path file-collector))
  (define source (file->string collector-path))
  (define (position-of needle)
    (caar (regexp-match-positions (regexp-quote needle) source)))

  (check-not-false (await-record collector-path))
  (check-equal? (car (references-at collector-path (+ (position-of "(define (collect-from") 12)))
                'collect-from)
  (check-true (string-contains? (get-doc collector-path (+ (position-of "(define (collect-from") 3))
                                "reference/define.html"))
  (define record-require-start (position-of "\"record.rkt\""))
  (define record-path (normalize-path file-record))
  (check-equal? (requires-to (λ (required) (equal? required record-path)))
                (list (file-requires collector-path source
                                     (list (list record-require-start
                                                 (+ record-require-start (string-length "\"record.rkt\""))
                                                 record-path)))))

  (define in-collector (findf (λ (f) (equal? (file-references-path f) collector-path))
                              (references-to record-path 'make-record)))
  (check-equal? (file-references-text in-collector) source)
  (check-equal? (file-references-spans in-collector)
                (list (list (position-of "make-record #:doc")
                            (+ (position-of "make-record #:doc") (string-length "make-record")))))

  (forget collector-path)
  (check-false (analyzed? collector-path))
  (check-equal? (unfinished-count) 0)
  (check-false (references-at collector-path 0))
  (check-equal? (unfinished-count) 1)
  (check-not-false (await-record collector-path))
  (check-true (analyzed? collector-path)))
