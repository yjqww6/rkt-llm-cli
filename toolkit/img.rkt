#lang racket/base

(require "../private/main.rkt"
         racket/class
         racket/draw
         racket/port)
(provide reencode-msgs-png->jpeg)

(define png-signature #"\x89PNG\r\n\x1a\n")

(define (png? bs)
  (and (bytes? bs)
       (>= (bytes-length bs) 8)
       (bytes=? (subbytes bs 0 8) png-signature)))

(define (png->jpeg bs [quality 75])
  (cond
    [(not (png? bs)) #f]
    [else
     (define bm (make-object bitmap% (open-input-bytes bs) 'png))
     (define out (open-output-bytes))
     (send bm save-file out 'jpeg quality)
     (get-output-bytes out)]))

(define convert-cache (make-weak-hasheq))

(define (reencode-msg-png->jpeg msg)
  (define content (Msg-content msg))
  (cond
    [(string? content) #f]
    [(andmap string? content) #f]
    [(hash-ref convert-cache msg (λ () #f)) => values]
    [else
     (define new-items
       (for/fold ([c #f]
                  [items '()]
                  #:result (if c (reverse items) #f))
                 ([item (in-list content)])
         (cond
           [(and (Image? item) (png->jpeg (Image-data item)))
            =>
            (λ (jpeg) (values #t (cons (Image jpeg) items)))]
           [else (values c (cons item items))])))
     (cond
       [(not new-items) #f]
       [else
        (define m (struct-copy Msg msg [content new-items]))
        (propagate-meta! msg m)
        (hash-set! convert-cache msg m)
        m])]))

(define (reencode-msgs-png->jpeg msgs)
  (for/fold ([c #f]
             [new-msgs '()]
             #:result (if c (reverse new-msgs) msgs))
            ([msg (in-list msgs)])
    (cond
      [(reencode-msg-png->jpeg msg)
       =>
       (λ (m) (values #t (cons m new-msgs)))]
      [else (values c (cons msg new-msgs))])))