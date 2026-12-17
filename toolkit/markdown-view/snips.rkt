#lang racket/base

(require racket/class
         racket/draw
         racket/list
         racket/string
         racket/match
         racket/gui/base
         (file "mini-tex.rkt"))

(provide strike-snip%
         math-snip%
         cjk-wordbreak-map%
         make-quote-snip
         hr-snip%
         math-tbox
         make-style-delta
         table-text-face)

(define code-margin-x 8)
(define code-margin-y 6)
(define table-cell-pad-x 8)
(define table-cell-pad-y 5)
(define quote-line-gap 8)
(define quote-bar-width 4)
(define quote-text-indent 8)
(define quote-min-content-width 40)
(define quote-wrap-slack 4)
(define quote-foreground (make-object color% 105 105 105))
(define quote-link-color (make-object color% 65 105 225))
(define quote-code-bg (make-object color% 232 232 232))
(define quote-bar-color (make-object color% 203 208 214))

(define (make-style-delta [size 16]
                          #:family [family 'default]
                          #:face [face #f]
                          #:bold [bold #f]
                          #:italic [italic #f]
                          #:fg [fg #f]
                          #:bg [bg #f]
                          #:absolute [absolute? #f])
  (define d (make-object style-delta%))
  (send d set-delta 'change-size size)
  (unless (eq? family 'default)
    (send d set-delta 'change-family family))
  (when face
    (send d set-face face))
  (define weight (cond [(eq? bold 'bold) 'bold]
                       [(eq? bold 'normal) 'normal]
                       [else (and absolute? 'normal)]))
  (define style (cond [(eq? italic 'italic) 'italic]
                      [(eq? italic 'normal) 'normal]
                      [else (and absolute? 'normal)]))
  (when weight
    (cond
      [absolute? (send d set-delta 'change-weight weight)]
      [(eq? weight 'bold) (send d set-delta 'change-bold)]
      [else (void)]))
  (when style
    (cond
      [absolute? (send d set-delta 'change-style style)]
      [(eq? style 'italic) (send d set-delta 'change-italic)]
      [else (void)]))
  (when fg
    (send d set-delta-foreground fg))
  (when bg
    (send d set-delta-background bg))
  d)

(define strike-font-cache (make-hash))

(define (dc-family dc)
  (define f0 (send dc get-font))
  (define fam (send f0 get-family))
  (and (string? fam) fam))

(define (strike-font dc size bold? italic? [face #f])
  (define face0 (or face (dc-family dc)))
  (define key (list face0 size bold? italic?))
  (cache-ref strike-font-cache
             key
             (λ ()
               (make-object font%
                            size
                            face0
                            'roman
                            (if italic? 'italic 'normal)
                            (if bold? 'bold 'normal)))))

(define strike-snip%
  (class* snip% ()
    (init-field [txt ""] [fsize 16] [bold? #f] [italic? #f]
                [fg (make-object color% 0 0 0)]
                [face #f])
    (super-new)

    (define st (let ([sl (make-object style-list%)])
                 (define d (make-object style-delta%))
                 (send d set-delta 'change-alignment 'bottom)
                 (send sl find-or-create-style (send sl basic-style) d)))
    (send this set-style st)
  (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
    (define f (strike-font dc fsize bold? italic? face))
    (define-values (tw la ld _) (send dc get-text-extent txt f))
    (when w (set-box! w tw))
    (when h (set-box! h (+ la ld)))
    (when descent (set-box! descent ld))
    (when space (set-box! space 1)))
  (define/override (draw dc x y left top right bottom dx dy draw-caret)
    (define f (strike-font dc fsize bold? italic? face))
    (send dc set-font f)
    (send dc set-text-foreground fg)
    (send dc draw-text txt x y)
    (define-values (tw la ld _) (send dc get-text-extent txt f))
    (define ly (+ y (* la 0.55)))
    (send dc set-pen fg 1 'solid)
    (send dc draw-line x ly (+ x tw) ly)))

)

(define hr-snip%
  (class* snip% ()
    (init-field [line-w 600]
                [line-color (make-object color% 128 128 128)]
                [line-size 16])
    (super-new)
    (define st (let ([sl (make-object style-list%)])
                 (define d (make-object style-delta%))
                 (send d set-delta 'change-alignment 'bottom)
                 (send sl find-or-create-style (send sl basic-style) d)))
    (send this set-style st)
    (define (line-metrics dc)
      (define f (send dc get-font))
      (define-values (tw la ld _) (send dc get-text-extent "\u6c49" f))
      (values la ld))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f]
                                 [space #f] [lspace #f] [rspace #f])
      (define-values (la ld) (line-metrics dc))
      (when w (set-box! w line-w))
      (when h (set-box! h (+ la ld)))
      (when descent (set-box! descent ld))
      (when space (set-box! space 1)))
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define-values (la ld) (line-metrics dc))
      (define ly (+ y (* la 0.6)))
      (send dc set-pen line-color 1 'solid)
      (send dc draw-line x ly (+ x line-w) ly))))

(define math-ink-cache (make-hash))

(define (tbox-ink-extent box bw bh bd)
  (define margin 16)
  (define W (max 8 (inexact->exact (round (+ bw (* 2 margin))))))
  (define H (max 8 (inexact->exact (round (+ bh bd (* 2 margin))))))
  (define bm (make-bitmap W H #t))
  (define dc (make-object bitmap-dc% bm))
  (send dc set-background "white")
  (define baseline (+ margin bh))
  ((tbox-draw box) dc margin baseline)
  (define bytes (make-bytes (* 4 W H)))
  (send bm get-argb-pixels 0 0 W H bytes)
  (define (row-ink? r)
    (let loop ([x 0])
      (cond [(>= x W) #f]
            [else
             (define i (* 4 (+ (* r W) x)))
             (define rr (bytes-ref bytes (+ i 1)))
             (define gg (bytes-ref bytes (+ i 2)))
             (define bb (bytes-ref bytes (+ i 3)))
             (or (< rr 250) (< gg 250) (< bb 250) (loop (add1 x)))])))
  (define first
    (let go ([r 0])
      (cond [(>= r H) #f]
            [(row-ink? r) r]
            [else (go (add1 r))])))
  (define last
    (let go ([r (sub1 H)])
      (cond [(< r 0) #f]
            [(row-ink? r) r]
            [else (go (sub1 r))])))
  (cons (if first (- baseline first) 0)
        (if last (- last baseline) 0)))

(define (math-tbox tex fsize)
  (tex-layout tex fsize))

(define math-snip%
  (class* snip% ()
    (init-field [tex ""] [fsize 19])
    (super-new)

    (define st (let ([sl (make-object style-list%)])
                 (define d (make-object style-delta%))
                 (send d set-delta 'change-alignment 'bottom)
                 (send sl find-or-create-style (send sl basic-style) d)))
    (send this set-style st)
  (define box (tex-layout tex fsize))
  (define bw (tbox-w box))
  (define bh (tbox-h box))
  (define bd (tbox-d box))

  (define ink-key (list tex fsize))
  (define ink
    (cache-ref math-ink-cache ink-key (λ () (tbox-ink-extent box bw bh bd))))

  (define measure-ok? (not (and (zero? (car ink)) (zero? (cdr ink)))))
  (define top-h (if measure-ok? (max bh (car ink) 4) (+ bh 8)))
  (define bot-h (if measure-ok? (max bd (cdr ink) 4) (+ bd 8)))
  (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
    (when w (set-box! w bw))
    (when h (set-box! h (+ top-h bot-h)))
    (when descent (set-box! descent bot-h))
    (when space (set-box! space 0)))
  (define/override (draw dc x y left top right bottom dx dy draw-caret)
    ((tbox-draw box) dc x (+ y top-h)))))

(provide make-code-snip
         code-margin-x
         code-margin-y)

(define code-snip%
  (class* editor-snip% ()
    (super-new)
    (define bg (make-object color% 243 243 243))
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define w (box 0))
      (define h (box 0))
      (send this get-extent dc 0 0 w h)
      (send dc set-pen bg 1 'transparent)
      (send dc set-brush bg 'solid)
      (send dc draw-rectangle x y (unbox w) (unbox h))
      (super draw dc x y left top right bottom dx dy draw-caret))))

(define (make-code-snip code-str [size 12])
  (define ed (make-object text%))
  (send ed lock #f)
  (send ed insert code-str)
  (define base-d (make-object style-delta%))
  (send base-d set-delta 'change-size size)
  (send base-d set-delta 'change-family 'modern)
  (send ed change-style base-d 0 (send ed last-position))
  (send ed lock #t)
  (define snip (make-object code-snip% ed))
  (send snip set-margin code-margin-x code-margin-y code-margin-x code-margin-y)
  snip)

(provide table-snip%
         parse-cell-parts
         scan-math
         math-content-ok?
         digit-start?)

(define table-font-cache (make-hash))
(define table-text-face (make-parameter #f))
(define (table-font size bold? [italic? #f] [mono? #f])
  (define fam (if mono? 'modern (or (table-text-face) (dc-family measure-dc))))
  (define face (cond [(and bold? italic?) 'bold-italic]
                     [(or bold? italic?) (if bold? 'bold 'italic)]
                     [else 'normal]))
  (define key (list fam size bold? italic? mono?))
  (cache-ref table-font-cache
             key
             (λ () (safe-table-font size fam face))))

(define (safe-table-font size fam face)
  (define weight (if (memq face '(bold bold-italic)) 'bold 'normal))
  (let try ([ats (list (list 'roman weight) (list 'normal weight)
                       (list 'roman 'normal) (list 'normal 'normal))])
    (define a (car ats))
    (if (null? (cdr ats))
        (make-object font% size fam (car a) (cadr a))
        (with-handlers ([exn:fail? (λ (e) (try (cdr ats)))])
          (make-object font% size fam (car a) (cadr a))))))

(define table-code-bg (make-object color% 240 240 240))
(define table-link-color (make-object color% 65 105 225))

(define (part-style kind header?)
  (case kind
    [(bold) (values #t #f #f)]
    [(italic) (values #f #t #f)]
    [(bi) (values #t #t #f)]
    [(code) (values #f #f #t)]
    [else (values header? #f #f)]))

(define (str-index-of s sub [start 0])
  (define m (string-length sub))
  (define n (- (string-length s) m))
  (let loop ([i start])
    (cond [(> i n) #f]
          [(string=? (substring s i (+ i m)) sub) i]
          [else (loop (add1 i))])))

(define (digit-start? s)
  (and (string? s)
       (> (string-length s) 0)
       (char-numeric? (string-ref s 0))))

(define (math-content-ok? tex)
  (define n (string-length tex))
  (and (> n 0)
       (not (char=? (string-ref tex 0) #\space))
       (not (char=? (string-ref tex (sub1 n)) #\space))))

(define (scan-math s [from 0])
  (let loop ([i from])
    (define open (str-index-of s "$" i))
    (and open
         (let ([close (str-index-of s "$" (add1 open))])
           (and close
                (if (and (math-content-ok? (substring s (add1 open) close))
                         (not (digit-start? (substring s (add1 close)))))
                    (cons open close)
                    (loop (add1 open))))))))

(define (scan-bold s)
  (define open (str-index-of s "**"))
  (and open
       (let ([close (str-index-of s "**" (+ open 2))])
         (and close (> close (+ open 2)) (cons open close)))))

(define (parse-cell-parts s fsize)
  (cell-parts s fsize #f))

(define (cell-parts s fsize bold?)
  (define (text-part acc str)
    (if (string=? str "") acc (cons (cons (if bold? 'bold 'text) str) acc)))
  (let loop ([s s] [acc '()])
    (define m (scan-math s))
    (define b (and (not bold?) (scan-bold s)))
    (cond
      [(and (not m) (not b)) (reverse (text-part acc s))]
      [(and m (or (not b) (<= (car m) (car b))))
       (loop (substring s (add1 (cdr m)))
             (cons (cons 'math (tex-layout (substring s (add1 (car m)) (cdr m)) fsize))
                   (text-part acc (substring s 0 (car m)))))]
      [else
       (define op (car b))
       (define cl (cdr b))
       (loop (substring s (+ cl 2))
             (for/fold ([acc2 (text-part acc (substring s 0 op))])
                       ([p (in-list (cell-parts (substring s (+ op 2) cl) fsize #t))])
               (cons p acc2)))])))

(define cell-ink-cache (make-hash))
(define (tbox-ink-extent* box)
  (cache-ref cell-ink-cache box
             (λ () (tbox-ink-extent box (tbox-w box) (tbox-h box) (tbox-d box)))))

(define (part-metrics part fsize bold?)
  (match part
    [(cons 'math box)
     (define ink (tbox-ink-extent* box))
     (cons (tbox-w box) (cons (car ink) (cdr ink)))]
    [(cons kind s)
     #:when (and (not (eq? kind 'math)) (string=? s ""))
     (cons 0 (cons 0 0))]
    [(cons kind s)
     (define-values (b i m) (part-style kind bold?))
     (define f (table-font fsize b i m))
     (define-values (w la ld _) (text-extent s f))
     (cons w (cons la ld))]))

(define table-snip%
  (class* snip% ()
    (init-field [rows '()] [aligns '(l)] [fsize 16] [cell-parser parse-cell-parts])
    (super-new)

    (define st (let ([sl (make-object style-list%)])
                 (define d (make-object style-delta%))
                 (send d set-delta 'change-alignment 'bottom)
                 (send sl find-or-create-style (send sl basic-style) d)))
    (send this set-style st)

    (define pad-x table-cell-pad-x)
    (define pad-y table-cell-pad-y)
    (define ncol (for/fold ([m 1]) ([r (in-list rows)]) (max m (length r))))
    (define aligns*
      (for/list ([j (in-range ncol)])
        (if (< j (length aligns)) (list-ref aligns j) 'l)))

    (define cell-metrics
      (for/list ([r (in-list rows)] [ri (in-naturals)])
        (for/list ([cell (in-list r)])
          (define parts (cell-parser cell fsize))
          (define ms (map (lambda (p) (part-metrics p fsize (= ri 0))) parts))
          (define w (for/sum ([m (in-list ms)]) (car m)))
          (define asc (for/fold ([a 0]) ([m (in-list ms)]) (max a (car (cdr m)))))
          (define desc (for/fold ([a 0]) ([m (in-list ms)]) (max a (cdr (cdr m)))))
          (list parts w asc desc))))
    (define colw
      (for/list ([j (in-range ncol)])
        (for/fold ([m 0])
                  ([rm (in-list cell-metrics)]
                   #:when (< j (length rm)))
          (max m (+ (list-ref (list-ref rm j) 1) (* 2 pad-x))))))
    (define rowh
      (for/list ([rm (in-list cell-metrics)])
        (for/fold ([m 0]) ([cm (in-list rm)])
          (max m (+ (caddr cm) (list-ref cm 3) (* 2 pad-y))))))
    (define W (for/sum ([w (in-list colw)]) w))
    (define H (for/sum ([h (in-list rowh)]) h))
    (define rowy
      (let loop ([hs rowh] [acc '()] [y 0])
        (if (null? hs) (reverse acc)
            (loop (cdr hs) (cons y acc) (+ y (car hs))))))
    (define colx
      (let loop ([ws colw] [acc '()] [x 0])
        (if (null? ws) (reverse acc)
            (loop (cdr ws) (cons x acc) (+ x (car ws))))))


    (define grid-color (make-object color% 190 190 190))
    (define head-bg (make-object color% 244 244 244))

    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (when w (set-box! w W))
      (when h (set-box! h H))
      (when descent (set-box! descent 0))
      (when space (set-box! space 2)))

    (define (draw-parts! dc ps px baseline header?)
      (let loop ([ps ps] [x px])
        (unless (null? ps)
          (define p (car ps))
          (define kind (car p))
          (define data (cdr p))
          (cond [(eq? kind 'math)
                 ((tbox-draw data) dc x baseline)
                 (loop (cdr ps) (+ x (tbox-w data)))]
                [(string=? data "")
                 (loop (cdr ps) x)]
                [else
                 (define-values (b i m) (part-style kind header?))
                 (define f (table-font fsize b i m))
                 (define-values (tw la ld _) (text-extent data f))
                 (send dc set-font f)
                 (send dc set-text-foreground (if (eq? kind 'link) table-link-color "black"))
                 (when (eq? kind 'code)
                   (send dc set-brush table-code-bg 'solid)
                   (send dc set-pen table-code-bg 1 'transparent)
                   (send dc draw-rectangle (- x 2) (- baseline la 1) (+ tw 4) (+ la ld 2)))
                 (send dc draw-text data x (- baseline la))
                 (when (eq? kind 'strike)
                   (define ly (- baseline (* la 0.45)))
                   (send dc set-pen "black" 1 'solid)
                   (send dc draw-line x ly (+ x tw) ly))
                 (loop (cdr ps) (+ x tw))]))))

    (define (draw-cell! dc x rm j ry header?)
      (define cm (list-ref rm j))
      (define parts (list-ref cm 0))
      (define content-w (car (cdr cm)))
      (define cw (- (list-ref colw j) (* 2 pad-x)))
      (define al (list-ref aligns* j))
      (define px
        (case al
          [(r) (+ x (list-ref colx j) (- (list-ref colw j) pad-x content-w))]
          [(c) (+ x (list-ref colx j) pad-x (/ (- cw content-w) 2))]
          [else (+ x (list-ref colx j) pad-x)]))
      (define baseline (+ ry pad-y (caddr cm)))
      (draw-parts! dc parts px baseline header?))

    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (when (pair? rows)
        (send dc set-brush head-bg 'solid)
        (send dc set-pen head-bg 1 'transparent)
        (send dc draw-rectangle x y W (car rowh)))

      (for ([rm (in-list cell-metrics)]
            [ry (in-list rowy)]
            [ri (in-naturals)])
        (for ([j (in-range (length rm))])
          (draw-cell! dc x rm j (+ y ry) (= ri 0))))

      (send dc set-brush head-bg 'transparent)
      (send dc set-pen grid-color 1 'solid)
      (for ([ry (in-list (cdr rowy))])
        (send dc draw-line x (+ y ry) (+ x W) (+ y ry)))
      (for ([cx (in-list (cdr colx))])
        (send dc draw-line (+ x cx) y (+ x cx) (+ y H)))
      (send dc draw-rectangle x y W H))))


(define cjk-wordbreak-map%
  (class editor-wordbreak-map%
    (super-new)
    (define/override (get-map ch)
      (if (and (char>=? ch #\u2E80) (char<=? ch #\u9FFF))
          null
          (super get-map ch)))))

(define quote-snip%
  (class* editor-snip% ()
    (super-new)
    (inherit get-editor set-margin show-border)
    (define cached-h 0)
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f]
                                 [space #f] [lspace #f] [rspace #f])
      (define r (super get-extent dc x y w h descent space lspace rspace))
      (when h (set! cached-h (unbox h)))
      r)
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (when (> cached-h 0)
        (send dc set-pen quote-bar-color 1 'transparent)
        (send dc set-brush quote-bar-color 'solid)
        (send dc draw-rectangle x y quote-bar-width cached-h))
      (super draw dc x y left top right bottom dx dy draw-caret))
    (define/public (setup! paras bsize msize line-w [on-link #f])
      (define ed (get-editor))
      (send ed set-wordbreak-map (make-object cjk-wordbreak-map%))
      (send this show-border #f)
      (set-margin quote-text-indent 6 8 6)
      (send ed set-line-spacing quote-line-gap)
      (send ed set-max-width
            (max quote-min-content-width
                 (- line-w quote-text-indent quote-bar-width quote-wrap-slack)))
      (define (emit! seg [fg #f])
        (define fore (or fg quote-foreground))
        (match seg
          [(list 'text s bold? italic? code? strike?)
           (when (not (string=? s ""))
             (cond [strike?
                    (send ed insert (make-object strike-snip% s bsize bold? italic?
                                                fore #f))]
                   [else
                    (define s0 (send ed last-position))
                    (send ed insert s)
                    (define s1 (send ed last-position))
                    (send ed change-style
                          (make-style-delta (if code? (- bsize 1) bsize)
                                            #:family (if code? 'modern 'default)
                                            #:bold (and bold? 'bold)
                                            #:italic (and italic? 'italic)
                                            #:fg fore
                                            #:bg (and code? quote-code-bg)
                                            #:absolute #t)
                          s0 s1)]))]
          [(list 'link subs u)
           (define s0 (send ed last-position))
           (for ([sub (in-list subs)])
             (emit! sub quote-link-color))
           (define s1 (send ed last-position))
           (when (and (> s1 s0) on-link)
             (send ed set-clickback s0 s1 (lambda args (on-link u))))]
          [(list 'image alt u)
           (send ed insert (format "[Image: ~a]" alt))]
          [(list 'math tex)
           (parameterize ([current-tex-color fore])
             (send ed insert (make-object math-snip% tex msize)))]))
      (for ([para (in-list paras)] [i (in-naturals)])
        (for ([seg (in-list para)])
          (emit! seg))
        (unless (= i (sub1 (length paras)))
          (send ed insert "\n")))
      (send ed lock #t))))

(define (make-quote-snip paras bsize msize line-w [on-link #f])
  (define s (make-object quote-snip%))
  (send s setup! paras bsize msize line-w on-link)
  s)


(register-cache-clear!
 (lambda ()
   (hash-clear! strike-font-cache)
   (hash-clear! table-font-cache)
   (hash-clear! math-ink-cache)
   (hash-clear! cell-ink-cache)))
