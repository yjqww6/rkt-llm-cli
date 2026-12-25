#lang racket/gui
;; Chat bubbles (chat-snip%), tool-call cards (tool-snip%), embedded-admin% bridge.
(require framework
         racket/list
         racket/string
         racket/date
         rkt-llm-cli)

(provide gui-copy gui-cut gui-paste gui-undo gui-select-all
         chat-snip%
         chat-parent-ed%
         tool-snip%
         drag-past-threshold?
         msg-content-text
         msg-has-image?
         with-editor-unlocked with-edit-sequence)

(define DEFAULT-CHAT-WIDTH 800)

(define (pad2 n) (string-append (if (< n 10) "0" "") (number->string n)))

(define (time-string)
  (define d (seconds->date (current-seconds)))
  (format "~a:~a" (pad2 (date-hour d)) (pad2 (date-minute d))))

(define small-font
  (make-object font% 11 "Sans" 'default 'normal 'normal))

(define tiny-font
  (make-object font% 10 "Sans" 'default 'normal 'normal))

(define mono-font
  (make-object font% 12 "Monospace" 'modern 'normal 'normal))

(define (text-width dc s)
  (define-values (w h d a) (send dc get-text-extent s))
  w)

(define (user-role? role)
  (and (string? role) (string=? role "user")))

(define USER-COLOR (make-object color% 33 115 70))
(define ASSISTANT-COLOR (make-object color% 70 60 160))
(define TOOL-COLOR (make-object color% 160 100 20))
(define OTHER-COLOR (make-object color% 120 120 120))
(define USER-FILL (make-object color% 221 244 219))
(define ASSISTANT-FILL (make-object color% 246 246 250))
(define TOOL-FILL (make-object color% 253 244 224))
(define OTHER-FILL (make-object color% 245 245 245))

;; (color fill display-name) per role; unknown roles fall back to System.
(define role-info-table
  (hash "user" (list USER-COLOR USER-FILL "You")
        "assistant" (list ASSISTANT-COLOR ASSISTANT-FILL "Assistant")
        "tool" (list TOOL-COLOR TOOL-FILL "Tool")))
(define (role-info role)
  (or (and (string? role) (hash-ref role-info-table role #f))
      (list OTHER-COLOR OTHER-FILL "System")))
(define (role-color role) (first (role-info role)))
(define (bubble-fill role) (second (role-info role)))
(define (role-name role) (third (role-info role)))

(define (text-range txt offset num)
  (cond
    [(or (negative? offset)
         (>= offset (string-length txt))
         (<= num 0))
     ""]
    [else
     (substring txt offset (min (string-length txt) (+ offset num)))]))

(define (get-text!-fill! str txt offset count dt)
  (when (and (positive? count) (not (negative? offset)) (not (negative? dt)))
    (define n (min count
                   (max 0 (- (string-length txt) offset))
                   (max 0 (- (string-length str) dt))))
    (for ([i (in-range n)])
      (string-set! str (+ dt i) (string-ref txt (+ offset i))))))

(define-syntax with-editor-unlocked
  (syntax-rules ()
    [(_ ed body ...)
     (let ([the-ed ed])
       (let ([was (send the-ed is-locked?)])
         (when was (send the-ed lock #f))
         (dynamic-wind void
                       (λ () body ...)
                       (λ () (when was (send the-ed lock #t))))))]))

(define-syntax with-edit-sequence
  (syntax-rules ()
    [(_ ed body ...)
     (let ([the-ed ed])
       (send the-ed begin-edit-sequence)
       (dynamic-wind void
                     (λ () body ...)
                     (λ () (send the-ed end-edit-sequence))))]))

(define (set-clipboard-text! s)
  (send the-clipboard set-clipboard-string s 0))

(define (snip-plain-text snip)
  (or (with-handlers ([exn? (λ (e) #f)])
        (send snip plain-text))
      (send snip get-text 0 (send snip get-count) #t)))

(define (ed-plain-text ed)
  (let loop ([snip (send ed find-snip 0 'after)] [acc '()])
    (cond
      [(not snip) (apply string-append (reverse acc))]
      [else
       (loop (send snip next)
             (cons (snip-plain-text snip) acc))])))

(define (ed-text ed)
  (let ([s (ed-plain-text ed)])
    (if (string=? s "")
        (send ed get-text 0 (send ed last-position) #t)
        s)))

(define (ed-size ed)
  (define w (box 0.0))
  (define h (box 0.0))
  (send ed get-extent w h)
  (values (unbox w) (unbox h)))

(define (load-content-into! ed content [clear? #t])
  (with-editor-unlocked
   ed
   (with-edit-sequence
    ed
    (when clear?
      (send ed delete 0 (send ed last-position)))
    (let loop ([c content])
      (cond
        [(string? c) (send ed insert c (send ed last-position))]
        [(list? c) (for ([item (in-list c)]) (loop item))]
        [(Image? c)
         (define bm
           (let ()
             (define b (make-object bitmap% (open-input-bytes (Image-data c))))
             (if (> (send b get-width) 420)
                 (let* ([s (/ 420 (send b get-width))])
                   (define b2
                     (make-object bitmap% 420
                                 (max 1 (exact-round (* s (send b get-height))))))
                   (define dc (make-object bitmap-dc% b2))
                   (send dc set-scale s s)
                   (send dc set-smoothing 'smoothed)
                   (send dc draw-bitmap b 0 0)
                   b2)
                 b)))
         (when bm
           (send ed insert (make-object image-snip% bm) (send ed last-position))
           (send ed insert "\n" (send ed last-position)))]
        [else (void)])))))

(define (msg-content-text msg)
  (define c (Msg-content msg))
  (cond
    [(string? c) c]
    [else (string-join (filter string? c) "\n")]))

(define (msg-has-image? msg)
  (define c (Msg-content msg))
  (and (list? c) (ormap Image? c)))

;; Locked editors: copy/select only; copy child-editor selections first.
(define (copy-child-selection! ed)
  (and (is-a? ed chat-parent-ed%)
       (let loop ([s (send ed find-snip 0 'after)])
         (and s
              (or (and (is-a? s chat-snip%) (copy-snip-selection! s))
                  (loop (send s next)))))))
(define (sel-text ed)
  (send ed get-text (send ed get-start-position) (send ed get-end-position)))
(define (copy-tool-selection! cs)
  (let loop ([s (send (send cs content-editor) find-snip 0 'after)])
    (cond
      [(not s) #f]
      [(and (is-a? s tool-snip%)
            (has-sel? (send s args-editor))
            (begin (set-clipboard-text!
                    (sel-text (send s args-editor)))
                   #t))]
      [else (loop (send s next))])))
(define (copy-snip-selection! snip)
  (let ([ced (send snip content-editor)]
        [red (send snip reason-editor)])
    (cond
      [(has-sel? ced) (set-clipboard-text! (sel-text ced)) #t]
      [(has-sel? red) (set-clipboard-text! (sel-text red)) #t]
      [(copy-tool-selection! snip) #t]
      [else #f])))
(define (gui-copy ed [ev #f])
  (if (send ed is-locked?)
      (if (copy-child-selection! ed)
          (void)
          (let ([txt (ed-plain-text ed)])
            (if (string=? txt "")
                (send ed copy)
                (set-clipboard-text! txt))))
      (send ed copy))
  #t)
(define (gui-cut ed [ev #f])
  (unless (send ed is-locked?) (send ed cut))
  #t)
(define (gui-paste ed [ev #f] [paste-fn #f])
  (cond
    [(send ed is-locked?) #t] ; swallow: never unlock a read-only editor
    [(and paste-fn (paste-fn ed)) #t]
    [else (send ed paste) #t]))
(define (gui-undo ed [ev #f])
  (unless (send ed is-locked?) (send ed undo))
  #t)
(define (gui-select-all ed [ev #f])
  (send ed select-all)
  #t)

(define (has-sel? ed)
  (not (= (send ed get-start-position) (send ed get-end-position))))

(define (clear-selection! ed)
  (when (has-sel? ed) (send ed set-position 0 0 #f #f)))

(define (drag-past-threshold? x y x0 y0)
  (or (> (abs (- x x0)) 3) (> (abs (- y y0)) 3)))

(define (left-event? event)
  (or (send event button-down? 'left)
      (send event button-up? 'left)
      (and (send event moving?) (send event get-left-down))))

(define tool-snip%
  (class snip%
    (init-field name args)
    (super-new)
    (define LINE-H 13)
    (define PAD 5)
    (define MAX-W 440)
    (define TEXT-W (- MAX-W (* 2 PAD)))
    (define HEADER-H 15)
    (define COLLAPSED-LINES 5)
    (define collapsed? #t)

    ;; Args in a child editor for selection/copy; snip draws card chrome only.
    (define args-ed (make-object text%))
    (send args-ed auto-wrap #t)
    (send args-ed set-max-width TEXT-W)
    (define args-admin (make-object embedded-admin% this))
    (send args-ed set-admin args-admin)

    (define args-style
      (let ()
        (define sl (send args-ed get-style-list))
        (define d (make-object style-delta%))
        ;; 'modern is the monospace family (matches mono-font).
        (send d set-delta 'change-family 'modern)
        (send d set-delta 'change-size 12)
        (send sl find-or-create-style (send sl find-named-style "Standard") d)))

    (send args-ed lock #f)
    (send args-ed insert args 0)
    (when (not (string=? args ""))
      (send args-ed change-style args-style 0 (send args-ed last-position)))
    (send args-ed lock #t)

    (define/private (line-height dc)
      (define-values (w h d a) (send dc get-text-extent "M" mono-font))
      (max 1 (exact-round h)))

    ;; set-max-width forces reflow while locked, so extent reflects wrap width.
    (define/private (args-extent)
      (send args-ed set-max-width TEXT-W)
      (ed-size args-ed))

    (define/private (card-metrics dc)
      (define-values (aw ah) (args-extent))
      (define lh (line-height dc))
      (define nlines (add1 (send args-ed last-line)))
      (define cap-h (* COLLAPSED-LINES lh))
      (define hidden? (and collapsed? (> ah cap-h)))
      (define vis-h (if hidden? cap-h ah))
      (define marker-h (if hidden? lh 0))
      (define nvis (max 1 (quotient vis-h lh)))
      (values (max 120 (min MAX-W (+ aw (* 2 PAD))))
              (+ HEADER-H vis-h marker-h (* 2 PAD))
              vis-h
              (if hidden? (max 0 (- nlines nvis)) 0)))

    (define/public (set-collapsed! c)
      (unless (eq? collapsed? c)
        (set! collapsed? c)
        (when c (clear-selection! args-ed))
        (define a (send this get-admin))
        (when a (send a resized this #t))))

    (define/public (args-editor) args-ed)
    (define/public (is-collapsed?) collapsed?)

    (define/override (get-extent dc x y w h descent space lspace rspace)
      (define-values (mw mh _vis-h _hidden) (card-metrics dc))
      (when w (set-box! w (exact->inexact mw)))
      (when h (set-box! h (exact->inexact mh)))
      (when descent (set-box! descent 0.0))
      (when space (set-box! space 2.0))
      (when lspace (set-box! lspace 0.0))
      (when rspace (set-box! rspace 0.0)))

    (define/override (draw dc x y left top right bottom dx dy caret)
      (define-values (mw mh vis-h hidden) (card-metrics dc))
      ;; Clip to card: child-editor drawing would spill past wrap width.
      (let ([cr (make-object region% dc)])
        (send cr set-rectangle x y mw mh)
        (send dc set-clipping-region cr))
      (send dc set-brush (make-object color% 250 250 240) 'solid)
      (send dc set-pen (make-object color% 200 190 150) 1 'solid)
      (send dc draw-rounded-rectangle x y mw mh 6)
      (send dc set-font small-font)
      (send dc set-text-foreground (make-object color% 120 80 10))
      (send dc draw-text (string-append "⚙ " name) (+ x PAD) (+ y 2))
      (define ax (+ x PAD))
      (define ay (+ y (+ HEADER-H PAD)))
      (send args-admin set-origin! ax ay TEXT-W vis-h)
      (send args-admin with-dc dc ax ay
            (λ () (send args-ed refresh 0 0 TEXT-W vis-h
                        (if (has-sel? args-ed) 'show-caret 'no-caret) #f)))
      (when (positive? hidden)
        (send dc set-font small-font)
        (send dc set-text-foreground (make-object color% 112 128 144))
        (send dc draw-text (format "... ~a lines hidden ..." hidden)
              ax (- (+ y mh) PAD (line-height dc))))
      (let ([cr (make-object region% dc)])
        (send cr set-rectangle left top
              (max 0 (- right left)) (max 0 (- bottom top)))
        (send dc set-clipping-region cr)))

    ;; Left-button events in args area go to child editor, expanded only.
    (define/override (on-event dc x y ex ey event)
      (when (and (not collapsed?) (left-event? event))
        (define-values (_mw _mh vis-h _hidden) (card-metrics dc))
        (define sxl (- (send event get-x) x))
        (define syl (- (send event get-y) y))
        (define ay (+ HEADER-H PAD))
        (when (and (>= sxl 0) (<= sxl TEXT-W)
                   (>= syl (- ay PAD)) (< syl (+ ay vis-h PAD)))
          (send args-admin with-dc dc (+ x PAD) (+ y ay)
                (λ () (send args-ed on-event event)))))
      (super on-event dc x y ex ey event))

    (define/public (plain-text)
      (string-append name ": " args))
    (define/public (do-copy-to dest)
      (cond
        [(is-a? dest snip%) (void)]
        [else (send dest insert (plain-text))]))
    (define/override (get-text offset num pasteable?)
      (text-range (plain-text) offset num))
    (define/override (get-text! str offset count dt)
      (get-text!-fill! str (plain-text) offset count dt))
    (define/override (copy)
      (make-object tool-snip% name args))
    (define/override (write f)
      (send f put (string->bytes/utf-8 name))
      (send f put (string->bytes/utf-8 args))
      (void))

    (send this set-flags
          (cons 'handles-all-mouse-events (send this get-flags)))

    (send this set-snipclass tool-snip-sc)))

(define MARGIN 8)
(define AVATAR 26)
(define GAP 8)
(define HEADER 15)
(define BP 8)
(define RADIUS 8)
(define BOTTOM-GAP 6)
(define COLLAPSE-LINES 7)

(define chat-snip%
  (class snip%
    (init-field [role "assistant"]
                [msg #f]
                [name #f]
                [busy? #f]
                [canvas #f])
    (super-new)
    (define time-str (time-string))
    (define content-ed (make-object text%))
    (define reason-ed (make-object text%))
    (send content-ed auto-wrap #t)
    (send reason-ed auto-wrap #t)
    (define content-admin (make-object embedded-admin% this))
    (define reason-admin (make-object embedded-admin% this))

    (define content-collapsed? #t)
    (define reason-collapsed? #t)
    (define aborted? #f)

    ;; Measure in small-font: mh must not depend on the dc's current font.
    (define/private (line-metrics dc)
      (define-values (w1 h1 d1 a1) (send dc get-text-extent "M" small-font))
      (define-values (w2 h2 d2 a2) (send dc get-text-extent "M\nM" small-font))
      (values h1 (- h2 h1)))

    (define TAIL-SHOWN (- COLLAPSE-LINES 2))
    (define/private (visual-lines ed)
      (add1 (send ed last-line)))
    (define/private (hidden-lines ed)
      (max 1 (- (visual-lines ed) TAIL-SHOWN)))
    (define/private (tail-window ed full-h)
      (define n (visual-lines ed))
      (cond
        [(<= n TAIL-SHOWN) (values 0.0 full-h)]
        [else
         (define start (send ed line-location (- n TAIL-SHOWN) #t))
         (define last-top (send ed line-location (sub1 n) #t))
         (define bottom (send ed line-location (sub1 n) #f))
         (if (zero? start)
             (values 0.0 full-h)
             ;; Trailing empty line measures height 0; give it a full
             ;; line so the window stays TAIL-SHOWN lines tall.
             (let* ([vis (- bottom start)]
                    [vis (if (= bottom last-top)
                             (+ vis (- last-top (send ed line-location (- (sub1 n) 1) #t)))
                             vis)])
               (values start (max 0.0 vis))))]))

    (define/private (tool-snips)
      (let loop ([s (send content-ed find-snip 0 'after)] [acc '()])
        (cond
          [(not s) (reverse acc)]
          [(is-a? s tool-snip%) (loop (send s next) (cons s acc))]
          [else (loop (send s next) acc)])))

    (define/public (toggle-content-collapse!)
      (set! content-collapsed? (not content-collapsed?))
      (for ([s (in-list (tool-snips))])
        (send s set-collapsed! content-collapsed?))
      (send this size-cache-invalid)
      (notify-resize!))
    (define/public (toggle-reason-collapse!)
      (set! reason-collapsed? (not reason-collapsed?))
      (send this size-cache-invalid)
      (notify-resize!))
    (define admin-on? #f)

    (define/private (ensure-admin!)
      (unless admin-on?
        (set! admin-on? #t)
        (send content-ed set-admin content-admin)
        (send reason-ed set-admin reason-admin)))

    ;; redraw-now #t outside edit sequences, so streaming paints per
    ;; chunk instead of deferring until the next scroll/focus change.
    (define/private (notify-resize!)
      (define a (send this get-admin))
      (when a
        (send a resized this
              (not (send (send a get-editor) in-edit-sequence?)))))

    (define/private (show-reason?)
      (> (send reason-ed last-position) 0))

    (define/private (available-width)
      (max 200
           (if canvas
               (let-values ([(w h) (send canvas get-client-size)])
                 (max 0 (- w (* 2 (send canvas horizontal-inset)))))
               DEFAULT-CHAT-WIDTH)))

    (define/private (bubble-w)
      (max 160 (- (available-width) (* 2 MARGIN) AVATAR GAP)))

    ;; Cache key: width, collapse flags, dc metrics, editor lengths.
    ;; size-cache-invalid is the only invalidation funnel; abort!/set-busy!
    ;; don't affect it.
    (define layout-cache #f)
    (define/override (size-cache-invalid)
      (set! layout-cache #f)
      (super size-cache-invalid))
    (define/private (layout [dc #f])
      (ensure-admin!)
      (define cw (max 80 (- (bubble-w) (* 2 BP))))
      (define sr? (show-reason?))
      (define-values (ink-h adv) (if dc (line-metrics dc) (values 0 0)))
      (define mh
        (if (> adv 0)
            (begin (set! last-mh (max 1 (exact-round adv))) (max 1 (exact-round adv)))
            (or last-mh 19)))
      (define key (list cw sr? content-collapsed? reason-collapsed?
                        ink-h adv mh
                        (send content-ed last-position)
                        (send reason-ed last-position)))
      (define cached (and (pair? layout-cache) (equal? (car layout-cache) key) (cdr layout-cache)))
      (or cached
          (let ([L (layout-uncached dc cw sr? ink-h adv mh)])
            (set! layout-cache (cons key L))
            L)))
    (define/private (layout-uncached dc cw sr? ink-h adv mh)
      (ensure-admin!)
      (send content-ed set-max-width cw)
      (when sr? (send reason-ed set-max-width cw))
      (define-values (chw chh) (ed-size content-ed))
      (define-values (rhw rhh) (if sr? (ed-size reason-ed) (values 0 0)))
      (define kh (max 0 (+ ink-h (* (- COLLAPSE-LINES 1) adv))))
      (define c-n (visual-lines content-ed))
      (define r-n (visual-lines reason-ed))
      (define c-mark? (and content-collapsed?
                           (if c-n (> c-n TAIL-SHOWN) (and (> adv 0) (> chh kh)))))
      (define r-mark? (and reason-collapsed? sr?
                           (if r-n (> r-n TAIL-SHOWN) (and (> adv 0) (> rhh kh)))))
      (define-values (ch-off ch-vis)
        (if c-mark? (tail-window content-ed chh) (values 0.0 chh)))
      (define-values (rh-off rh-vis)
        (if (and sr? r-mark?) (tail-window reason-ed rhh) (values 0.0 rhh)))
      (define bw (bubble-w))
      (define bh (+ BP (if sr? (+ (if r-mark? mh 0) 2 rh-vis 6) 0)
                    (if c-mark? mh 0) ch-vis BP))
      (define total-h (+ HEADER 2 bh BOTTOM-GAP))
      (define bx (if (user-role? role) MARGIN (- (available-width) MARGIN bw)))
      (define by (+ HEADER 2))
      (define sep-y (+ by BP))
      (define ry (+ sep-y (if r-mark? mh 0)))
      (define cy (+ ry (if sr? (+ 2 rh-vis 6) 0)
                    (if c-mark? mh 0)))
      (when sr? (send reason-admin set-origin! (+ bx BP) (- (+ ry 2) rh-off) cw rh-vis))
      (send content-admin set-origin! (+ bx BP) (- cy ch-off) cw ch-vis)
      (hash 'bw bw 'bh bh 'total-h total-h 'bx bx 'by by
            'cw cw 'chh chh 'sr? sr? 'rhh rhh
            'chv ch-vis 'choff ch-off 'rhv rh-vis 'roff rh-off
            'sep-y sep-y 'ry ry 'cy cy
            'r-mark? r-mark? 'c-mark? c-mark? 'mh mh
            'rhn (hidden-lines reason-ed) 'chn (hidden-lines content-ed)
            'avatar-x (if (user-role? role) (- (available-width) MARGIN AVATAR) MARGIN)
            'avatar-y (+ by 4)))

    ;; Scroll WITHIN this snip, one step = one drawn line. Step size
    ;; from text metrics only: a tall tool card would poison a
    ;; line-location fallback and scroll whole cards at a time.
    (define last-mh #f)
    (define/private (metrics-dc)
      (define a (send this get-admin))
      (and a (send a get-dc)))
    (define/override (get-num-scroll-steps)
      (define L (layout (metrics-dc)))
      (define total (exact-round (hash-ref L 'total-h)))
      (define mh (max 1 (hash-ref L 'mh)))
      (inexact->exact (max 1 (ceiling (/ total mh)))))
    (define/override (find-scroll-step yy)
      (define L (layout (metrics-dc)))
      (define mh (max 1 (hash-ref L 'mh)))
      (inexact->exact
       (max 0 (ceiling (/ (max 0.0 (exact->inexact (round yy))) mh)))))
    (define/override (get-scroll-step-offset n)
      (define L (layout (metrics-dc)))
      (define mh (max 1 (hash-ref L 'mh)))
      (min (exact->inexact (* n mh))
           (exact->inexact (hash-ref L 'total-h))))

    (define/override (get-extent dc x y w h descent space lspace rspace)
      (define L (layout dc))
      (when w (set-box! w (exact->inexact (available-width))))
      (when h (set-box! h (exact->inexact (hash-ref L 'total-h))))
      (when descent (set-box! descent 0.0))
      (when space (set-box! space 4.0))
      (when lspace (set-box! lspace 0.0))
      (when rspace (set-box! rspace 0.0)))

    (define/private (draw-header dc L ox oy)
      (send dc set-font tiny-font)
      (define nm (if (string? name) name (role-name role)))
      (define bx (+ ox (hash-ref L 'bx)))
      (define bw (hash-ref L 'bw))
      (define y (- (+ oy (hash-ref L 'by)) 12))
      (define nw (text-width dc nm))
      (define tw (text-width dc time-str))
      (send dc set-text-foreground (make-object color% 130 130 130))
      (if (user-role? role)
          (begin
            (send dc draw-text time-str (- (+ bx bw) tw) y)
            (send dc set-text-foreground (role-color role))
            (send dc draw-text nm (- (+ bx bw) tw 6 nw) y))
          (begin
            (send dc set-text-foreground (role-color role))
            (send dc draw-text nm (+ ox (hash-ref L 'avatar-x) AVATAR GAP) y)
            (send dc set-text-foreground (make-object color% 130 130 130))
            (send dc draw-text time-str (+ ox (hash-ref L 'avatar-x) AVATAR GAP nw 8) y)))
      (send dc set-brush (role-color role) 'solid)
      (send dc set-pen (role-color role) 1 'solid)
      (send dc draw-ellipse (+ ox (hash-ref L 'avatar-x)) (+ oy (hash-ref L 'avatar-y)) AVATAR AVATAR)
      (send dc set-font small-font)
      (send dc set-text-foreground (make-object color% 255 255 255))
      (define initial (substring (role-name role) 0 1))
      (define iw (text-width dc initial))
      (define ih
        (let ()
          (define-values (w h d a) (send dc get-text-extent initial))
          h))
      (send dc draw-text initial
            (+ ox (hash-ref L 'avatar-x) (/ (- AVATAR iw) 2))
            (+ oy (hash-ref L 'avatar-y) (/ (- AVATAR ih) 2))))

    (define/override (draw dc x y left top right bottom dx dy caret)
      (define L (layout dc))
      (when (getenv "SNIP_DEBUG")
        (eprintf "DRAW role=~a x=~a y=~a clip=(~a ~a ~a ~a) L=~a\n" role x y
                 left top right bottom
                 (for/list ([(k v) (in-hash L)]) (cons k v))))
      (define bx (+ x (hash-ref L 'bx)))
      (define by (+ y (hash-ref L 'by)))
      (define bw (hash-ref L 'bw))
      (define bh (hash-ref L 'bh))
      (send dc set-brush (bubble-fill role) 'solid)
      (send dc set-pen (make-object color% 205 205 210) 1 'solid)
      (send dc draw-rounded-rectangle bx by bw bh RADIUS)
      (draw-header dc L x y)
      (define (draw-mark! ty n)
        (send dc set-font small-font)
        (send dc set-text-foreground (make-object color% 112 128 144))
        (define s (string-append "..." (number->string n) " lines hidden ..."))
        (send dc draw-text s (- (+ bx bw) BP (text-width dc s)) ty))
      (when (hash-ref L 'sr?)
        (send dc set-pen (make-object color% 220 220 225) 1 'solid)
        (define ry-abs (+ y (hash-ref L 'sep-y)))
        (send dc draw-line (+ bx BP) ry-abs (+ bx (- bw BP)) ry-abs)
        (when (hash-ref L 'r-mark?)
          (draw-mark! (+ y (hash-ref L 'sep-y)) (hash-ref L 'rhn)))
        (ensure-admin!)
        (send reason-admin with-dc dc (+ bx BP)
              (+ y (hash-ref L 'ry) 2 (- (hash-ref L 'roff)))
              (λ () (send reason-ed refresh 0 (hash-ref L 'roff) (hash-ref L 'cw)
                         (hash-ref L 'rhv) (if (has-sel? reason-ed) 'show-caret 'no-caret) #f))))
      (when (hash-ref L 'c-mark?)
        (draw-mark! (+ y (- (hash-ref L 'cy) (hash-ref L 'mh))) (hash-ref L 'chn)))
      (ensure-admin!)
      (send dc set-text-foreground (make-object color% 20 20 20))
      (send content-admin with-dc dc (+ bx BP)
            (+ y (hash-ref L 'cy) (- (hash-ref L 'choff)))
            (λ () (send content-ed refresh 0 (hash-ref L 'choff) (hash-ref L 'cw)
                       (hash-ref L 'chv) (if (has-sel? content-ed) 'show-caret 'no-caret) #f)))
      (define (draw-placeholder! text color)
        (send dc set-font small-font)
        (send dc set-text-foreground color)
        (send dc draw-text text (+ bx BP) (+ y (hash-ref L 'cy))))
      (when (and busy? (zero? (send content-ed last-position)) (not (hash-ref L 'sr?)))
        (draw-placeholder! "Thinking..." (make-object color% 150 150 150)))
      (when (and aborted? (zero? (send content-ed last-position)) (not (hash-ref L 'sr?)))
        (draw-placeholder! "Interrupted" (make-object color% 160 100 20)))
      (send dc set-font small-font))

    (define content-style
      (let ()
        (define sl (send content-ed get-style-list))
        (define d (make-object style-delta%))
        (send d set-delta 'change-size 13)
        (send sl find-or-create-style (send sl find-named-style "Standard") d)))

    (define reason-style
      (let ()
        (define sl (send reason-ed get-style-list))
        (define d (make-object style-delta%))
        (send d set-delta 'change-italic)
        (send d set-delta-foreground "slategray")
        (send sl find-or-create-style (send sl find-named-style "Standard") d)))

    (define/private (style-range! ed st start end)
      (when (and st (> end start))
        (send ed change-style st start end)))

    (define-syntax with-child-unlocked
      (syntax-rules ()
        [(_ body ...)
         (let ([c-was (send content-ed is-locked?)]
               [r-was (send reason-ed is-locked?)])
           (when c-was (send content-ed lock #f))
           (when r-was (send reason-ed lock #f))
           (dynamic-wind void
                         (λ () body ...)
                         (λ ()
                           (when c-was (send content-ed lock #t))
                           (when r-was (send reason-ed lock #t)))))]))

    (define/private (lock-child-editors!)
      (send content-ed lock #t)
      (send reason-ed lock #t))

    (define/public (append-chunk! s [type 'content])
      (set! aborted? #f)
      (define (append-to! ed style)
        (define start (send ed last-position))
        (with-edit-sequence
         ed
         (send ed insert s (send ed last-position))
         (style-range! ed style start (send ed last-position))))
      (with-child-unlocked
        (ensure-admin!)
        (if (eq? type 'think)
            (append-to! reason-ed reason-style)
            (append-to! content-ed content-style)))
      (send this size-cache-invalid)
      (notify-resize!))

    (define/public (finalize! m)
      (set! aborted? #f)
      (set! msg m)
      (when m
        (with-child-unlocked
          (load-content-into! content-ed (Msg-content m))
          (style-range! content-ed content-style 0 (send content-ed last-position))
          (load-content-into! reason-ed (or (Msg-reasoning-content m) ""))
          (style-range! reason-ed reason-style 0 (send reason-ed last-position))
          (for ([tc (in-list (Msg-tool-calls m))])
            ;; Keep each tool card on its own line: inline text next to
            ;; a tall snip is drawn at the bottom of the snip's line.
            (define pos (send content-ed last-position))
            (when (> pos 0)
              (unless (equal? (send content-ed get-text (sub1 pos) pos) "\n")
                (send content-ed insert "\n" pos)))
            (define ts
              (make-object tool-snip% (ToolCall-name tc) (ToolCall-arguments tc)))
            (send ts set-collapsed! content-collapsed?)
            (send content-ed insert ts (send content-ed last-position))
            (send content-ed insert "\n" (send content-ed last-position)))))
      (lock-child-editors!)
      (send this size-cache-invalid)
      (notify-resize!))

    (define/public (set-busy! b)
      (set! busy? b)
      (notify-resize!))

    (define/public (is-busy?) busy?)
    (define/public (is-aborted?) aborted?)
    (define/public (layout-info)
      (layout #f))
    (define/public (content-editor) content-ed)
    (define/public (reason-editor) reason-ed)
    (define/public (clear-selections!)
      (clear-selection! content-ed)
      (clear-selection! reason-ed)
      (for ([s (in-list (tool-snips))])
        (clear-selection! (send s args-editor))))
    (define/public (plain-text)
      (full-text))

    (define/public (abort!)
      (set! busy? #f)
      (set! aborted? #t)
      (send content-ed lock #t)
      (send reason-ed lock #t)
      (notify-resize!))

    (define/public (full-text)
      (string-join
       (filter (λ (s) (not (string=? s "")))
               (list (ed-text reason-ed) (ed-text content-ed)))
       "\n"))

    (define/public (copy-what! what)
      (set-clipboard-text!
       (case what
         [("content") (ed-text content-ed)]
         [("reason") (ed-text reason-ed)]
         [else (full-text)])))

    (define right-down? #f)
    (define right-dragging? #f)
    (define right-down-x 0)
    (define right-down-y 0)
    (define/private (note-right-motion! event)
      (when right-down?
        (when (or right-dragging? (send event dragging?)
                  (drag-past-threshold? (send event get-x) (send event get-y)
                                        right-down-x right-down-y))
          (set! right-dragging? #t))))
    (define/private (show-chat-menu! event ex ey)
      (define pm (make-object popup-menu%))
      (define items
        (list (cons "Copy Content" (λ () (copy-what! "content")))
              (cons "Copy Reasoning" (λ () (copy-what! "reason")))
              (cons "Copy All" (λ () (copy-what! "all")))))
      (when (show-reason?)
        (set! items
              (append items
                      (list (cons (if reason-collapsed?
                                      "Expand Reasoning"
                                      "Collapse Reasoning")
                                  (λ () (send this toggle-reason-collapse!)))))))
      (set! items
            (append items
                    (list (cons (if content-collapsed?
                                    "Expand Content"
                                    "Collapse Content")
                                (λ () (send this toggle-content-collapse!))))))
      (for ([item (in-list items)])
        (new menu-item% [parent pm]
             [label (car item)]
             [callback (λ (i e) ((cdr item)))]))
      (when canvas
        (let ()
          (define px (send event get-x))
          (define py (send event get-y))
          (send canvas popup-menu pm px py))))
    (define/private (forward-left-event! dc x y event)
      (let ()
        (define L (layout #f))
        (define sxl (- (send event get-x) x))
        (define syl (- (send event get-y) y))
        (define bx0 (hash-ref L 'bx))
        (when (and (>= sxl bx0) (<= sxl (+ bx0 (hash-ref L 'bw))))
          (define tx (+ x bx0 BP))
          (define r0 (+ (hash-ref L 'ry) 2))
          (define c0 (hash-ref L 'cy))
          (define (forward-to! admin ed y-off off)
            (send admin with-dc dc tx (+ y y-off (- off))
                  (λ () (send ed on-event event))))
          (cond
            [(and (hash-ref L 'sr?)
                  (>= syl r0) (< syl (+ r0 (hash-ref L 'rhv))))
             (forward-to! reason-admin reason-ed r0 (hash-ref L 'roff))]
            [(and (>= syl c0) (< syl (+ c0 (hash-ref L 'chv))))
             (forward-to! content-admin content-ed c0 (hash-ref L 'choff))]
            [else (void)])
          (define a (send this get-admin))
          (when a
            (let ([ped (send a get-editor)])
              (when (is-a? ped chat-parent-ed%)
                (send ped note-selection! this)))
            (send a needs-update this x y
                  (hash-ref L 'bw) (hash-ref L 'total-h))))))
    (define/override (on-event dc x y ex ey event)
      (when (left-event? event)
        (forward-left-event! dc x y event))
      (cond
        [(send event button-down? 'right)
         (set! right-down? #t)
         (set! right-dragging? #f)
         (set! right-down-x (send event get-x))
         (set! right-down-y (send event get-y))]
        [right-down?
         (note-right-motion! event)])
      (when (send event button-up? 'right)
        (note-right-motion! event)
        (define click? (not right-dragging?))
        (set! right-down? #f)
        (set! right-dragging? #f)
        (when click? (show-chat-menu! event ex ey)))
      (super on-event dc x y ex ey event))

    (define/public (do-copy-to dest)
      (cond
        [(is-a? dest snip%) (void)]
        [else (send dest insert (full-text))]))

    ;; Atomic snip (count 1); full text via plain-text / do-copy-to.
    (define/override (get-text offset num pasteable?)
      (text-range (full-text) offset num))

    (define/override (get-text! str offset count dt)
      (get-text!-fill! str (full-text) offset count dt))

    (define/override (write f)
      (send f put (string->bytes/utf-8 (if (string? role) role "")))
      (send f put (string->bytes/utf-8 (if (string? name) name "")))
      (send f put (if busy? #"1" #"0"))
      (send f put (string->bytes/utf-8 (ed-text content-ed)))
      (send f put (string->bytes/utf-8 (ed-text reason-ed)))
      (void))

    (define/public (load-plain-text! ct [rt ""])
      (with-child-unlocked
        (when (and (string? ct) (not (string=? ct "")))
          (send content-ed insert ct (send content-ed last-position)))
        (when (and (string? rt) (not (string=? rt "")))
          (send reason-ed insert rt (send reason-ed last-position))))
      (lock-child-editors!)
      (send this size-cache-invalid))

    ;; Preserve editor text, not just msg (reader snips have msg #f).
    (define/override (copy)
      (if msg
          (make-object chat-snip% role msg name busy? canvas)
          (let ([s (make-object chat-snip% role #f name busy? canvas)])
            (send s load-plain-text! (ed-text content-ed) (ed-text reason-ed))
            s)))

    (send this set-flags
          (cons 'handles-all-mouse-events (send this get-flags)))

    (send this set-snipclass chat-snip-sc)

    (when msg (finalize! msg))))

;; Parent editor: suppress whole-snip selection on chat-snip% (children handle it).
(define chat-parent-ed%
  (class text%
    (super-new)
    ;; Selecting in one bubble clears every other bubble's selection.
    (define/public (note-selection! snip)
      (let loop ([s (send this find-snip 0 'after)])
        (when (and s (not (eq? s snip)))
          (when (is-a? s chat-snip%)
            (send s clear-selections!))
          (loop (send s next)))))
    (define/private (on-chat-snip? event)
      (with-handlers ([exn? (λ (e) #f)])
        (define sx (box 0.0))
        (define sy (box 0.0))
        (define dc (send (send this get-admin) get-dc sx sy))
        (and dc
             (let ([x (+ (send event get-x) (unbox sx))]
                   [y (+ (send event get-y) (unbox sy))])
               (let ([snip (send this find-snip (send this find-position x y #f) 'after)])
                 (and snip
                      (is-a? snip chat-snip%)
                      (let ([tx (box 0.0)] [ty (box 0.0)]
                            [bx2 (box 0.0)] [by2 (box 0.0)])
                        (send this get-snip-location snip tx ty)
                        (send this get-snip-location snip bx2 by2 #t)
                        (and (>= y (unbox ty)) (<= y (unbox by2))))))))))
    (define/override (on-local-event event)
      (if (on-chat-snip? event)
          (void)
          (super on-local-event event)))))

(define embedded-admin%
  (class editor-admin%
    (init-field owner)
    (super-new)
    ;; Child-editor (0,0) in owner-snip coordinates, plus displayed size.
    (define ox 0.0)
    (define oy 0.0)
    (define ow 0.0)
    (define oh 0.0)
    (define state #f)
    (define/public (get-snip) owner)
    (define/public (set-origin! x y w h)
      (set! ox x)
      (set! oy y)
      (set! ow w)
      (set! oh h))
    (define/public (with-dc dc x y thunk)
      (define other (list dc x y))
      (define old state)
      (dynamic-wind (λ () (set! state other))
                    thunk
                    (λ () (set! state old))))
    (define/override (get-dc [x #f] [y #f])
      (if state
          (begin
            (when (box? x) (set-box! x (- (list-ref state 1))))
            (when (box? y) (set-box! y (- (list-ref state 2))))
            (list-ref state 0))
          (let ([a (send owner get-admin)])
            (when (box? x) (set-box! x 0.0))
            (when (box? y) (set-box! y 0.0))
            (and a (send a get-dc)))))
    (define/override (get-view x y w h [full? #f])
      (define a (send owner get-admin))
      (cond
        [(not a)
         (for ([b (in-list (list x y w h))])
           (when (box? b) (set-box! b 0.0)))]
        [(and (positive? ow) (positive? oh))
         (define sx (box 0.0))
         (define sy (box 0.0))
         (define sw (box 0.0))
         (define sh (box 0.0))
         (send a get-view sx sy sw sh owner)
         (when x (set-box! x (max 0.0 (- (unbox sx) ox))))
         (when y (set-box! y (max 0.0 (- (unbox sy) oy))))
         (when w
           (set-box! w (max 0.0 (- (min (+ (unbox sx) (unbox sw)) (+ ox ow))
                                   (max (unbox sx) ox)))))
         (when h
           (set-box! h (max 0.0 (- (min (+ (unbox sy) (unbox sh)) (+ oy oh))
                                   (max (unbox sy) oy)))))]
        [else
         (send a get-view x y w h owner)]))
    (define/override (resized redraw-now)
      (define a (send owner get-admin))
      (when a (send a resized owner redraw-now)))
    (define/override (needs-update x y w h)
      (define a (send owner get-admin))
      (when a (send a needs-update owner (+ x ox) (+ y oy) w h)))
    (define/override (scroll-to x y w h [refresh? #t] [bias 'none])
      ;; Swallow scrolls while busy: child caret moves would drag
      ;; the parent viewport; the tail window is drawn from ch-off/roff.
      (when (and (not (send owner is-busy?))
                 (send owner get-admin))
        (send (send owner get-admin) scroll-to owner (+ x ox) (+ y oy) w h refresh? bias)))
    (define/override (refresh-delayed?)
      (define a (send owner get-admin))
      (and a (send (send a get-editor) refresh-delayed?)))
    (define/override (grab-caret [dist 'global])
      (define a (send owner get-admin))
      (when a (send a set-caret-owner owner dist)))
    (define/public (set-caret-owner [snip #f] [dist 'immediate])
      (define a (send owner get-admin))
      (when a (send a set-caret-owner owner dist)))))

(define chat-snip-sc
  (let ([sc (make-object
             (class snip-class%
               (define/override (read in)
                 (with-handlers ([exn? (λ (e) #f)])
                   (define rl (bytes->string/utf-8 (send in get-bytes)))
                   (define nl (bytes->string/utf-8 (send in get-bytes)))
                   (define bb (send in get-bytes))
                   (define ct (bytes->string/utf-8 (send in get-bytes)))
                   (define rt (bytes->string/utf-8 (send in get-bytes)))
                   (define s
                     (make-object chat-snip%
                                   (if (string=? rl "") "assistant" rl)
                                   #f
                                   (if (string=? nl "") #f nl)
                                   (and (not (bytes=? bb #"0")) (not (zero? (bytes-length bb))))))
                   (send s load-plain-text! ct rt)
                   s))
               (super-new)))])
    (send sc set-classname "chat-gui:chat-snip")
    sc))

(define tool-snip-sc
  (let ([sc (make-object
             (class snip-class%
               (define/override (read in)
                 (with-handlers ([exn? (λ (e) #f)])
                   (define nm (bytes->string/utf-8 (send in get-bytes)))
                   (define ar (bytes->string/utf-8 (send in get-bytes)))
                   (make-object tool-snip% nm ar)))
               (super-new)))])
    (send sc set-classname "chat-gui:tool-snip")
    sc))

(send (the-snip-class-list) add chat-snip-sc)
(send (the-snip-class-list) add tool-snip-sc)
(when (getenv "SNIP_DEBUG")
  (eprintf "SNIPCLASS-REG ok\n") (flush-output))

(module+ test
  (require rackunit
           framework
           rkt-llm-cli)

  (test-case "user vs assistant layout"
    (define u (make-object chat-snip% "user" (make-user "hi") #f #f #f))
    (define a (make-object chat-snip% "assistant" (make-assistant "hi") #f #f #f))
    (check-equal? (hash-ref (send u layout-info) 'bx) 8)
    (check-equal? (hash-ref (send u layout-info) 'avatar-x) 766)
    (check-equal? (hash-ref (send a layout-info) 'bx) 42)
    (check-equal? (hash-ref (send a layout-info) 'avatar-x) 8))

  (test-case "snip text protocol"
    (define h (make-object chat-snip% "assistant" (make-assistant "hello") #f #f #f))
    (check-equal? (send h get-text 0 1 #t) "h")
    (check-equal? (send h get-text 1 2 #t) "el")
    (check-equal? (send h get-text 5 1 #t) "")
    (define buf (make-string 3 #\?))
    (send h get-text! buf 1 2 0)
    (check-equal? buf "el?")
    (define buf2 (make-string 3 #\?))
    (send h get-text! buf2 0 2 1)
    (check-equal? buf2 "?he")
    (define t (make-object tool-snip% "read" "file.txt"))
    (check-equal? (send t get-text 0 5 #t) "read:")
    (check-equal? (send t plain-text) "read: file.txt"))

  (test-case "copy preserves content and class"
    (define t (make-object tool-snip% "read" "file.txt"))
    (define tc (send t copy))
    (check-true (is-a? tc tool-snip%))
    (check-equal? (send tc plain-text) "read: file.txt")
    (send t do-copy-to (make-object snip%)) ; must not assume append-text
    (define r (make-object chat-snip% "user" #f #f #f #f))
    (send r load-plain-text! "clipboard text" "clipboard reason")
    (check-true (send (send r content-editor) is-locked?))
    (define rc (send r copy))
    (check-true (is-a? rc chat-snip%))
    (check-equal? (send rc full-text) "clipboard reason\nclipboard text"))

  (test-case "finalize clears stale reasoning; abort preserves partial"
    (define f (make-object chat-snip% "assistant" #f #f #f #f))
    (send f append-chunk! "old reasoning" 'think)
    (send f append-chunk! "partial" 'content)
    (send f finalize! (make-assistant "final"))
    (check-false (string-contains? (send f full-text) "old reasoning"))
    (check-true (string-contains? (send f full-text) "final"))
    (define b (make-object chat-snip% "assistant" #f #f #t #f))
    (send b append-chunk! "partial" 'content)
    (send b abort!)
    (check-false (send b is-busy?))
    (check-true (send b is-aborted?))
    (check-equal? (send b full-text) "partial")
    (check-true (send (send b content-editor) is-locked?))
    (check-true (send (send b reason-editor) is-locked?)))

  (test-case "embedded-admin DC state"
    (define adm (make-object embedded-admin% (make-object snip%)))
    (define xb (box 99.0))
    (define yb (box 88.0))
    (check-false (send adm get-dc xb yb))
    (check-equal? (list (unbox xb) (unbox yb)) '(0.0 0.0))
    (define dc (make-object bitmap-dc% (make-object bitmap% 10 10)))
    (define inside (box #f))
    (send adm with-dc dc 20 -30 (λ () (set-box! inside (send adm get-dc xb yb))))
    (check-eq? (unbox inside) dc)
    (check-true (and (= (unbox xb) -20) (= (unbox yb) 30)))
    (check-false (send adm get-dc xb yb))
    (check-equal? (list (unbox xb) (unbox yb)) '(0.0 0.0)))

  (test-case "embedded-admin grab-caret"
    (define calls (box '()))
    (define mock-admin
      (make-object (class object%
                    (super-new)
                    (define/public (set-caret-owner snip dist)
                      (set-box! calls (cons (list snip dist) (unbox calls)))))))
    (define mock-snip
      (make-object (class snip%
                    (super-new)
                    (define/override (get-admin) mock-admin))))
    (define adm (make-object embedded-admin% mock-snip))
    (send adm grab-caret 'immediate)
    (check-equal? (unbox calls) (list (list mock-snip 'immediate))))

  (test-case "embedded-admin translates view and updates to snip coords"
    (define calls (box '()))
    (define mock-parent
      (make-object (class object%
                    (super-new)
                    (define/public (get-view x y w h [snip #f])
                      (set-box! x 30.0) (set-box! y 40.0)
                      (set-box! w 80.0) (set-box! h 60.0))
                    (define/public (needs-update snip x y w h)
                      (set-box! calls (cons (list x y w h) (unbox calls)))))))
    (define mock-snip
      (make-object (class snip%
                    (super-new)
                    (define/override (get-admin) mock-parent))))
    (define adm (make-object embedded-admin% mock-snip))
    (send adm set-origin! 10.0 20.0 100.0 50.0)
    (define x (box 0.0)) (define y (box 0.0)) (define w (box 0.0)) (define h (box 0.0))
    (send adm get-view x y w h)
    (check-equal? (list (unbox x) (unbox y) (unbox w) (unbox h)) '(20.0 20.0 80.0 30.0))
    (send adm needs-update 5.0 7.0 10.0 10.0)
    (check-equal? (unbox calls) '((15.0 27.0 10.0 10.0))))

  (test-case "collapse shows last lines, line-aligned"
    (define f (new frame% [label "collapse-test"] [width 900] [height 700]))
    (define vp (new vertical-panel% [parent f]))
    (define parent (make-object text%))
    (define canvas (new editor-canvas% [parent vp] [editor parent]
                        [style '(no-border auto-vscroll hide-hscroll)]
                        [stretchable-width #t] [stretchable-height #t]))
    (send f show #t)
    (define msg (Msg "assistant"
                     (string-join (for/list ([i (in-range 25)]) (format "line ~a" i)) "\n")
                     '() #f #f))
    (define snip (make-object chat-snip% "assistant" msg #f #f canvas))
    (send snip finalize! msg)
    (send parent insert snip 0)
    (send parent insert "\n" 1)
    (for ([i (in-range 20)]) (yield) (sleep 0.05))
    (define L (send snip layout-info))
    (check-true (hash-ref L 'c-mark?))
    (check-equal? (hash-ref L 'chn) 20)
    (check-true (< (hash-ref L 'choff) (hash-ref L 'chh)))
    (check-true (< (hash-ref L 'chv) (* 0.5 (hash-ref L 'chh))))
    (send snip toggle-content-collapse!)
    (for ([i (in-range 10)]) (yield) (sleep 0.05))
    (check-false (hash-ref (send snip layout-info) 'c-mark?))
    (send f show #f))

  (test-case "layout cache tracks append-chunk and collapse toggles"
    (define f (new frame% [label "layout-cache-test"] [width 900] [height 700]))
    (define vp (new vertical-panel% [parent f]))
    (define parent (make-object text%))
    (define canvas (new editor-canvas% [parent vp] [editor parent]
                        [style '(no-border auto-vscroll hide-hscroll)]
                        [stretchable-width #t] [stretchable-height #t]))
    (send f show #t)
    (define snip (make-object chat-snip% "assistant" (make-assistant "short") #f #f canvas))
    (send parent insert snip 0)
    (send parent insert "\n" 1)
    (for ([i (in-range 20)]) (yield) (sleep 0.05))
    (define first (send snip layout-info))
    (check-eq? (send snip layout-info) first) ; cache hit: same hash object
    (send snip size-cache-invalid)
    (define again (send snip layout-info))
    (check-false (eq? again first)) ; invalidated: recomputed
    (check-equal? again first)      ; ...with identical inputs
    (check-false (hash-ref first 'c-mark?))
    (send snip append-chunk!
          (string-join (for/list ([i (in-range 25)]) (format "line ~a" i)) "\n"))
    (for ([i (in-range 10)]) (yield) (sleep 0.05))
    (define grown (send snip layout-info))
    (check-true (hash-ref grown 'c-mark?))
    (check-true (> (hash-ref grown 'total-h) (hash-ref first 'total-h)))
    (send snip toggle-content-collapse!)
    (for ([i (in-range 10)]) (yield) (sleep 0.05))
    (check-false (hash-ref (send snip layout-info) 'c-mark?))
    (send f show #f))

  (test-case "gui-* read-only safety"
    (define ed (make-object text%))
    (send ed insert "abc")
    (send ed lock #t)
    (check-true (gui-cut ed))
    (check-true (gui-paste ed))
    (check-equal? (send ed get-text 0 (send ed last-position) #f) "abc")
    (check-true (send ed is-locked?))
    (check-true (gui-undo ed))
    (check-equal? (send ed get-text 0 (send ed last-position) #f) "abc")
    (check-true (gui-select-all ed))
    (check-true (gui-copy ed)))
  (test-case "tool calls survive plain text, get-text, and copy"
    (define msg
      (Msg "assistant" "hello world"
           (list (ToolCall "read" "{\"file\":\"x.txt\"}" "1"))
           #f "reasoning here"))
    (define h (make-object chat-snip% "assistant" msg #f #f #f))
    (define expected "read: {\"file\":\"x.txt\"}")
    (check-true (string-contains? (send h full-text) expected))
    (check-true (string-contains? (snip-plain-text h) expected))
    (check-equal? (send h get-text 0 100 #t) (send h full-text))
    (define copied (send h copy))
    (check-true (is-a? copied chat-snip%))
    (check-true (string-contains? (send copied full-text) expected)))

  (test-case "tool snip caps tall args while collapsed, expands fully"
    (define dc (make-object bitmap-dc% (make-object bitmap% 500 500)))
    (define mock-admin
      (make-object
       (class snip-admin%
         (super-new)
         (define ed (make-object text%))
         (define/override (get-editor) ed)
         (define/override (get-view [x #f] [y #f] [w #f] [h #f] [snip #f])
           (when (box? x) (set-box! x 0.0))
           (when (box? y) (set-box! y 0.0))
           (when (box? w) (set-box! w 500.0))
           (when (box? h) (set-box! h 500.0))
           (void))
         (define/override (get-view-size [w #f] [h #f])
           (when (box? w) (set-box! w 500.0))
           (when (box? h) (set-box! h 500.0))
           (void))
         (define/override (get-dc [x #f] [y #f])
           (when (box? x) (set-box! x 0.0))
           (when (box? y) (set-box! y 0.0))
           dc))))
    (define t (make-object tool-snip% "read" (make-string 3000 #\x)))
    (send t set-admin mock-admin)
    (define (extent-h)
      (define wb (box 0.0))
      (define hb (box 0.0))
      (send t get-extent dc #f #f wb hb #f #f #f #f)
      (unbox hb))
    (check-true (send t is-collapsed?)) ; collapsed by default
    (define h-collapsed (extent-h))
    (send t set-collapsed! #f)
    (define h-expanded (extent-h))
    (check-true (> h-expanded (* 3 h-collapsed))))

  (test-case "chat bubbles collapse tool cards with their content"
    (define f (new frame% [label "tool-collapse-test"] [width 900] [height 700]))
    (define vp (new vertical-panel% [parent f]))
    (define parent (make-object text%))
    (define canvas (new editor-canvas% [parent vp] [editor parent]
                        [style '(no-border auto-vscroll hide-hscroll)]
                        [stretchable-width #t] [stretchable-height #t]))
    (send f show #t)
    (define big (string-join (for/list ([i (in-range 100)]) (format "line ~a" i)) "\n"))
    (define msg (Msg "assistant" "" (list (ToolCall "read" big "1")) #f #f))
    (define snip (make-object chat-snip% "assistant" msg #f #f canvas))
    (send parent insert snip 0)
    (send parent insert "\n" 1)
    (for ([i (in-range 20)]) (yield) (sleep 0.05))
    (define ts (send (send snip content-editor) find-snip 0 'after))
    (check-true (is-a? ts tool-snip%))
    (check-true (send ts is-collapsed?))
    ;; Tall tool content counts into scroll steps (step ~= text line).
    (check-true (> (send snip get-num-scroll-steps) 1))
    (send snip toggle-content-collapse!)
    (for ([i (in-range 10)]) (yield) (sleep 0.05))
    (check-false (send ts is-collapsed?))
    (send f show #f))

  (test-case "chat snip right click versus drag"
    (define popups (box 0))
    (define mock-canvas
      (make-object
       (class object%
         (super-new)
         (define/public (get-client-size) (values 800 600))
         (define/public (popup-menu pm x y)
           (set-box! popups (add1 (unbox popups)))))))
    (define dc (make-object bitmap-dc% (make-object bitmap% 100 100)))
    (define snip (make-object chat-snip% "assistant" #f #f #f mock-canvas))
    (define (mouse type x y [right? #f])
      (new mouse-event% [event-type type] [right-down right?] [x x] [y y]))
    (send snip on-event dc 0 0 10 10 (mouse 'right-down 10 10 #t))
    (send snip on-event dc 0 0 30 30 (mouse 'motion 30 30 #t))
    (send snip on-event dc 0 0 30 30 (mouse 'right-up 30 30))
    (check-equal? (unbox popups) 0)
    (send snip on-event dc 0 0 10 10 (mouse 'right-down 10 10 #t))
    (send snip on-event dc 0 0 10 10 (mouse 'right-up 10 10))
    (check-equal? (unbox popups) 1))

  (test-case "wide images are downscaled to 420 in content"
    (define bm (make-object bitmap% 900 300))
    (let ([dc (make-object bitmap-dc% bm)])
      (send dc set-brush (make-object brush% "blue" 'solid))
      (send dc draw-rectangle 0 0 900 300))
    (define b (open-output-bytes))
    (send bm save-file b 'png)
    (define ed (new text%))
    (load-content-into! ed (list (Image (get-output-bytes b))))
    (define isnip (send ed find-snip 0 'after))
    (check-true (is-a? isnip image-snip%))
    (check-equal? (send (send isnip get-bitmap) get-width) 420))

)

(module+ test
  (require rackunit)

  (test-case "tool-snip% draw accepts clips with bottom < left"
    (define f (new frame% [label "clip-regression"] [width 120] [height 120]))
    (define cv (new editor-canvas% [parent f]))
    (define ed (make-object text%))
    (send cv set-editor ed)
    (define ts (make-object tool-snip% "shell" "echo hi"))
    (send ed insert ts 0)
    (send ed insert "\n" 1)
    (define dc (send (send ed get-admin) get-dc))
    (check-not-exn
     (λ () (send ts draw dc 0 0 200 10 300 100 0 0 'no-caret)))
    (send f show #f)))
