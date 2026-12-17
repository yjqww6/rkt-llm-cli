#lang racket/base

(require racket/string
         racket/list
         racket/class
         racket/draw
         racket/match
         racket/gui/base
         (file "mini-tex.rkt")
         (file "snips.rkt"))

(provide markdown->text%
         render-markdown!
         show-markdown)

(define default-line-width 724)
(define base-line-spacing 8)
(define dialog-inset 24)
(define image-hpad 24)
(define quote-min-width 200)
(define hr-inset 16)
(define hr-min-width 120)

(struct blk-heading (level text))
(struct blk-para (text))
(struct blk-code (info lines))
(struct blk-math (tex))
(struct blk-list (ordered? start items))
(struct blk-quote (text))
(struct blk-hr ())
(struct blk-table (aligns rows))

(define (split-lines s)
  (map (lambda (l) (regexp-replace #rx"\r$" l "")) (string-split s "\n")))

(define tab-stop 4)

(define (expand-tabs s)
  (if (not (regexp-match? #px"\t" s))
      s
      (let* ([n (string-length s)]
             [o (open-output-string)])
        (let loop ([i 0] [col 0])
          (cond
            [(>= i n) (void)]
            [(char=? (string-ref s i) #\tab)
             (define pad (- tab-stop (modulo col tab-stop)))
             (write-string (make-string pad #\space) o)
             (loop (add1 i) (+ col pad))]
            [else
             (define j (let run ([j i])
                         (if (and (< j n) (not (char=? (string-ref s j) #\tab)))
                             (run (add1 j))
                             j)))
             (write-string s o i j)
             (loop j (+ col (- j i)))]))
        (get-output-string o))))

(define (quote-join lines)
  (let loop ([ls lines] [acc '()] [cur '()])
    (cond
      [(null? ls)
       (string-join
        (if (null? cur)
            (reverse acc)
            (reverse (cons (join-para-lines (reverse cur)) acc)))
        "\n")]
      [(string=? (string-trim (car ls)) "")
       (loop (cdr ls)
             (if (null? cur) acc (cons (join-para-lines (reverse cur)) acc))
             '())]
      [else (loop (cdr ls) acc (cons (car ls) cur))])))

(define list-marker-rx #px"^(\\s*)([-*+]|[0-9]+[.)])\\s+")

(define (list-marker-line? s)
  (regexp-match? list-marker-rx (string-trim s)))

(define (join-para-lines ls)
  (for/fold ([acc #f]) ([l (in-list ls)])
    (cond
      [(not acc) l]
      [else
       (define n (string-length acc))
       (define last-c (and (> n 0) (string-ref acc (sub1 n))))
       (cond

         [(and last-c (char=? last-c #\\))
          (string-append (substring acc 0 (sub1 n)) "\n" l)]

         [(and (> n 1) (char=? last-c #\space)
               (char=? (string-ref acc (- n 2)) #\space))
          (string-append (regexp-replace #px"\\s+$" acc "") "\n" l)]
         [(or (list-marker-line? acc) (list-marker-line? l))
          (string-append (regexp-replace #px"\\s+$" acc "") "\n" l)]
         [else (soft-join (regexp-replace #px"\\s+$" acc "") l)])])))

(define (soft-join a b)
  (cond [(or (string=? a "") (string=? b "")) (string-append a b)]
        [else
         (define ca (string-ref a (- (string-length a) 1)))
         (define cb (string-ref b 0))
         (define (ascii-print? c)
           (and (< (char->integer c) 127) (char>? c #\space)))
         (if (or (ascii-print? ca) (ascii-print? cb))
             (string-append a " " b)
             (string-append a b))]))

(define (md-space? c)
  (or (char=? c #\space) (char=? c #\tab)))

(define (match-heading line)
  (define n (string-length line))
  (define i
    (let loop ([i 0] [sp 0])
      (cond [(and (< i n) (md-space? (string-ref line i)) (< sp 3))
             (loop (add1 i) (add1 sp))]
            [else i])))
  (and (< i n) (char=? (string-ref line i) #\#)
       (let ([j (let h ([j i])
                  (if (and (< j n) (char=? (string-ref line j) #\#)) (h (add1 j)) j))])
         (and (< j n) (md-space? (string-ref line j))
              (let ([k (let sp2 ([k j])
                         (if (and (< k n) (md-space? (string-ref line k)))
                             (sp2 (add1 k)) k))])
                (and (< k n)
                     (cons (substring line i j)
                           (string-trim (substring line k)))))))))

(define (hr-line? line)
  (define s (string-trim line))
  (define n (string-length s))
  (and (>= n 3)
       (let ([c (string-ref s 0)])
         (and (or (char=? c #\-) (char=? c #\*) (char=? c #\_))
              (let loop ([i 1] [marks 1])
                (cond
                  [(>= i n) (>= marks 3)]
                  [(char=? (string-ref s i) c) (loop (add1 i) (add1 marks))]
                  [(md-space? (string-ref s i))
                   (let skip ([k i])
                     (cond [(>= k n) #f]
                           [(char=? (string-ref s k) c) (loop k marks)]
                           [(md-space? (string-ref s k)) (skip (add1 k))]
                           [else #f]))]
                  [else #f]))))))

(define (table-start? lines)
  (and (pair? lines)
       (pair? (cdr lines))
       (table-line? (car lines))
       (table-sep-line? (cadr lines))))

(define (block-start? line)
  (if (or (and (match-heading line)
               (<= (string-length (car (match-heading line))) 6))
          (regexp-match #px"^\\s*```" line)
          (regexp-match #px"^\\s*\\$\\$" line)
          (regexp-match #px"^\\s*>" line)
          (regexp-match #px"^\\s*([-*+]|[0-9]+[.)])\\s+" line)
          (hr-line? line)
          (string=? (string-trim line) ""))
      #t
      #f))

(define (find-closing-dollars lines)
  (let loop ([ls lines])
    (cond [(null? ls) #f]
          [(regexp-match? #px"\\$\\$\\s*$" (car ls)) #t]
          [(string=? (string-trim (car ls)) "") #f]
          [else (loop (cdr ls))])))

(define (parse-markdown-blocks s0)
  (define raw (split-lines s0))
  (define lines (map expand-tabs raw))
  (define (raw-suffix lines raw rest)
    (list-tail raw (- (length lines) (length rest))))
  (let loop ([lines lines] [raw raw] [acc '()])
    (cond [(null? lines) (reverse acc)]

          [(string=? (string-trim (car lines)) "")
           (loop (cdr lines) (cdr raw) acc)]

          [(table-start? lines)
           (let-values ([(body rest) (take-table-body (cddr lines))])
             (loop rest
                   (raw-suffix lines raw rest)
                   (cons (blk-table (map table-align (split-table-row (cadr lines)))
                                    (cons (split-table-row (car lines)) body))
                         acc)))]

          [(regexp-match #px"^\\s*```\\s*([A-Za-z0-9+]*)\\s*$" (car lines))
           => (lambda (m)
               (let-values ([(code rest) (take-until-fence (cdr raw) (cdr lines))])
                 (loop (list-tail lines (- (length raw) (length rest)))
                       rest
                       (cons (blk-code (list-ref m 1) code) acc))))]

          [(regexp-match #px"^\\s*\\$\\$\\s*(.*)$" (car lines))
           => (lambda (m)
               (define first (list-ref m 1))
               (cond
                 [(regexp-match? #px".*\\$\\$\\s*$" first)
                  (loop (cdr lines) (cdr raw)
                        (cons (blk-math
                               (regexp-replace #px"\\$\\$\\s*$"
                                               (regexp-replace #px"^\\s*" first "")
                                               ""))
                              acc))]
                 [(find-closing-dollars (cdr lines))
                  => (lambda (_)
                       (let-values ([(tex rest) (take-until-dollars (cdr lines) (list first))])
                         (loop rest
                               (raw-suffix lines raw rest)
                               (cons (blk-math (string-join tex "\n")) acc))))]
                 [else
                  (let-values ([(para rest) (take-paragraph (cdr lines))])
                    (loop rest
                          (raw-suffix lines raw rest)
                          (cons (blk-para (join-para-lines (cons (car lines) para))) acc)))]))]

          [(match-heading (car lines))
           => (lambda (hv)
                (define hashes (car hv))
                (if (<= (string-length hashes) 6)
                    (loop (cdr lines) (cdr raw)
                          (cons (blk-heading (string-length hashes) (cdr hv))
                                acc))
                    (let-values ([(para rest) (take-paragraph (cdr lines))])
                      (loop rest
                            (raw-suffix lines raw rest)
                            (cons (blk-para (join-para-lines (cons (car lines) para))) acc)))))]

          [(hr-line? (car lines))
           (loop (cdr lines) (cdr raw) (cons (blk-hr) acc))]

          [(regexp-match #px"^\\s*>\\s?(.*)$" (car lines))
           => (lambda (m)
               (let-values ([(qs rest) (take-while-prefix (cdr lines) #px"^\\s*>\\s?")])
                 (loop rest
                       (raw-suffix lines raw rest)
                       (cons (blk-quote (quote-join (cons (list-ref m 1) qs)))
                             acc))))]

          [(regexp-match #px"^(\\s*)([0-9]+)[.)]\\s+(.*)$" (car lines))
           => (lambda (m)
                (let-values ([(items rest)
                              (collect-list-items (cdr lines)
                                                   (cons (indent-width (list-ref m 1))
                                                         (list-ref m 3))
                                                   #t)])
                  (loop rest
                        (raw-suffix lines raw rest)
                        (cons (blk-list #t (string->number (list-ref m 2)) items) acc))))]

          [(regexp-match #px"^(\\s*)([-*+])\\s+(.*)$" (car lines))
           => (lambda (m)
                (let-values ([(items rest)
                              (collect-list-items (cdr lines)
                                                   (cons (indent-width (list-ref m 1))
                                                         (list-ref m 3))
                                                   #f)])
                  (loop rest
                        (raw-suffix lines raw rest)
                        (cons (blk-list #f 1 items) acc))))]

          [else
           (let-values ([(para rest) (take-paragraph (cdr lines))])
             (loop rest
                   (raw-suffix lines raw rest)
                   (cons (blk-para (join-para-lines (cons (car lines) para))) acc)))])))

(define (table-line? line)
  (and (> (string-length (string-trim line)) 0)
       (regexp-match? #rx"\\|" line)))

(define (split-table-row line)
  (define s0 (string-trim line))
  (define s1 (if (and (> (string-length s0) 0)
                      (char=? (string-ref s0 0) #\|))
                 (substring s0 1) s0))
  (define-values [cells sep-ended?] (row-cells s1))
  (map string-trim (if (and sep-ended? (pair? cells))
                       (drop-right cells 1)
                       cells)))

(define (row-cells s)
  (define n (string-length s))
  (let loop ([i 0] [chars '()] [rev-cells '()] [sep-ended? #f])
    (if (>= i n)
        (values (reverse (cons (list->string (reverse chars)) rev-cells)) sep-ended?)
        (let ([c (string-ref s i)])
          (cond
            [(and (char=? c #\\) (< (add1 i) n))
             (define d (string-ref s (add1 i)))
             (loop (+ i 2)
                   (if (char=? d #\|) (cons d chars) (cons d (cons c chars)))
                   rev-cells #f)]
            [(char=? c #\$)
             (define span (scan-math s i))
             (if (and span (= (car span) i))
                 (let* ([end (add1 (cdr span))]
                        [math (reverse (string->list (substring s i end)))])
                   (loop end (append math chars) rev-cells #f))
                 (loop (add1 i) (cons c chars) rev-cells #f))]
            [(char=? c #\|)
             (loop (add1 i) '() (cons (list->string (reverse chars)) rev-cells) #t)]
            [else (loop (add1 i) (cons c chars) rev-cells #f)])))))

(define (table-sep-cell? s)
  (and (not (equal? s ""))
       (for/and ([c (in-string s)])
         (or (char=? c #\-) (char=? c #\:)))
       (for/or ([c (in-string s)]) (char=? c #\-))))

(define (table-align s)
  (define n (string-length s))
  (define lc (and (> n 0) (char=? (string-ref s 0) #\:)))
  (define rc (and (> n 0) (char=? (string-ref s (- n 1)) #\:)))
  (cond [(and lc rc) 'c]
        [rc 'r]
        [else 'l]))

(define (table-sep-line? line)
  (and (table-line? line)
       (for/and ([c (in-list (split-table-row line))])
         (table-sep-cell? c))))

(define (take-table-body lines)
  (let loop ([lines lines] [acc '()])
    (cond [(and (pair? lines) (table-line? (car lines)))
           (loop (cdr lines) (cons (split-table-row (car lines)) acc))]
          [else (values (reverse acc) lines)])))

(define (take-until-fence lines [norm lines])
  (let loop ([lines lines] [norm norm] [acc '()])
    (cond [(or (null? norm) (null? lines)) (values (reverse acc) '())]
          [(regexp-match #px"^\\s*```" (car norm)) (values (reverse acc) (cdr lines))]
          [else (loop (cdr lines) (cdr norm) (cons (car lines) acc))])))

(define (take-until-dollars lines [acc '()])
  (let loop ([lines lines] [acc acc])
    (cond [(null? lines) (values (reverse acc) '())]
          [(regexp-match #px"\\$\\$\\s*$" (car lines))
           (values (reverse (cons (regexp-replace #px"\\$\\$\\s*$" (car lines) "") acc))
                   (cdr lines))]
          [else (loop (cdr lines) (cons (car lines) acc))])))

(define (take-while-prefix lines rx)
  (let loop ([lines lines] [acc '()])
    (cond [(null? lines) (values (reverse acc) '())]
          [(regexp-match rx (car lines))
           (loop (cdr lines)
                 (cons (regexp-replace rx (car lines) "") acc))]
          [else (values (reverse acc) lines)])))


(define (indent-width s)
  (string-length s))

(define list-item-rx #px"^(\\s*)([0-9]+[.)]|[-*+])\\s+(.*)$")
(define (ordered-marker? mk) (regexp-match? #rx"^[0-9]" mk))
(define (collect-list-items lines first ord?)
  (let parse ([lines lines] [items (list (cdr first))] [base (car first)] [ord? ord?])
    (cond
      [(null? lines) (values (reverse items) '())]
      [(regexp-match list-item-rx (car lines))
       => (lambda (m)
            (define ind (indent-width (list-ref m 1)))
            (define mk (list-ref m 2))
            (define txt (list-ref m 3))
            (define mk-ord? (ordered-marker? mk))
            (cond

              [(> ind base)

               (let-values ([(sub rest) (parse (cdr lines) (list txt) ind mk-ord?)])
                 (define sub-ord? (ordered-marker? mk))
                 (define sub-start
                   (cond
                     [sub-ord?
                      (define nm (regexp-match #rx"^[0-9]+" mk))
                      (if nm
                          (string->number (car nm))
                          1)]
                     [else 1]))
                 (parse rest (cons (blk-list sub-ord? sub-start sub) items) base ord?))]

              [(and (= ind base) (eq? mk-ord? ord?))
               (parse (cdr lines) (cons txt items) base ord?)]

              [else (values (reverse items) lines)]))]

      [(and (pair? items)
            (string? (car items))
            (not (block-start? (car lines)))
            (not (table-start? lines)))
       (parse (cdr lines)
              (cons (soft-join (car items) (string-trim (car lines)))
                    (cdr items))
              base ord?)]
      [else (values (reverse items) lines)])))

(define (take-paragraph lines)
  (let loop ([lines lines] [acc '()])
    (cond [(null? lines) (values (reverse acc) '())]
          [(block-start? (car lines)) (values (reverse acc) lines)]
          [(table-start? lines) (values (reverse acc) lines)]
          [else (loop (cdr lines) (cons (car lines) acc))])))

(struct seg-text (s bold? italic? code? strike?))
(define (seg-plain? seg) (and (seg-text? seg) (not (seg-text-bold? seg)) (not (seg-text-italic? seg)) (not (seg-text-code? seg)) (not (seg-text-strike? seg))))
(struct seg-link (text url parts))
(struct seg-image (alt url))
(struct seg-math (tex))

(define specials (make-hash (list (cons #\* 0) (cons #\_ 0) (cons #\` 0)
                                  (cons #\$ 0) (cons #\[ 0) (cons #\! 0)
                                  (cons #\\ 0) (cons #\< 0) (cons #\~ 0))))

(define (parse-inline-segments s)
  (let loop ([s s] [acc '()])
    (cond [(string=? s "") (reverse acc)]
          [else
           (define-values (plain rest) (take-plain s))
          (cond [(and (pair? acc) (seg-plain? (car acc)) (not (string=? plain "")))

                  (loop rest (cons (seg-text (string-append (seg-text-s (car acc)) plain)
                                             (seg-text-bold? (car acc))
                                             (seg-text-italic? (car acc))
                                             (seg-text-code? (car acc))
                                             (seg-text-strike? (car acc)))
                                   (cdr acc)))]
                 [(not (string=? plain ""))
                  (loop rest (cons (seg-text plain #f #f #f #f) acc))]
                 [else
                  (match (try-inline s)
                    [(list 'rest _)
                     #:when (string=? s "")
                     (reverse (cons (seg-text "" #f #f #f #f) acc))]
                    [(list 'rest _)
                     (loop (substring s 1) (merge-plain-seg acc (substring s 0 1)))]
                    [(list segs rest)
                     (loop rest (append (reverse segs) acc))])])])))

(define (merge-plain-seg acc t)
  (if (and (pair? acc) (seg-plain? (car acc)))
      (cons (seg-text (string-append (seg-text-s (car acc)) t) #f #f #f #f) (cdr acc))
      (cons (seg-text t #f #f #f #f) acc)))

(define (mark-inline-segs segs bold? italic? strike?)
  (for/list ([seg (in-list segs)])
    (match seg
      [(seg-text s b i c k)
       (seg-text s (or b bold?) (or i italic?) c (or k strike?))]
      [else seg])))

(define (take-plain s)
  (define i
    (let loop ([i 0])
      (cond
        [(>= i (string-length s)) i]
        [(hash-ref specials (string-ref s i) #f) i]
        [else (loop (add1 i))])))
  (values (substring s 0 i) (substring s i)))

(define (find-code-fence s start len)
  (define n (string-length s))
  (let loop ([i start])
    (cond [(>= i n) #f]
          [(char=? (string-ref s i) #\`)
           (define j (let run ([k i])
                       (cond [(>= k n) k]
                             [(char=? (string-ref s k) #\`) (run (add1 k))]
                             [else k])))
           (if (= (- j i) len)
               (cons j (substring s j))
               (loop j))]
          [else (loop (add1 i))])))

(define (scan-until-close s start open close)
  (define n (string-length s))
  (let loop ([i (add1 start)] [depth 1])
    (cond
      [(>= i n) #f]
      [(char=? (string-ref s i) #\\) (and (< (add1 i) n) (loop (+ i 2) depth))]
      [(char=? (string-ref s i) open) (loop (add1 i) (add1 depth))]
      [(char=? (string-ref s i) close) (if (= depth 1) i (loop (add1 i) (sub1 depth)))]
      [else (loop (add1 i) depth)])))

(define (first-space-index s)
  (let loop ([i 0])
    (cond [(>= i (string-length s)) #f]
          [(char-whitespace? (string-ref s i)) i]
          [else (loop (add1 i))])))

(define (title-ok? s)
  (define n (string-length s))
  (and (> n 1)
       (let ([a (string-ref s 0)])
         (and (or (char=? a #\") (char=? a #\') (char=? a #\)))
              (char=? (string-ref s (sub1 n)) a)))))

(define (url-only raw)
  (define t (string-trim raw))
  (define i (first-space-index t))
  (cond [(not i) t]
        [else (define tail (string-trim (substring t (add1 i))))
              (if (title-ok? tail) (substring t 0 i) #f)]))

(define (link-target s i)
  (define close (scan-until-close s i #\( #\)))
  (and close
       (> close (add1 i))
       (let ([u (url-only (substring s (add1 i) close))])
         (and u (cons u (add1 close))))))

(define (try-link s image?)
  (define lb (if image? 1 0))
  (define text-start (if image? 2 1))
  (and (>= (string-length s) (add1 text-start))
       (let ([rb (scan-until-close s lb #\[ #\])])
         (and rb
              (>= rb text-start)
              (let ([tgt (link-target s (add1 rb))])
                (and tgt
                     (> (string-length (car tgt)) 0)
                     (list (list (let ([body (substring s text-start rb)])
                                   (if image?
                                       (seg-image body (car tgt))
                                       (seg-link body (car tgt) (if (link-text-markup? body)
                                                                    (parse-inline-segments body)
                                                                    (list (seg-text body #f #f #f #f)))))))
                           (substring s (cdr tgt)))))))))

(define (link-text-markup? s)
  (let loop ([i 0])
    (cond [(>= i (string-length s)) #f]
          [(hash-ref specials (string-ref s i) #f) #t]
          [else (loop (add1 i))])))

(define (try-inline s)
  (define (rest-after m) (substring s (string-length (car m))))
  (cond

    [(regexp-match #px"^(`+)" s)
     => (lambda (m)
          (define fence-len (string-length (car m)))
          (define close-end (find-code-fence s fence-len fence-len))
          (if close-end
              (list (list (seg-text (substring s fence-len (- (car close-end) fence-len))
                                #f #f #t #f))
                    (cdr close-end))
              (list 'rest s)))]

    [(regexp-match #px"^\\$\\$([^$]+?)\\$\\$" s)
     => (lambda (m)
          (define tail (rest-after m))
          (define tex (string-trim (cadr m)))
          (if (and (> (string-length tex) 0) (not (digit-start? tail)))
              (list (list (seg-math tex)) tail)
              (list 'rest s)))]

    [(regexp-match #px"^\\$([^$]+?)\\$" s)
     => (lambda (m)
          (define tail (rest-after m))
          (define tex (cadr m))
          (if (and (math-content-ok? tex) (not (digit-start? tail)))
              (list (list (seg-math tex)) tail)
              (list 'rest s)))]

    [(and (>= (string-length s) 2)
          (char=? (string-ref s 0) #\!)
          (char=? (string-ref s 1) #\[)
          (try-link s #t))
     => (lambda (r) r)]

    [(and (char=? (string-ref s 0) #\[) (try-link s #f))
     => (lambda (r) r)]

    [(regexp-match #px"^<((?:https?|ftp)://[^>\\s]+)>" s)
     => (lambda (m) (list (list (seg-link (cadr m) (cadr m) (list (seg-text (cadr m) #f #f #f #f)))) (rest-after m)))]

    [(regexp-match #px"^\\*\\*\\s*(.+?)\\s*\\*\\*(?!\\*)" s)
     => (lambda (m) (list (mark-inline-segs (parse-inline-segments (cadr m)) #t #f #f)
                          (rest-after m)))]

    [(regexp-match #px"^__\\s*(.+?)\\s*__(?![_a-zA-Z0-9])" s)
     => (lambda (m) (list (mark-inline-segs (parse-inline-segments (cadr m)) #t #f #f)
                          (rest-after m)))]

    [(regexp-match #px"^(?:\\*|_)([^*_]+?)(?:\\*|_)(?![*a-zA-Z0-9])" s)
     => (lambda (m) (list (mark-inline-segs (parse-inline-segments (cadr m)) #f #t #f)
                          (rest-after m)))]

    [(regexp-match #px"^~~(.+?)~~" s)
     => (lambda (m) (list (mark-inline-segs (parse-inline-segments (cadr m)) #f #f #t)
                          (rest-after m)))]

    [(regexp-match #px"^\\\\(.)" s)
     => (lambda (m)
          (define c (string-ref (cadr m) 0))
          (if (or (char-alphabetic? c) (char-numeric? c) (char-whitespace? c))
              (list 'rest s)
              (list (list (seg-text (string c) #f #f #f #f)) (rest-after m))))]
    [else (list 'rest s)]))

(define (md-cell-style-kind bold? italic? code? strike?)
  (cond [code? 'code]
        [strike? 'strike]
        [(and bold? italic?) 'bi]
        [bold? 'bold]
        [italic? 'italic]
        [else 'text]))

(define (md-cell-parts s fsize)
  (let loop ([segs (parse-inline-segments s)] [acc '()])
    (cond
      [(null? segs) (reverse acc)]
      [else
       (match (car segs)
         [(seg-text txt b i c k)
          (loop (cdr segs)
                (if (string=? txt "")
                    acc
                    (cons (cons (md-cell-style-kind b i c k) txt) acc)))]
         [(seg-math tex)
          (loop (cdr segs) (cons (cons 'math (math-tbox tex fsize)) acc))]
         [(seg-link body url parts)
          (for/fold ([acc acc]) ([p (in-list (md-link-parts parts fsize))])
            (cons p acc))]
         [(seg-image alt url)
          (loop (cdr segs) (cons (cons 'link (format "[图: ~a]" alt)) acc))]
         [_ (loop (cdr segs) acc)])])))

(define (md-link-parts segs fsize)
  (let loop ([segs segs] [acc '()])
    (cond
      [(null? segs) (reverse acc)]
      [else
       (match (car segs)
         [(seg-text txt b i c k)
          (loop (cdr segs)
                (if (string=? txt "")
                    acc
                    (cons (cons (if (and (not b) (not i) (not c) (not k))
                                    'link
                                    (md-cell-style-kind b i c k))
                                txt)
                          acc)))]
         [(seg-math tex)
          (loop (cdr segs) (cons (cons 'math (math-tbox tex fsize)) acc))]
         [_ (loop (cdr segs) acc)])])))

(define body-size 16)
(define code-size 15)
(define math-size 19)
(define heading-sizes '#(0 32 27 23 20 17 16))

(define link-color (make-object color% 65 105 225))
(define code-bg (make-object color% 240 240 240))
(define quote-color (make-object color% 105 105 105))
(define hr-color (make-object color% 128 128 128))

(define (make-delta [size body-size] [family 'default]
                    [bold? #f] [italic? #f]
                    [fg #f] [bg #f])
  (define-values (fg* bg*)
    (if mac-inline-styles?
        (values (or fg (make-object color% 0 0 0))
                (or bg (make-object color% 255 255 255)))
        (values fg bg)))
  (make-style-delta size
                    #:family family
                    #:face (and (eq? family 'default) body-face)
                    #:bold (and bold? 'bold)
                    #:italic (and italic? 'italic)
                    #:fg fg*
                    #:bg bg*
                    #:absolute mac-inline-styles?))

(define hr-fill-chars 60)

(define (body-space-width size)
  (define f (make-object font% size #f 'roman 'normal 'normal))
  (define-values (w l d a) (text-extent " " f))
  (max 1 w))

(define mac-inline-styles?
  (eq? (system-type 'os) 'macosx))

(define body-face
  (case (system-type 'os)
    [(macosx) "Hiragino Sans GB"]
    [(windows) "Microsoft YaHei"]
    [else #f]))

(define (tex-ok? tex size)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (tex-layout tex size)
    #t))

(define (quote-seg->string seg)
  (match seg
    [(list 'text s _ _ _ _) s]
    [(list 'link subs _) (apply string-append (map quote-seg->string subs))]
    [(list 'image a _) (format "[Image: ~a]" a)]
    [(list 'math tex) (string-append "$" tex "$")]
    [else ""]))

(define (parts->quote-segs parts)
  (apply append
         (for/list ([seg (in-list parts)])
           (match seg
             [(seg-text s b i c k) (list (list 'text s b i c k))]
             [(seg-math tex) (if (tex-ok? tex 19)
                                 (list (list 'math tex))
                                 (list (list 'text (string-append "$" tex "$") #f #f #f #f)))]
             [(seg-link t _ ps) (list (list 'text t #f #f #f #f))]
             [(seg-image a _) (list (list 'text (format "[Image: ~a]" a) #f #f #f #f))]
             [else '()]))))

(define (apply-style-ops! t ops)
  (for ([o (in-list (reverse (unbox ops)))])
    (send t change-style (car o) (cadr o) (caddr o))))

(define (emit-styled t s delta ops)
  (define start (send t last-position))
  (send t insert s)
  (define end (send t last-position))
  (when (> end start)
    (set-box! ops (cons (list delta start end) (unbox ops)))
    (when mac-inline-styles?
      (send t change-style delta start end)))
  (cons start end))

(define (insert-bitmap-snip t bm)
  (send t insert (make-object image-snip% bm)))

(define (render-markdown! t md-string
                          #:math-size [msize math-size]
                          #:body-size [bsize body-size]
                          #:on-image [on-image #f]
                          #:links-out [links-out #f]
                          #:line-width [line-width #f]
                          #:on-link [on-link copy-url!])
  (define mono 'modern)
  (send t begin-edit-sequence)
  (send t lock #f)
  (send t set-wordbreak-map (make-object cjk-wordbreak-map%))
  (send t set-line-spacing base-line-spacing)
  (send t erase)
  (define links
    (if links-out
        (box '())
        (box '())))
  (define ops (box '()))
  (define body-d (make-delta bsize 'default))
  (define blocks
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (map blk-para
                            (let loop ([ls (split-lines md-string)] [acc '()])
                              (cond [(null? ls) (reverse acc)]
                                    [(string=? (string-trim (car ls)) "") (loop (cdr ls) acc)]
                                    [else (loop (cdr ls) (cons (car ls) acc))]))))])
      (parse-markdown-blocks md-string)))
  (for ([blk (in-list blocks)])
    (match blk
      [(blk-heading level txt)
       (when (> (send t last-position) 0)
         (send t insert "\n"))
       (define sz (vector-ref heading-sizes (min level 6)))
       (emit-styled t txt (make-delta sz 'default #t #f) ops)
       (send t insert "\n")]
      [(blk-para txt)
       (render-inline t txt bsize msize mono links on-image ops)
       (send t insert "\n")]
      [(blk-code info lines)
       (when (pair? lines)
         (with-handlers ([exn:fail? (lambda (e)
                                      (emit-styled t
                                                   (string-join lines "\n")
                                                   (make-delta code-size mono #f #f #f code-bg)
                                                   ops))])

           (send t insert (make-code-snip (string-join lines "\n") code-size))))
       (send t insert "\n")]
      [(blk-math tex)
       (when (> (send t last-position) 0)
         (send t insert "\n"))
       (with-handlers ([exn:fail? (lambda (e)
                                    (emit-styled t (string-append "$$" tex "$$") body-d ops))])
         (define snip (make-object math-snip% tex msize))
         (when line-width

           (define fw (tbox-w (math-tbox tex msize)))
           (define sw (body-space-width bsize))
           (define pad-px (max 0 (/ (- line-width image-hpad fw) 2)))
           (emit-styled t (make-string (max 0 (inexact->exact (round (/ pad-px sw)))) #\space) body-d ops))
         (send t insert snip)
         (send t insert "\n\n"))]
      [(blk-list ordered? start items)

       (let emit ([its items]
                  [st start]
                  [depth 0]
                  [ord? ordered?])
         (let loop ([its its]
                    [i st])
           (cond
             [(null? its) (void)]
             [(blk-list? (car its))
              (emit (blk-list-items (car its))
                    (blk-list-start (car its))
                    (add1 depth)
                    (blk-list-ordered? (car its)))
              (loop (cdr its) i)]
             [else
              (define item (car its))
              (when (> depth 0)
                (emit-styled t (make-string (* 4 depth) #\space) body-d ops))

              (emit-styled t
                           (if ord?
                               (format "~a. " i)
                               (list-ref '("• " "○ " "▪ " "‣ ") (modulo depth 4)))
                           body-d
                           ops)

              (define m (regexp-match #px"^\\[([ xX])\\]\\s+(.*)$" item))
              (cond
                [m
                 (emit-styled t
                              (if (string=? (list-ref m 1) " ") "☐" "☑")
                              (make-delta (+ bsize 2) 'default)
                              ops)
                 (emit-styled t " " body-d ops)
                 (render-inline t (list-ref m 2) bsize msize mono links on-image ops)]
                [else (render-inline t item bsize msize mono links on-image ops)])
              (send t insert "\n")
              (loop (cdr its) (add1 i))])))]
      [(blk-quote txt)
       (define paras
         (for/list ([para (in-list (split-lines txt))])
           (for/list ([seg (in-list (parse-inline-segments para))])
             (match seg
               [(seg-text s b i c k) (list 'text s b i c k)]
               [(seg-link t u parts) (list 'link (parts->quote-segs parts) u)]
               [(seg-image a u) (list 'image a u)]
               [(seg-math tex)
                (if (tex-ok? tex msize)
                    (list 'math tex)
                    (list 'text (string-append "$" tex "$") #f #f #f #f))]))))
       (unless (null? paras)
         (with-handlers ([exn:fail?
                         (lambda (e)
                           (for ([para (in-list paras)])
                             (for ([seg (in-list para)])
                               (emit-styled t (quote-seg->string seg) body-d ops))
                             (send t insert "\n"))
                           (void))])
           (send t insert (make-quote-snip paras bsize msize
                                           (max quote-min-width (or line-width default-line-width))
                                           on-link)))
         (send t insert "\n"))]
      [(blk-table aligns rows)
       (with-handlers ([exn:fail? (lambda (e)
                                    (for ([r (in-list rows)])
                                      (emit-styled t (string-join r " | ") body-d ops)
                                      (send t insert "\n")))])
         (send t insert (make-object table-snip% rows aligns bsize md-cell-parts))
         (send t insert "\n"))]
      [(blk-hr)
       (if line-width
           (send t insert (make-object hr-snip% (max hr-min-width (- line-width hr-inset)) hr-color bsize))
           (emit-styled t (make-string hr-fill-chars #\u2500) (make-delta bsize 'default #f #f hr-color) ops))
       (send t insert "\n")]))

  (send t end-edit-sequence)
  (unless mac-inline-styles?
    (apply-style-ops! t ops))
  (when links-out
    (set-box! links-out (unbox links)))
  t)

(define (render-inline t txt bsize msize mono links on-image ops)
  (render-segs t (parse-inline-segments txt) bsize msize mono links on-image ops #f))

(define (render-segs t segs bsize msize mono links on-image ops fg)
  (define base-d (make-delta bsize 'default #f #f fg))
  (define code-d (make-delta code-size mono #f #f fg code-bg))
  (define strike-fg (or fg (make-object color% 0 0 0)))
  (for ([seg (in-list segs)])
    (match seg
      [(seg-text s bold? italic? code? strike?)
       (cond [strike?

              (send t insert
                    (make-object strike-snip% s bsize bold? italic?
                            strike-fg
                            body-face))]
             [code? (emit-styled t s code-d ops)]
             [else (emit-styled t s (make-delta bsize 'default bold? italic? fg) ops)])]
      [(seg-link text url parts)
       (define start (send t last-position))
       (render-segs t parts bsize msize mono links on-image ops link-color)
       (define end (send t last-position))
       (when (> end start)
         (set-box! links
                   (cons (cons start (cons end url)) (unbox links))))]
      [(seg-image alt url)
       (define bm
         (and on-image
              (with-handlers ([exn:fail? (lambda (e) #f)])
                (on-image url))))
       (if bm
           (insert-bitmap-snip t (scale-bitmap bm 480))
           (emit-styled t (format "[Image: ~a]" alt)
                        (make-delta bsize 'default #f #f (or fg quote-color))
                        ops))]
      [(seg-math tex)
       (with-handlers ([exn:fail? (lambda (e)
                                    (emit-styled t (string-append "$" tex "$") base-d ops))])
         (send t insert
               (if fg
                   (parameterize ([current-tex-color fg]) (make-object math-snip% tex msize))
                   (make-object math-snip% tex msize))))])))

(define (scale-bitmap bm max-w)
  (define w (send bm get-width))
  (define h (send bm get-height))
  (cond
    [(<= w max-w) bm]
    [else
     (define r (/ max-w w))
     (define nb
       (make-bitmap (max 1 (inexact->exact (round (* w r))))
                    (max 1 (inexact->exact (round (* h r))))
                    #t))
     (define dc (make-object bitmap-dc% nb))
     (send dc set-smoothing 'smoothed)
     (send dc set-scale r r)
     (send dc draw-bitmap bm 0 0)
     nb]))

(define (copy-url! url)
  (with-handlers ([exn:fail? (lambda (e) (void))])
    (send the-clipboard set-clipboard-string url (current-milliseconds))))

(define (markdown->text% md-string
                         #:math-size [msize math-size]
                         #:body-size [bsize body-size]
                         #:editable? [editable? #f]
                         #:on-link [on-link copy-url!]
                         #:line-width [line-width #f]
                         #:on-image [on-image #f])
  (define t (make-object text%))
  (define links (box '()))
  (render-markdown! t md-string #:math-size msize #:body-size bsize
                    #:links-out links #:line-width line-width
                    #:on-image on-image
                    #:on-link on-link)

  (wire-link-clickbacks! t links on-link)
  (unless editable?
    (send t lock #t))
  (send t auto-wrap #t)
  t)

(define (wire-link-clickbacks! t links on-link)
  (when on-link
    (for ([l (in-list (unbox links))])
      (define s (car l))
      (define e (car (cdr l)))
      (define u (cdr (cdr l)))
      (when (< s e)
        (send t set-clickback s e (lambda _ (on-link u)))))))

(define markdown-dialog-width 780)
(define markdown-dialog-height 640)

(define (show-markdown str
                     #:on-link [on-link copy-url!]
                     #:on-image [on-image #f])
  (define dlg (make-object dialog% "Markdown"
                           #f markdown-dialog-width markdown-dialog-height
                           #f #f (list 'close-button)))
  (define t (make-object text%))

  (define c (make-object editor-canvas% dlg t
                         (list 'auto-hscroll 'auto-vscroll)))
  (define links (box '()))


  (render-markdown! t str
                    #:links-out links
                    #:line-width (- markdown-dialog-width dialog-inset)
                    #:on-image on-image
                    #:on-link on-link)
  (wire-link-clickbacks! t links on-link)
  (send t auto-wrap #t)
  (send t set-position 0)
  (send t lock #t)
  (send dlg show #t)
  (void))

(module+ for-test
  (provide parse-markdown-blocks
           expand-tabs
           tab-stop
           parse-inline-segments
           match-heading
           hr-line?
           md-space?
           md-cell-parts
           block-start?
           table-line?
           table-sep-line?
           split-table-row
           (struct-out blk-heading)
           (struct-out blk-para)
           (struct-out blk-code)
           (struct-out blk-math)
           (struct-out blk-list)
           (struct-out blk-quote)
           (struct-out blk-hr)
           (struct-out blk-table)
           (struct-out seg-text)
           (struct-out seg-link)
           (struct-out seg-image)
           (struct-out seg-math)))
