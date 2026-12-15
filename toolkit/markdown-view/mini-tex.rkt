#lang racket/base

(require racket/draw
         racket/match
         racket/list
         racket/string
         racket/class
         pict)

(provide tex->bitmap
         tex->pict
         tex-layout
         measure-dc
         text-extent
         clear-tex-cache!
         tex-cache-size
         current-math-face
         current-tex-color
         cache-ref
         cache-cap
         register-cache-clear!
         (struct-out tbox))

(define default-math-face
  (case (system-type 'os)
    [(macosx) "Times New Roman"]
    [(windows) "Times New Roman"]
    [else "DejaVu Serif"]))

(define current-math-face
  (make-parameter default-math-face))

(define current-tex-color
  (make-parameter "black"))

(define tex-cache (make-hash))
(define cache-cap 2048)
(define cache-clear-hooks '())
(define (register-cache-clear! thunk)
  (set! cache-clear-hooks (cons thunk cache-clear-hooks)))
(define (clear-tex-cache!)
  (hash-clear! tex-cache)
  (hash-clear! tex-layout-cache)
  (hash-clear! ink-cache)
  (hash-clear! font-cache)
  (for ([h (in-list cache-clear-hooks)])
    (h)))
(define (cache-ref h key thunk)
  (hash-ref h key
            (lambda ()
              (when (>= (hash-count h) cache-cap)
                (hash-clear! h))
              (define v (thunk))
              (hash-set! h key v)
              v)))
(define (tex-cache-size) (hash-count tex-cache))

(define current-tex-size (make-parameter 19))

(define font-cache (make-hash))

(define (get-font sz [style 'normal] [weight 'normal])
  (define key (list sz style weight (current-math-face)))
  (cache-ref font-cache key (λ () (make-object font% sz (current-math-face) 'roman style weight))))

(define measure-dc
  (let ([bm (make-bitmap 8 8)])
    (make-object bitmap-dc% bm)))

(define (text-extent s font)
  (send measure-dc get-text-extent s font))

(define ink-cache (make-hash))

(define (measure-text s font)
  (apply values
         (cond
           [(or (string=? s "")
                (for/and ([c (in-string s)])
                  (char-whitespace? c)))
            (define-values (w h d a) (send measure-dc get-text-extent s font #f 0))
            (list w (- h d) d (- h d) d)]
           [else
            (cache-ref ink-cache (list font s) (λ () (measure-ink s font)))])))

(define (measure-ink s font)
  (define-values (w la ld a1) (send measure-dc get-text-extent s font #f 0))
  (define asc-logical (- la ld))
  (define S (max 4 (inexact->exact (ceiling (send font get-point-size)))))
  (define W (max 4 (+ 8 (inexact->exact (ceiling w)))))
  (define top-pad (inexact->exact (ceiling (* 2 S))))
  (define H (+ top-pad (inexact->exact (ceiling (* 4 S)))))
  (define bm (make-bitmap W H))
  (define dc (make-object bitmap-dc% bm))
  (send dc set-background "white")
  (send dc clear)
  (send dc set-font font)
  (send dc draw-text s 4 top-pad)
  (define bytes (make-bytes (* 4 W H)))
  (send bm get-argb-pixels 0 0 W H bytes)
  (let loop ([i 0] [top #f] [bottom #f])
    (cond
      [(>= i (* W H 4))
       (define ink-top (or top top-pad))
       (define ink-bottom (or bottom top-pad))
       (list w asc-logical ld
             (max 0 (- (+ top-pad asc-logical) ink-top))
             (max 0 (- ink-bottom (+ top-pad asc-logical))))]
      [else
       (define px (quotient i 4))
       (define py (quotient px W))
       (cond [(< (min (bytes-ref bytes i)
                      (bytes-ref bytes (+ i 1))
                      (bytes-ref bytes (+ i 2))) 160)
              (loop (+ i 4) (min (or top py) py) (max (or bottom py) py))]
             [else (loop (+ i 4) top bottom)])])))

(struct t-str (s mode))
(struct t-seq (atoms))
(struct t-frac (num den))
(struct t-sqrt (body n))
(struct t-sup (base sup))
(struct t-sub (base sub))
(struct t-supsup (base sup sub))
(struct t-op (name sup sub side?))
(struct t-accent (kind body))
(struct t-space (em))

(define symbol-map
  (make-hash
   (list (cons "alpha" "α") (cons "beta" "β") (cons "gamma" "γ") (cons "delta" "δ")
         (cons "epsilon" "ε") (cons "varepsilon" "ε") (cons "zeta" "ζ") (cons "eta" "η")
         (cons "theta" "θ") (cons "vartheta" "ϑ") (cons "iota" "ι") (cons "kappa" "κ")
         (cons "lambda" "λ") (cons "mu" "μ") (cons "nu" "ν") (cons "xi" "ξ")
         (cons "pi" "π") (cons "varpi" "ϖ") (cons "rho" "ρ") (cons "varrho" "ϱ")
         (cons "sigma" "σ") (cons "varsigma" "ς") (cons "tau" "τ") (cons "upsilon" "υ")
         (cons "phi" "φ") (cons "varphi" "ϕ") (cons "chi" "χ") (cons "psi" "ψ")
         (cons "omega" "ω")
         (cons "Gamma" "Γ") (cons "Delta" "Δ") (cons "Theta" "Θ") (cons "Lambda" "Λ")
         (cons "Xi" "Ξ") (cons "Pi" "Π") (cons "Sigma" "Σ") (cons "Upsilon" "Υ")
         (cons "Phi" "Φ") (cons "Psi" "Ψ") (cons "Omega" "Ω")
         (cons "times" "×") (cons "cdot" "⋅") (cons "div" "÷") (cons "pm" "±")
         (cons "oplus" "⊕") (cons "otimes" "⊗") (cons "ominus" "⊖")
         (cons "odot" "⊙") (cons "oslash" "⊘") (cons "ast" "∗")
         (cons "bigcup" "⋃") (cons "bigvee" "⋁") (cons "bigwedge" "⋀")
         (cons "sqsubset" "⋏") (cons "sqsupset" "⋐")
         (cons "mp" "∓") (cons "leq" "≤") (cons "le" "≤") (cons "geq" "≥") (cons "ge" "≥")
         (cons "neq" "≠") (cons "ne" "≠") (cons "approx" "≈") (cons "equiv" "≡")
         (cons "sim" "∼") (cons "simeq" "≃") (cons "cong" "≅") (cons "propto" "∝")
         (cons "ll" "≪") (cons "gg" "≫") (cons "subset" "⊂") (cons "subseteq" "⊆")
         (cons "supset" "⊃") (cons "supseteq" "⊇") (cons "in" "∈") (cons "notin" "∉")
         (cons "ni" "∋") (cons "cup" "∪") (cons "cap" "∩") (cons "setminus" "∖")
         (cons "emptyset" "∅") (cons "varnothing" "∅") (cons "mid" "∣") (cons "nmid" "∤")
         (cons "perp" "⊥") (cons "parallel" "∥") (cons "angle" "∠") (cons "smile" "⌣")
         (cons "forall" "∀") (cons "exists" "∃") (cons "nexists" "∄")
         (cons "neg" "¬") (cons "lnot" "¬") (cons "land" "∧") (cons "lor" "∨")
         (cons "therefore" "∴") (cons "because" "∵") (cons "vdash" "⊢") (cons "models" "⊨")
         (cons "to" "→") (cons "rightarrow" "→") (cons "leftarrow" "←") (cons "gets" "←")
         (cons "longrightarrow" "⟶") (cons "Longrightarrow" "⟹")
         (cons "Longleftarrow" "⟵") (cons "Longleftrightarrow" "⟷")
         (cons "leftrightarrow" "↔") (cons "Rightarrow" "⇒") (cons "Leftarrow" "⇐")
         (cons "Leftrightarrow" "⇔") (cons "mapsto" "↦") (cons "uparrow" "↑")
         (cons "downarrow" "↓") (cons "implies" "⟹") (cons "iff" "⟺")
         (cons "infty" "∞") (cons "partial" "∂") (cons "nabla" "∇")
         (cons "ldots" "…") (cons "cdots" "⋯") (cons "dots" "…")
         (cons "hbar" "ℏ") (cons "ell" "ℓ") (cons "Re" "ℜ") (cons "Im" "ℑ")
         (cons "aleph" "ℵ") (cons "prime" "′") (cons "degree" "°")
         (cons "langle" "⟨") (cons "rangle" "⟩") (cons "lceil" "⌈") (cons "rceil" "⌉")
         (cons "lfloor" "⌊") (cons "rfloor" "⌋")
         (cons "vert" "|") (cons "Vert" "‖")
         (cons "star" "⋆") (cons "circ" "∘") (cons "bullet" "•") (cons "dagger" "†")
         (cons "top" "⊤") (cons "bot" "⊥") (cons "square" "□") (cons "blacksquare" "■")
         (cons "triangle" "△") (cons "diamond" "◇") (cons "surd" "√") (cons "wp" "℘")
         (cons "{" "{") (cons "}" "}")
         (cons "|" "‖") (cons "." ""))))

(define space-cmds
  (make-hash
   (list (cons "," 0.167) (cons ":" 0.222) (cons ";" 0.222)
         (cons "!" -0.167) (cons "quad" 1.0) (cons "qquad" 2.0)
         (cons " " 0.333))))

(define func-names
  '("sin" "cos" "tan" "cot" "sec" "csc" "sinh" "cosh" "tanh"
    "log" "ln" "exp" "lim" "limsup" "liminf" "max" "min" "sup" "inf"
    "det" "deg" "gcd" "lcm" "arg" "hom" "ker"))

(define bigop-map
  (make-hash
   (list (cons "sum" (cons "∑" #f)) (cons "prod" (cons "∏" #f))
         (cons "coprod" (cons "∐" #f)) (cons "bigcup" (cons "⋃" #f))
         (cons "bigcap" (cons "⋂" #f)) (cons "bigoplus" (cons "⨁" #f))
         (cons "bigotimes" (cons "⨂" #f)) (cons "bigsqcup" (cons "⨆" #f))
         (cons "bigvee" (cons "⋁" #f)) (cons "bigwedge" (cons "⋀" #f))
         (cons "bigodot" (cons "⨀" #f)) (cons "int" (cons "∫" #t))
         (cons "iint" (cons "∬" #t)) (cons "iiint" (cons "∭" #t))
         (cons "oint" (cons "∮" #t)))))

(define escape-map
  (make-hash
   (list (cons "{" "{") (cons "}" "}") (cons "$" "$") (cons "%" "%")
         (cons "&" "&") (cons "#" "#") (cons "_" "_") (cons "\\" "\\")
         (cons ">" ">") (cons "<" "<") (cons " " " "))))

(define group-commands
  '("frac" "dfrac" "tfrac" "sqrt" "text" "textrm" "textit" "textbf" "mathbf"
    "mathit" "mathrm" "mathbb" "mathcal" "operatorname" "hat" "bar" "vec"
    "tilde" "overline" "underline" "dot" "ddot" "overrightarrow"))

(define bb-map
  (make-hash
   (list (cons "A" "𝔸") (cons "B" "𝔹") (cons "C" "ℂ") (cons "D" "𝔻")
         (cons "E" "𝔼") (cons "F" "𝔽") (cons "G" "𝔾") (cons "H" "ℍ")
         (cons "I" "𝕀") (cons "J" "𝕁") (cons "K" "𝕂") (cons "L" "𝕃")
         (cons "M" "𝕄") (cons "N" "ℕ") (cons "O" "𝕆") (cons "P" "ℙ")
         (cons "Q" "ℚ") (cons "R" "ℝ") (cons "S" "𝕊") (cons "T" "𝕋")
         (cons "U" "𝕌") (cons "V" "𝕍") (cons "W" "𝕎") (cons "X" "𝕏")
         (cons "Y" "𝕐") (cons "Z" "ℤ") (cons "0" "𝟘") (cons "1" "𝟙")
         (cons "2" "𝟚") (cons "3" "𝟛") (cons "4" "𝟜") (cons "5" "𝟝")
         (cons "6" "𝟞") (cons "7" "𝟟") (cons "8" "𝟠") (cons "9" "𝟡"))))
(define cal-map
  (make-hash
   (list (cons "A" "𝒜") (cons "B" "ℬ") (cons "C" "𝒞") (cons "D" "𝒟")
         (cons "E" "ℰ") (cons "F" "ℱ") (cons "G" "𝒢") (cons "H" "ℋ")
         (cons "I" "ℐ") (cons "J" "𝒥") (cons "K" "𝒦") (cons "L" "ℒ")
         (cons "M" "ℳ") (cons "N" "𝒩") (cons "O" "𝒪") (cons "P" "𝒫")
         (cons "Q" "𝒬") (cons "R" "ℛ") (cons "S" "𝒮") (cons "T" "𝒯")
         (cons "U" "𝒰") (cons "V" "𝒱") (cons "W" "𝒲") (cons "X" "𝒳")
         (cons "Y" "𝒴") (cons "Z" "𝒵"))))

(define (map-chars tbl s)
  (apply string-append (map (lambda (c) (hash-ref tbl (string c) (string c))) (string->list s))))

(struct parser (s pos) #:mutable)

(define (peek p)
  (and (< (parser-pos p) (string-length (parser-s p)))
       (string-ref (parser-s p) (parser-pos p))))

(define (skip-ws! p)
  (define s (parser-s p))
  (let loop ([i (parser-pos p)])
    (when (and (< i (string-length s)) (char-whitespace? (string-ref s i)))
      (set-parser-pos! p (add1 i))
      (loop (add1 i)))))

(define (parse-group! p)
  (skip-ws! p)
  (unless (eq? (peek p) #\{) (error 'tex "expected { got ~e" (peek p)))
  (set-parser-pos! p (add1 (parser-pos p)))
  (define atoms (parse-seq! p #t))
  (skip-ws! p)
  (when (eq? (peek p) #\})
    (set-parser-pos! p (add1 (parser-pos p))))
  atoms)

(define (parse-arg! p)
  (skip-ws! p)
  (cond [(eq? (peek p) #\{) (parse-group! p)]
        [(not (peek p)) '()]
        [else (list (parse-atom! p))]))

(define (parse-raw-text! p)
  (skip-ws! p)
  (unless (eq? (peek p) #\{) (error 'tex "expected { after text command"))
  (set-parser-pos! p (add1 (parser-pos p)))
  (define s (parser-s p))
  (define n (string-length s))
  (let loop ([i (parser-pos p)] [acc '()])
    (cond [(>= i n) (string-join (reverse acc) "")]
          [(eq? (string-ref s i) #\\)
           (define j
             (let go ([k (add1 i)])
               (if (and (< k n) (or (char-alphabetic? (string-ref s k))))
                   (go (add1 k)) k)))
           (set-parser-pos! p j)
           (loop j (cons (hash-ref escape-map (substring s (add1 i) j)
                                   (substring s (add1 i) j))
                         acc))]
          [(eq? (string-ref s i) #\})
           (set-parser-pos! p i)
           (string-join (reverse acc) "")]
          [else (loop (add1 i) (cons (string (string-ref s i)) acc))])))

(define (parse-atom! p)
  (skip-ws! p)
  (define c (peek p))
  (cond
    [(not c) (error 'tex "unexpected eof")]
    [(eq? c #\{) (t-seq (parse-group! p))]
    [(eq? c #\\)
     (set-parser-pos! p (add1 (parser-pos p)))
     (parse-command! p)]
    [else
     (set-parser-pos! p (add1 (parser-pos p)))
     (char->atom c)]))

(define (parse-command! p)
  (define s (parser-s p))
  (define n (string-length s))
  (define start (parser-pos p))
  (define end
    (let go ([i (parser-pos p)])
      (cond [(and (< i n) (char-alphabetic? (string-ref s i))) (go (add1 i))]
            [(and (= i start) (< i n))
             (set-parser-pos! p (add1 i))
             (set! i (add1 i)) i]
            [else i])))
  (define name (substring s start end))
  (when (= start end) (set! end (add1 start)))
  (set-parser-pos! p end)
  (cond

    [(member name group-commands)
     (case name
       [("frac" "dfrac" "tfrac") (t-frac (parse-arg! p) (parse-arg! p))]
       [("sqrt") (let ([n (parse-opt-bracket! p)]) (t-sqrt (parse-arg! p) n))]
       [("text" "textrm" "mathrm" "operatorname")
        (define ts (parse-raw-text! p))
        (when (eq? (peek p) #\})
          (set-parser-pos! p (add1 (parser-pos p))))
        (t-str ts 'rm)]
       [("textit" "mathit")
        (t-seq (for/list ([a (in-list (parse-arg! p))])
                 (if (t-str? a)
                     (t-str (t-str-s a) 'it)
                     a)))]
       [("textbf" "mathbf" "boldsymbol")
        (t-seq (for/list ([a (in-list (parse-arg! p))])
                 (if (t-str? a)
                     (t-str (t-str-s a) 'bf)
                     a)))]
       [("mathbb") (t-str (map-chars bb-map (string-join (map atom->plain (parse-arg! p)) "")) 'rm)]
       [("mathcal") (t-str (map-chars cal-map (string-join (map atom->plain (parse-arg! p)) "")) 'rm)]
       [("hat") (t-accent "\u0302" (parse-arg! p))]
       [("dot") (t-accent "\u02D9" (parse-arg! p))]
       [("ddot") (t-accent "\u0308" (parse-arg! p))]
       [("tilde") (t-accent "\u0303" (parse-arg! p))]
       [("vec" "overrightarrow") (t-accent "\u20D7" (parse-arg! p))]
       [("bar" "overline") (t-accent "\u0304" (parse-arg! p))]
       [("underline") (t-accent "\u0331" (parse-arg! p))]
       [else (error 'tex (format "unsupported command: ~a" name))])]

    [(string=? name "left")
     (define d1 (car (read-delim! p)))
     (define inner (parse-seq! p #f (lambda (q) (at-right? q))))
     (unless (at-right? p) (error 'tex "expected \\right after \\left"))
     (set-parser-pos! p (+ (parser-pos p) 6))
     (skip-ws! p)
     (define d2 (car (read-delim! p)))
     (t-delims d1 d2 inner)]

    [(member name '("big" "Big" "bigg" "Bigg"
                    "bigl" "bigr" "biggl" "biggr"
                    "Bigl" "Bigr" "Biggl" "Biggr") string=?)
     (define dr (read-delim! p))
     (define mult
       (cond [(or (string=? name "big") (string=? name "bigl") (string=? name "bigr")) 1.2]
             [(or (string=? name "Big") (string=? name "Bigl") (string=? name "Bigr")) 1.6]
             [(or (string=? name "bigg") (string=? name "biggl") (string=? name "biggr")) 2.2]
             [else 3.0]))
     (define sfx (if (> (string-length name) 1)
                     (substring name (- (string-length name) 1))
                     ""))
     (define side
       (or (case sfx [("l") 'l] [("r") 'r] [else #f])
           (cdr dr)))
     (t-big (car dr) mult side)]

    [(string=? name "begin")
     (define envname (read-raw-group-name! p))
     (when (eq? (peek p) #\}) (set-parser-pos! p (add1 (parser-pos p))))
     (parse-env! p envname)]

    [(hash-ref bigop-map name #f)
     => (lambda (v) (t-op (car v) '() '() (cdr v)))]

    [(member name func-names) (t-str name 'rm)]

    [(hash-ref space-cmds name #f) => (lambda (em) (t-space em))]

    [(hash-ref escape-map name #f) => (lambda (u) (t-str u 'rm))]

    [(hash-ref symbol-map name #f)
     => (lambda (u)
          (cond
            [(string=? u "") (t-seq '())]
            [else
             (define u2 (hash-ref escape-map name #f))
             (cond
               [u2 (t-str u2 'rm)]
               [else (char->atom (string-ref u 0))])]))]

    [(hash-ref env-specs name #f)
     => (lambda (_spec) (parse-env-shorthand! p name))]

    [else (t-str (string-append "\\" name) 'rm)]))

(define (char->atom c)
  (cond [(or (char-alphabetic? c) (char-upper-case? c))
         (if (ascii-letter? c) (t-str (string c) 'it) (t-str (string c) 'rm))]
        [else (t-str (string c) 'rm)]))

(define (ascii-letter? c)
  (and (char>=? c #\a) (char<=? c #\z)))

(define (atom->plain a)
  (cond [(t-str? a) (t-str-s a)]
        [(t-seq? a) (string-join (map atom->plain (t-seq-atoms a)) "")]
        [else ""]))

(define (parse-seq! p stop-at-brace? [stop-check #f])
  (let loop ([acc '()])
    (skip-ws! p)
    (cond
      [(and stop-check (stop-check p))
       (merge-op-scripts (reverse acc))]
      [(not (peek p))
       (merge-op-scripts (reverse acc))]
      [(and stop-at-brace? (eq? (peek p) #\}))
       (merge-op-scripts (reverse acc))]
      [(or (eq? (peek p) #\^) (eq? (peek p) #\_))
       (define tag (if (eq? (peek p) #\^) 'sup 'sub))
       (set-parser-pos! p (add1 (parser-pos p)))
       (skip-ws! p)
       (define sc (parse-atom! p))
       (skip-ws! p)
       (cond
         [(null? acc)
          (loop (cons (if (eq? tag 'sup) (t-sup (t-seq '()) sc)
                          (t-sub (t-seq '()) sc))
                      acc))]
         [(memq (peek p) (list #\^ #\_))
          (define tag2 (if (eq? (peek p) #\^) 'sup 'sub))
          (set-parser-pos! p (add1 (parser-pos p)))
          (skip-ws! p)
          (define sc2 (parse-atom! p))
          (loop (cons (cond [(and (eq? tag 'sup) (eq? tag2 'sub)) (t-supsup (car acc) sc sc2)]
                            [(and (eq? tag 'sub) (eq? tag2 'sup)) (t-supsup (car acc) sc2 sc)]
                            [else (t-supsup (car acc) sc sc2)])
                      (cdr acc)))]
         [else (loop (cons (if (eq? tag 'sup) (t-sup (car acc) sc) (t-sub (car acc) sc))
                           (cdr acc)))])]
      [else (loop (cons (parse-atom! p) acc))])))

(define (tex-parse src)
  (parse-seq! (parser src 0) #f))

(define (merge-op-scripts atoms)
  (let loop ([atoms atoms] [acc '()])
    (cond
      [(null? atoms) (reverse acc)]
      [(and (t-op? (car atoms)) (not (t-op-side? (car atoms))))
       (define op (car atoms))

       (let inner ([rest (cdr atoms)]
                   [sup (t-op-sup op)] [sub (t-op-sub op)])
         (cond
           [(and (pair? rest) (t-sup? (car rest)) (null? sup))
            (inner (cdr rest) (list (t-sup-sup (car rest))) sub)]
           [(and (pair? rest) (t-sub? (car rest)) (null? sub))
            (inner (cdr rest) sup (list (t-sub-sub (car rest))))]
           [(and (pair? rest) (t-supsup? (car rest)) (or (null? sup) (null? sub)))
            (inner (cdr rest)
                   (if (null? sup) (list (t-supsup-sup (car rest))) sup)
                   (if (null? sub) (list (t-supsup-sub (car rest))) sub))]
           [else (loop rest (cons (t-op (t-op-name op) sup sub #f) acc))]))]
      [else (loop (cdr atoms) (cons (car atoms) acc))])))

(struct tbox (w h d draw) #:transparent)

(define (str-box s mode font)
  (cond [(string=? s "") (tbox 0 0 0 (λ (dc x bl) (void)))]
        [else
         (define-values (w la ld ia id) (measure-text s font))
         (define c0 (current-tex-color))
         (tbox w ia id
               (λ (dc x bl)
                 (send dc set-font font)
                 (send dc set-text-foreground c0)
                 (send dc draw-text s x (- bl la))))]))

(define (mode-font mode [scale 1])
  (define S (max 2 (round (* scale (current-tex-size)))))
  (case mode
    [(rm) (get-font S 'normal 'normal)]
    [(bf) (get-font S 'normal 'bold)]
    [else (get-font S 'italic 'normal)]))

(define (layout-atom a [scale 1])
  (cond
    [(t-str? a) (str-box (t-str-s a) (t-str-mode a) (mode-font (t-str-mode a) scale))]
    [(t-seq? a) (layout-seq (t-seq-atoms a) scale)]
    [(t-sup? a) (layout-script a scale 'sup)]
    [(t-sub? a) (layout-script a scale 'sub)]
    [(t-supsup? a) (layout-supsup a scale)]
    [(t-frac? a) (layout-frac a scale)]
    [(t-sqrt? a) (layout-sqrt a scale)]
    [(t-op? a) (layout-op a scale)]
    [(t-accent? a) (layout-accent a scale)]
    [(t-delims? a) (layout-delims a scale)]
    [(t-big? a) (layout-big a scale)]
    [(t-grid? a) (layout-grid a scale)]
    [(t-space? a) (tbox (max 0 (round (* (t-space-em a) scale (current-tex-size)))) 0 0
                        (lambda (dc x bl) (void)))]
    [else (str-box "" 'rm (mode-font 'rm scale))]))

(define (max-list ls [init 0])
  (for/fold ([m init]) ([x (in-list ls)]) (max m x)))

(define rel-strs '("=" "<" ">" "≤" "≥" "≠" "≈" "≡" "∈" "∉" "∋"
                   "⊂" "⊃" "⊆" "⊇" "∼" "≪" "≫" "∝" "∣"))
(define bin-strs '("+" "-" "±" "∓" "×" "÷" "⋅" "∗" "∩" "∪"
                   "∧" "∨" "⊕" "⊗" "∘"))

(define (atom-cls a)
  (and (t-str? a)
       (= (string-length (t-str-s a)) 1)
       (not (eq? (t-str-mode a) 'txt))
       (let ([s (t-str-s a)])
         (cond [(member s rel-strs string=?) 'rel]
               [(member s bin-strs string=?) 'bin]
               [else #f]))))

(define (unary? prev prev-cls a)
  (and (t-str? a)
       (member (t-str-s a) '("+" "-") string=?)
       (or (not prev)
           (eq? prev-cls 'rel)
           (eq? prev-cls 'bin)
           (and (t-str? prev)
                (member (t-str-s prev) '("(" "[" "," ";") string=?)))))

(define (layout-seq atoms [scale 1])
  (define S (* scale (current-tex-size)))
  (define boxes (map (λ (a) (layout-atom a scale)) atoms))

  (define gaps
    (let loop ([as atoms] [prev #f] [prev-cls #f] [acc '()])
      (cond [(null? as) (reverse acc)]
            [else
             (define a (car as))
             (define cls (atom-cls a))
             (define cls*
               (if (and (eq? cls 'bin) (unary? prev prev-cls a)) 'ord cls))
             (define gap
               (cond [(null? acc) 0]
                     [(or (eq? prev-cls 'rel) (eq? cls* 'rel))
                      (max 0 (round (* 0.278 S)))]
                     [(or (eq? prev-cls 'bin) (eq? cls* 'bin))
                      (max 0 (round (* 0.222 S)))]
                     [else 0]))
             (loop (cdr as) a cls* (cons gap acc))])))
  (tbox (+ (for/sum ([b (in-list boxes)]) (tbox-w b))
           (for/sum ([g (in-list gaps)]) g))
        (max-list (map tbox-h boxes))
        (max-list (map tbox-d boxes))
        (λ (dc x bl)
          (let loop ([boxes boxes] [gaps gaps] [x x])
            (unless (null? boxes)
              (define cx (+ x (if (null? gaps) 0 (car gaps))))
              ((tbox-draw (car boxes)) dc cx bl)
              (loop (cdr boxes) (cdr gaps) (+ cx (tbox-w (car boxes)))))))))

(define (layout-script a scale which)
  (define base-box (layout-atom (if (eq? which 'sup) (t-sup-base a) (t-sub-base a))))
  (define sc-box (layout-atom (if (eq? which 'sup) (t-sup-sup a) (t-sub-sub a))
                              (* scale 0.72)))
  (define S (current-tex-size))
  (cond
    [(eq? which 'sup)
     (define raise (max (* 0.45 S) (- (tbox-h base-box) (tbox-h sc-box))))
     (tbox (+ (tbox-w base-box) (tbox-w sc-box))
           (max (tbox-h base-box) (+ raise (tbox-h sc-box)))
           (tbox-d base-box)
           (λ (dc x bl)
             ((tbox-draw base-box) dc x bl)
             ((tbox-draw sc-box) dc (+ x (tbox-w base-box)) (- bl raise))))]
    [else
     (define drop (max (+ (tbox-d base-box) 1) (round (* 0.28 S))))
     (tbox (+ (tbox-w base-box) (tbox-w sc-box))
           (tbox-h base-box)
           (+ drop (tbox-d sc-box))
           (λ (dc x bl)
             ((tbox-draw base-box) dc x bl)
             ((tbox-draw sc-box) dc (+ x (tbox-w base-box)) (+ bl drop))))]))

(define (layout-supsup a scale)
  (define base-box (layout-atom (t-supsup-base a)))
  (define sup-box (layout-atom (t-supsup-sup a) (* scale 0.72)))
  (define sub-box (layout-atom (t-supsup-sub a) (* scale 0.72)))
  (define S (current-tex-size))
  (define sup-shift (max (* 0.45 S) (- (tbox-h base-box) (tbox-h sup-box))))
  (define sub-shift (max (+ (tbox-d sub-box) 1) (+ (tbox-d base-box) (tbox-h sub-box))))
  (define w (+ (tbox-w base-box) (max (tbox-w sup-box) (tbox-w sub-box))))
  (tbox w
        (max (tbox-h base-box) (+ sup-shift (tbox-h sup-box)))
        (max (tbox-d base-box) (+ sub-shift (tbox-d sub-box)))
        (λ (dc x bl)
          ((tbox-draw base-box) dc x bl)
          ((tbox-draw sup-box) dc (+ x (tbox-w base-box)) (- bl sup-shift))
          ((tbox-draw sub-box) dc (+ x (tbox-w base-box)) (+ bl sub-shift)))))

(define (layout-frac a scale)
  (define C (current-tex-color))
  (define num (layout-atom (t-seq (t-frac-num a))))
  (define den (layout-atom (t-seq (t-frac-den a))))
  (define S (current-tex-size))
  (define g (max 2 (round (* 0.18 S))))
  (define r 1)
  (define pad (max 2 (round (* 0.18 S))))
  (define w (+ (max (tbox-w num) (tbox-w den)) (* 2 pad)))

  (define A (+ g (tbox-d num) (tbox-h num)))
  (define B (+ r g (tbox-h den) (tbox-d den)))

  (define axis (max 0 (min (round (* 0.25 S)) B)))
  (define h (+ A axis))
  (define d (- B axis))
  (tbox w h d
        (λ (dc x bl)
          (define rt (- bl axis))
          ((tbox-draw num) dc (+ x (/ (- w (tbox-w num)) 2)) (- rt g (tbox-d num)))
          ((tbox-draw den) dc (+ x (/ (- w (tbox-w den)) 2)) (+ rt r g (tbox-h den)))
          (send dc set-brush C 'solid)
          (send dc set-pen C 1 'transparent)
          (send dc draw-rectangle x rt w r))))

(define (layout-sqrt a scale)
  (define C (current-tex-color))
  (define body (layout-atom (t-seq (t-sqrt-body a))))
  (define nbox (and (t-sqrt-n a) (layout-atom (t-seq (t-sqrt-n a)) (* scale 0.6))))
  (define S (current-tex-size))
  (define pad (max 2 (round (* 0.10 S))))
  (define rw (max 7 (round (* 0.45 S))))

  (define H (+ (tbox-h body) (tbox-d body) (* 2 pad) 1))
  (define nw (if nbox (tbox-w nbox) 0))

  (define gap (max 1 (round (* 0.05 S))))
  (define tail (max 1 (round (* 0.12 S))))
  (define w (+ nw rw gap (tbox-w body) tail))
  (tbox w H (tbox-d body)
        (λ (dc x bl)
          (define x0 (+ x nw))
          (define top (- bl H))
          (define bx (+ x0 (round (* 0.80 rw))))

          (define ybot (+ bl (round (* 0.3 (tbox-d body)))))
          (define yentry (- bl (round (* 0.42 (tbox-h body)))))
          (when nbox

            ((tbox-draw nbox) dc x
             (+ top (tbox-h nbox) (max 1 (round (* 0.05 H))))))
          (send dc set-pen C (max 1 (* 0.09 S)) 'solid)
          (send dc draw-lines
                (list (cons (+ x0 (* 0.08 rw)) yentry)
                      (cons (+ x0 (* 0.55 rw)) ybot)
                      (cons bx top)
                      (cons (+ x w) top)))
          ((tbox-draw body) dc (+ bx gap) bl))))

(define (layout-op a scale)
  (define name (t-op-name a))
  (define side? (t-op-side? a))
  (define S (current-tex-size))
  (define gbox (str-box name 'rm (mode-font 'rm 1.5)))
  (define sup-box (and (pair? (t-op-sup a)) (layout-seq (t-op-sup a) (* scale 0.72))))
  (define sub-box (and (pair? (t-op-sub a)) (layout-seq (t-op-sub a) (* scale 0.72))))
  (cond
    [side?
     (define shift (round (* 0.5 S)))
     (tbox (+ (tbox-w gbox) 1
              (max 0 (if sup-box (tbox-w sup-box) 0))
              (max 0 (if sub-box (tbox-w sub-box) 0)))
           (max (tbox-h gbox) (if sup-box (+ shift (tbox-h sup-box)) 0))
           (max (tbox-d gbox) (if sub-box (+ shift (tbox-d sub-box)) 0))
           (λ (dc x bl)
             ((tbox-draw gbox) dc x bl)
             (when sup-box
               ((tbox-draw sup-box) dc (+ x (tbox-w gbox)) (- bl shift)))
             (when sub-box
               ((tbox-draw sub-box) dc (+ x (tbox-w gbox)) (+ bl shift)))))]
    [else
     (define gap 2)
     (define w (max (tbox-w gbox)
                    (if sup-box (tbox-w sup-box) 0)
                    (if sub-box (tbox-w sub-box) 0)))
     (define h (+ (tbox-h gbox) gap (if sup-box (tbox-h sup-box) 0)))
     (define d (+ (tbox-d gbox) gap
                  (if sub-box (+ (tbox-h sub-box) (tbox-d sub-box)) 0)))
     (tbox w h d
           (λ (dc x bl)
             ((tbox-draw gbox) dc (+ x (/ (- w (tbox-w gbox)) 2)) bl)
             (when sup-box
               ((tbox-draw sup-box) dc (+ x (/ (- w (tbox-w sup-box)) 2))
                                    (- (- bl (tbox-h gbox)) gap)))
             (when sub-box
               ((tbox-draw sub-box) dc (+ x (/ (- w (tbox-w sub-box)) 2))
                                    (+ (+ bl (tbox-d gbox)) gap (tbox-h sub-box))))))]))

(define (layout-accent a scale)
  (define C (current-tex-color))
  (define body (layout-atom (t-seq (t-accent-body a))))
  (define S (current-tex-size))
  (define kind (t-accent-kind a))
  (define aw (max 6 (round (* 0.60 S))))
  (define ah (max 3 (round (* 0.35 S))))
  (define W (max (tbox-w body) (+ aw 2)))
  (cond

    [(string=? kind "\u0331")
     (tbox W (tbox-h body) (+ (tbox-d body) 4)
           (λ (dc x bl)
             ((tbox-draw body) dc x bl)
             (send dc set-pen C (max 1 (* 0.09 S)) 'solid)
             (send dc draw-line x (+ bl (tbox-d body) 3)
                   (+ x (tbox-w body)) (+ bl (tbox-d body) 3))))]
    [else
     (define gap 1)
     (tbox W (+ (tbox-h body) gap ah 1) (tbox-d body)
           (λ (dc x bl)
             ((tbox-draw body) dc x bl)
             (define ax (+ x (/ (- W aw) 2)))
             (define y0 (- (- bl (tbox-h body)) gap))
             (send dc set-pen C (max 1 (* 0.09 S)) 'solid)
             (send dc set-brush C 'solid)
             (case kind
               [("\u0302")
                (send dc draw-lines
                      (list (cons ax y0)
                            (cons (+ ax (/ aw 2)) (- y0 ah))
                            (cons (+ ax aw) y0)))]
               [("\u0304")
                (send dc draw-line ax y0 (+ ax aw) y0)]
               [("\u20D7")
                (define hw (max 3 (round (* 0.45 aw))))
                (define hh (max 2 (round (* 0.30 ah))))
                (define yc (- y0 (/ ah 2)))
                (send dc draw-line ax yc (+ ax (- aw hw 1)) yc)
                (send dc set-pen C 1 'transparent)
                (send dc set-brush C 'solid)
                (define hp (make-object dc-path%))
                (send hp move-to (+ ax (- aw hw)) (- yc hh))
                (send hp line-to (+ ax (- aw hw)) (+ yc hh))
                (send hp line-to (+ ax aw) yc)
                (send hp close)
                (send dc draw-path hp)
                (send dc set-pen C (max 1 (* 0.09 S)) 'solid)
                (send dc set-brush C 'solid)]
               [("\u0303")
                (send dc draw-lines
                      (list (cons ax y0)
                            (cons (+ ax (* 0.25 aw)) (- y0 ah))
                            (cons (+ ax (* 0.75 aw)) y0)
                            (cons (+ ax aw) (- y0 (* 0.6 ah)))))]
               [("\u02D9")
                (send dc draw-ellipse (- (+ ax (/ aw 2)) 1.5) (- y0 ah 1) 3 3)]
               [("\u0308")
                (send dc draw-ellipse (- (+ ax (/ aw 2)) 5) (- y0 ah 1) 3 3)
                (send dc draw-ellipse (+ (+ ax (/ aw 2)) 2) (- y0 ah 1) 3 3)]
               [else (void)])))]))

(struct t-delims (l r inner))
(struct t-big (d mult side))
(struct t-grid (rows aligns))

(define env-specs
  (make-hash
   (list (cons "matrix" (cons 'plain #f))
         (cons "pmatrix" (cons 'plain (cons 'paren 'paren)))
         (cons "bmatrix" (cons 'plain (cons 'brack 'brack)))
         (cons "Bmatrix" (cons 'plain (cons 'brace 'brace)))
         (cons "vmatrix" (cons 'plain (cons 'vert 'vert)))
         (cons "Vmatrix" (cons 'plain (cons 'Vert 'Vert)))
         (cons "cases" (cons 'cases (cons 'brace 'invis)))
         (cons "aligned" (cons 'alt #f)))))

(define delim-name-map
  (make-hash
   (list (cons "langle" 'angl) (cons "rangle" 'angr)
         (cons "lfloor" 'floor) (cons "rfloor" 'floor)
         (cons "lceil" 'ceil) (cons "rceil" 'ceil)
         (cons "lbrack" 'brack) (cons "rbrack" 'brack)
         (cons "lbrace" 'brace) (cons "rbrace" 'brace)
         (cons "vert" 'vert) (cons "Vert" 'Vert)
         (cons "mid" 'vert) (cons "parallel" 'Vert)
         (cons "backslash" 'backslash))))

(define (delim-char c)
  (case c
    [(#\() 'paren] [(#\)) 'paren]
    [(#\[) 'brack] [(#\]) 'brack]
    [(#\|) 'vert] [(#\.) 'invis]
    [(#\{) 'brace] [(#\}) 'brace]
    [(#\\) 'backslash]
    [else 'paren]))

(define (delim-side-char c)
  (case c
    [(#\() 'l] [(#\[) 'l] [(#\{) 'l]
    [(#\)) 'r] [(#\]) 'r] [(#\}) 'r]
    [else #f]))
(define (delim-side-name s)
  (cond [(and (> (string-length s) 0) (eq? (string-ref s 0) #\l)) 'l]
        [(and (> (string-length s) 0) (eq? (string-ref s 0) #\r)) 'r]
        [else #f]))

(define (read-delim! p)
  (skip-ws! p)
  (define c (peek p))
  (cond [(not c) (cons 'invis #f)]
        [(eq? c #\\)
         (set-parser-pos! p (add1 (parser-pos p)))
         (define s (parser-s p))
         (define i (parser-pos p))
         (define j
           (for/first ([k (in-naturals i)]
                       #:unless (and (< k (string-length s)) (char-alphabetic? (string-ref s k))))
             k))
         (cond [(= j i)
                (set-parser-pos! p (add1 i))
                (define ch (string-ref s i))
                (cons (if (eq? ch #\|) 'Vert (delim-char ch))
                      (delim-side-char ch))]
               [else
                (set-parser-pos! p j)
                (define nm (substring s i j))
                (cons (hash-ref delim-name-map nm 'paren)
                      (delim-side-name nm))])]
        [else
         (set-parser-pos! p (add1 (parser-pos p)))
         (cons (delim-char c) (delim-side-char c))]))

(define (at-right? p)
  (cond
    [(eq? (peek p) #\\)
     (define i (parser-pos p))
     (and (>= (- (string-length (parser-s p)) i) 6)
          (string=? (substring (parser-s p) (+ i 1) (+ i 6)) "right")
          (or (= (+ i 6) (string-length (parser-s p)))
              (not (char-alphabetic? (string-ref (parser-s p) (+ i 6))))))]
    [else #f]))

(define (at-amp? p) (eq? (peek p) #\&))
(define (at-bslash? p)
  (cond
    [(eq? (peek p) #\\)
     (define i (parser-pos p))
     (and (< (add1 i) (string-length (parser-s p))) (eq? (string-ref (parser-s p) (add1 i)) #\\))]
    [else #f]))
(define (at-end? p)
  (cond
    [(eq? (peek p) #\\)
     (define i (parser-pos p))
     (and (>= (- (string-length (parser-s p)) i) 4)
          (string=? (substring (parser-s p) (+ i 1) (+ i 4)) "end")
          (or (= (+ i 4) (string-length (parser-s p)))
              (not (char-alphabetic? (string-ref (parser-s p) (+ i 4))))))]
    [else #f]))


(define (read-raw-group-name! p)
  (skip-ws! p)
  (unless (eq? (peek p) #\{) (error 'tex "expected { after \\begin"))
  (set-parser-pos! p (add1 (parser-pos p)))
  (let loop ([i (parser-pos p)] [acc '()])
    (cond [(or (>= i (string-length (parser-s p))) (eq? (string-ref (parser-s p) i) #\}))
           (set-parser-pos! p i)
           (list->string (reverse acc))]
          [else (loop (add1 i) (cons (string-ref (parser-s p) i) acc))])))

(define (parse-opt-bracket! p)
  (skip-ws! p)
  (cond
    [(not (eq? (peek p) #\[)) #f]
    [else
     (set-parser-pos! p (add1 (parser-pos p)))
     (define atoms (parse-seq! p #f (lambda (q) (and (peek q) (eq? (peek q) #\])))))
     (when (eq? (peek p) #\])
       (set-parser-pos! p (add1 (parser-pos p))))
     atoms]))

(define (consume-end! p)
  (set-parser-pos! p (+ (parser-pos p) 4))
  (skip-ws! p)
  (when (eq? (peek p) #\{)
    (set-parser-pos! p (add1 (parser-pos p)))
    (let loop ()
      (unless (or (not (peek p)) (eq? (peek p) #\}))
        (set-parser-pos! p (add1 (parser-pos p)))
        (loop))))
  (when (eq? (peek p) #\})
    (set-parser-pos! p (add1 (parser-pos p)))))

(define (parse-env-rows! p [stop-brace? #f])
  (define (cell-stop? q)
    (or (at-amp? q) (at-bslash? q) (at-end? q)
        (and stop-brace? (eq? (peek q) #\}))))
  (define (finish! rows row*)
    (define cur (reverse row*))
    (if (and (null? (cdr cur)) (null? (car cur)) (pair? rows))
        rows
        (reverse (cons cur rows))))
  (let row-loop ([row '()] [rows '()])
    (skip-ws! p)
    (define cell (parse-seq! p #f cell-stop?))
    (define row* (cons cell row))
    (cond
      [(at-amp? p)

       (set-parser-pos! p (add1 (parser-pos p)))
       (row-loop row* rows)]
      [(at-bslash? p)
       (set-parser-pos! p (+ (parser-pos p) 2))
       (skip-ws! p)

       (when (eq? (peek p) #\[)
         (let go ()
           (set-parser-pos! p (add1 (parser-pos p)))
           (unless (or (not (peek p)) (eq? (peek p) #\])) (go))))
       (when (eq? (peek p) #\])
         (set-parser-pos! p (add1 (parser-pos p))))
       (row-loop '() (cons (reverse row*) rows))]
      [(at-end? p)
       (consume-end! p)
       (finish! rows row*)]
      [(and stop-brace? (eq? (peek p) #\}))
       (set-parser-pos! p (add1 (parser-pos p)))
       (finish! rows row*)]
      [else (finish! rows row*)])))

(define (parse-env! p name)
  (define spec (hash-ref env-specs name #f))
  (unless spec (error 'tex (format "unsupported environment: ~a" name)))
  (build-env (parse-env-rows! p) spec))

(define (parse-env-shorthand! p name)
  (define spec (hash-ref env-specs name #f))
  (skip-ws! p)
  (unless (eq? (peek p) #\{) (error 'tex (format "expected { after \\~a" name)))
  (set-parser-pos! p (add1 (parser-pos p)))
  (build-env (parse-env-rows! p #t) spec))

(define (build-env rows spec)
  (define ncol
    (for/fold ([m 1]) ([r (in-list rows)]) (max m (length r))))
  (define aligns
    (case (car spec)
      [(alt) (for/list ([j (in-range ncol)]) (if (even? j) 'r 'l))]
      [(cases) (make-list ncol 'l)]
      [else (make-list ncol 'c)]))
  (define grid (t-grid rows aligns))
  (define del (cdr spec))
  (if del
      (t-delims (car del) (cdr del) (list (t-seq (list grid))))
      grid))

(define (brace-params S h)
  (define t (max 1.0 (* 0.09 S)))
  (define xs (* 0.11 h))
  (define R (min (* 0.22 h) (max (* 1.8 t) (* 0.10 h))))
  (define als (min (* 0.10 h) (max (* 1.0 t) (* 0.05 h))))
  (define s (min (* 0.10 h) (max (* 1.4 t) (* 0.075 h))))
  (define ty (min (* 0.08 h) (max (* 0.8 t) (* 0.045 h))))
  (define tx (+ xs R als))
  (values xs R als s ty tx t))

(define (brace-path h xs R als s ty t)
  (define ky (/ h 2))
  (define hy (- h ty R))
  (define tx (+ xs R als))
  (define curl (* 0.45 t))
  (define KH 0.40)
  (define p (make-object dc-path%))

  (send p move-to tx (- ty curl))
  (send p curve-to (- tx (* 0.15 als)) (- ty (* 0.6 curl))
        (- tx (* 0.35 als)) ty
        (- tx (* 0.35 als)) ty)
  (send p line-to (+ xs R) ty)

  (send p curve-to (- (+ xs R) (* KH R)) ty
        xs (- (+ ty R) (* KH R))
        xs (+ ty R))
  (send p line-to xs (- ky s))
  (send p line-to 0.0 ky)
  (send p line-to xs (+ ky s))
  (send p line-to xs hy)

  (send p curve-to xs (+ hy (* KH R))
        (- (+ xs R) (* KH R)) (- h ty)
        (+ xs R) (- h ty))

  (send p curve-to (- tx (* 0.35 als)) (- h ty)
        (- tx (* 0.15 als)) (+ (- h ty) (* 0.6 curl))
        tx (+ (- h ty) curl))
  p)

(define (brace-width S h)
  (define-values (xs R als s ty tx t) (brace-params S h))
  (max 3 (+ tx t)))

(define (catmull! p pts)
  (define n (length pts))
  (for ([i (in-range 1 n 1)])
    (define p0 (list-ref pts (max 0 (- i 1))))
    (define p1 (list-ref pts i))
    (define pm (list-ref pts (max 0 (- i 2))))
    (define p2 (list-ref pts (min (- n 1) (+ i 1))))
    (define c1
      (cons (+ (car p1) (/ (- (car p1) (car pm)) 6)) (+ (cdr p1) (/ (- (cdr p1) (cdr pm)) 6))))
    (define c2
      (cons (- (car p2) (/ (- (car p2) (car p0)) 6)) (- (cdr p2) (/ (- (cdr p2) (cdr p0)) 6))))
    (send p curve-to (car c1) (cdr c1) (car c2) (cdr c2) (car p2) (cdr p2))))

(define (delim-width kind h)
  (define S (current-tex-size))
  (case kind
    [(paren) (+ (max (* 0.55 S) (min (* h 0.26) (* 1.8 S)))
                (* 2 (max 1 (round (* 0.08 S)))))]
    [(brack floor ceil) (max (* 0.35 S) (min (/ h 6) S))]
    [(brace) (max 3 (brace-width S h))]
    [(angl angr) (min (/ h 4) S)]
    [(backslash) (/ h 4)]
    [(vert) (max 4 (round (* 0.35 S)))]
    [(Vert) (+ (max 4 (round (* 0.35 S))) (max 2 (round (* 0.25 S))))]
    [else 0]))

(define (draw-delim! dc kind x top bot side [col "black"])
  (define h (max 1 (- bot top)))
  (define S (current-tex-size))
  (define lw (max 1 (round (* 0.09 S))))
  (define mid (/ (+ top bot) 2))
  (unless (eq? kind 'invis)
    (send dc set-pen col lw 'solid)
    (case kind
      [(paren)

       (define phi 0.436332)
       (define w (max (* 0.55 S) (min (* h 0.26) (* 1.8 S))))
       (define bearing (max 1 (round (* 0.08 S))))
       (define rx (/ w (- 1 (sin phi))))
       (define ry (/ h (* 2 (cos phi))))
       (define a0 2.0071286397934785)
       (define a1 4.276056764342834)
       (define c0 (- (cos a0)))
       (define tmid (max 1.5 (* 0.055 h)))
       (define step 0.052359877559829886)
       (define pts
         (for/list ([a (in-range a0 (+ a1 0.0001) step)])
           (cons (* rx (+ 1 (cos a))) (+ mid (* ry (sin a))))))
       (define p (make-object dc-path%))
       (send p move-to (car (car pts)) (cdr (car pts)))
       (catmull! p pts)
       (define pts-in
         (for/list ([a (in-range a1 (- a0 0.0001) (- step))])
           (define k (/ (- (- (cos a)) c0) (- 1 c0)))
           (cons (+ (* rx (+ 1 (cos a))) (* tmid k)) (+ mid (* ry (sin a))))))
       (catmull! p pts-in)
       (send p close)
       (when (eq? side 'r)

         (send p scale -1 1)
         (send p translate (+ x bearing w) 0))
       (unless (eq? side 'r)
         (send p translate (+ x bearing) 0))
       (send dc set-pen col 1 'transparent)
       (send dc set-brush col 'solid)
       (send dc draw-path p)]
      [(brack)
       (define w (max (* 0.35 S) (min (/ h 6) S)))
       (if (eq? side 'r)
           (send dc draw-lines (list (cons x top) (cons (+ x w) top) (cons (+ x w) bot) (cons x bot)))
           (send dc draw-lines
                 (list (cons (+ x w) top) (cons x top) (cons x bot) (cons (+ x w) bot))))]
      [(brace)

       (define-values (xs R als s ty tx t) (brace-params S h))
       (define p (brace-path h xs R als s ty t))
       (define x0 (+ x (/ t 2)))
       (send p translate x0 top)
       (when (eq? side 'r)

         (send p scale -1 1)
         (send p translate (* 2 (+ x0 (/ tx 2))) 0))
       (send dc set-brush col 'transparent)
       (send dc set-pen col t 'solid)
       (send dc draw-path p)]
      [(vert) (send dc draw-line x top x bot)]
      [(Vert)
       (define g (max 2 (round (* 0.25 S))))
       (send dc draw-line x top x bot)
       (send dc draw-line (+ x g) top (+ x g) bot)]
      [(angl)
       (define w (min (/ h 5) (* 0.9 S)))
       (send dc draw-lines (list (cons (+ x w) top) (cons x mid) (cons (+ x w) bot)))]
      [(angr)
       (define w (min (/ h 5) (* 0.9 S)))
       (send dc draw-lines (list (cons x top) (cons (+ x w) mid) (cons x bot)))]
      [(floor)
       (define w (max (* 0.35 S) (min (/ h 6) S)))
       (send dc draw-lines (list (cons x top) (cons x bot) (cons (+ x w) bot)))]
      [(ceil)
       (define w (max (* 0.35 S) (min (/ h 6) S)))
       (send dc draw-lines (list (cons (+ x w) top) (cons x top) (cons x bot)))]
      [(backslash)
       (define w (/ h 4))
       (send dc draw-line x top (+ x w) bot)]
      [else (void)])))

(define (layout-delims a scale)
  (define C (current-tex-color))
  (define inner (layout-seq (t-delims-inner a)))
  (define S (current-tex-size))
  (define pad (max 2 (round (* 0.12 S))))
  (define H (+ (tbox-h inner) (tbox-d inner) (* 2 pad)))
  (define lw (delim-width (t-delims-l a) H))
  (define rw (delim-width (t-delims-r a) H))

  (define rvert? (memq (t-delims-r a) (list 'vert 'Vert)))
  (define vl (if (memq (t-delims-l a) (list 'vert 'Vert)) (quotient lw 2) 0))
  (define vr (if rvert? (- rw (quotient rw 2)) 0))
  (define rgap
    (if rvert? (quotient rw 2) (max 1 (round (* 0.06 S)))))
  (tbox (+ vl lw (tbox-w inner) rgap (if rvert? vr rw))
        (+ (tbox-h inner) pad)
        (+ (tbox-d inner) pad)
        (λ (dc x bl)
          (define top (- bl (+ (tbox-h inner) pad)))
          (define bot (+ bl (- (tbox-d inner) pad)))
          (draw-delim! dc (t-delims-l a) (+ x vl) top bot #f C)
          ((tbox-draw inner) dc (+ x lw) bl)
          (draw-delim! dc (t-delims-r a)
                       (+ x lw (tbox-w inner) rgap) top bot 'r C))))

(define (layout-big a scale)
  (define C (current-tex-color))
  (define S (current-tex-size))
  (define h (* (t-big-mult a) (* 1.5 S)))
  (define kind (t-big-d a))
  (define w (delim-width kind h))
  (define vert? (memq kind (list 'vert 'Vert)))
  (define vext (if vert? (max 4 (round (* 0.30 S))) 0))
  (define off (* 0.3 S))
  (tbox (max 1 (+ w (* 2 vext))) (+ (/ h 2) off) (max 0 (- (/ h 2) off))
        (λ (dc x bl)
          (define m (- bl off))
          (draw-delim! dc kind
                       (if vert? (+ x vext (/ w 2)) (+ x vext))
                       (- m (/ h 2)) (+ m (/ h 2))
                       (t-big-side a) C))))

(define (layout-grid a scale)
  (define rows (t-grid-rows a))
  (define aligns (t-grid-aligns a))
  (define S (current-tex-size))
  (define colgap (max 5 (round (* 0.85 S))))
  (define rowgap (max 3 (round (* 0.30 S))))
  (define cellboxes
    (for/list ([r (in-list rows)])
      (for/list ([c (in-list r)]) (layout-seq c scale))))
  (define ncol (for/fold ([m 0]) ([cs (in-list cellboxes)]) (max m (length cs))))
  (define colw
    (for/list ([j (in-range ncol)])
      (for/fold ([m 0])
                ([cs (in-list cellboxes)]
                 #:when (< j (length cs)))
        (max m (tbox-w (list-ref cs j))))))
  (define rowh
    (for/list ([cs (in-list cellboxes)])
      (if (null? cs)
          2
          (for/fold ([m 0]) ([b (in-list cs)])

            (max m (+ (tbox-h b) (tbox-d b)
                      (if (> (tbox-d b) (* 0.3 S)) 0 (* 0.25 S))))))))
  (define H (+ (for/sum ([h (in-list rowh)]) h) (* rowgap (max 0 (sub1 (length rowh))))))
  (define W (+ (for/sum ([w (in-list colw)]) w) (* colgap (max 0 (sub1 ncol)))))
  (tbox W (/ H 2) (/ H 2)
        (λ (dc x bl)
          (let row-loop ([cs cellboxes] [rt (- bl (/ H 2))] [hs rowh])
            (unless (null? cs)
              (define rh (car hs))
              (define rc (+ rt (/ rh 2)))
              (let col-loop ([bs (car cs)] [cx x] [j 0])
                (unless (null? bs)
                  (define b (car bs))
                  (define cw (list-ref colw j))
                  (define al (if (< j (length aligns)) (list-ref aligns j) 'c))
                  (define dx
                    (case al
                      [(l) 0]
                      [(r) (- cw (tbox-w b))]
                      [else (/ (- cw (tbox-w b)) 2)]))

                  (define blc
                    (if (> (tbox-d b) (* 0.3 S))
                        (+ rc (/ (- (tbox-h b) (tbox-d b)) 2))
                        (+ rc (* 0.25 S))))
                  ((tbox-draw b) dc (+ cx dx) blc)
                  (col-loop (cdr bs) (+ cx cw colgap) (add1 j))))
              (row-loop (cdr cs) (+ rt rh rowgap) (cdr hs)))))))

(define tex-layout-cache (make-hash))

(define (tex-layout tex-string size)
  (define key (list tex-string size (current-math-face) (current-tex-color)))
  (cache-ref tex-layout-cache
             key
             (λ ()
               (parameterize ([current-tex-size size])
                 (layout-seq (tex-parse tex-string))))))

(define (tex->bitmap tex-string
                     #:size [size 19]
                     #:foreground [fg "black"]
                     #:background [bg #f])
  (define key (list tex-string size fg bg))
  (cache-ref tex-cache key
             (λ () (parameterize ([current-tex-color fg])
                     (tex-render tex-string size fg bg)))))

(define (tex->pict tex-string
                   #:size [size 19]
                   #:foreground [fg "black"])
  (bitmap (tex->bitmap tex-string #:size size #:foreground fg)))

(define (tex-render tex-string size fg bg)
  (parameterize ([current-tex-size size])
    (define root (tex-layout tex-string size))
    (define w (max 1 (inexact->exact (ceiling (tbox-w root)))))
    (define h (max 1 (inexact->exact (ceiling (+ (tbox-h root) (tbox-d root))))))
    (define pad 2)
    (define W (+ w (* 2 pad)))
    (define H (+ h (* 2 pad)))
    (define bm (make-bitmap W H #t))
    (define dc (make-object bitmap-dc% bm))
    (when bg
      (send dc set-brush bg 'solid)
      (send dc set-pen bg 1 'transparent)
      (send dc draw-rectangle 0 0 W H))
    (send dc set-smoothing 'smoothed)
    (send dc set-text-foreground fg)
    (send dc set-pen fg 1 'solid)
    ((tbox-draw root) dc pad (+ pad (tbox-h root)))
    bm))

(module+ for-test
  (provide tex-parse
           (struct-out t-sup)
           (struct-out t-sub)
           (struct-out t-seq)
           (struct-out t-str)
           (struct-out t-op)))
