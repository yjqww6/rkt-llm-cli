#lang racket/gui
;; Chat front-end; configure use-endpoint first, disposed when the window closes.

(require racket/list
         racket/string
         framework
         rkt-llm-cli
         (only-in rkt-llm-cli/tools-loop execute-loop)
         rkt-llm-cli/init
         rkt-llm-cli/tools
         (file "snips.rkt"))

(provide chat-gui
         (struct-out gui-state)
         gui-history)

(struct gui-state
        (frame canvas parent-ed input-ed
              queue queue-lock
              busy? stream-snip bubble-pos
              chat-thread
              shared-hist
              input-canvas
              ;; Generation, bumped on GUI-side mutation; stale turns dropped.
              hist-gen hist-lock
              disposed? tick-timer
              history-menu-items
              turn-gen chat-custodian chat-silent-state
              ;; History reflected in parent editor; may run ahead of a
              ;; chat's `before` (optimistic user bubble).
              pending-send rendered-hist)
        #:mutable)

(struct pending-send (history user-msg text images) #:transparent)

(define (update-chat-silent! st gen silent?)
  (when (= gen (hist-generation st))
    (set-box! (gui-state-chat-silent-state st) silent?)))

(define (internal-chat? st i)
  (and (User? i)
       (let ([p (gui-state-pending-send st)])
         (if p
             (not (eq? (User-msg i) (pending-send-user-msg p)))
             #t))))

;; No gen: GUI mutation (bump). With gen: publish only if still current.
(define (chat-debug?) (getenv "CHAT_GUI_DEBUG"))

(define-syntax with-hist-lock
  (syntax-rules ()
    [(_ st body ...)
     (call-with-semaphore (gui-state-hist-lock st) (λ () body ...))]))

(define-syntax with-queue-lock
  (syntax-rules ()
    [(_ st body ...)
     (call-with-semaphore (gui-state-queue-lock st) (λ () body ...))]))

(define (hist-push! st [gen #f])
  (unless (gui-state-disposed? st)
    (with-hist-lock
     st
     (cond
       [(number? gen)
        (when (and (= gen (gui-state-hist-gen st))
                   (not (gui-state-disposed? st)))
          (set-box! (gui-state-shared-hist st) (current-history)))]
       [else
        (set-gui-state-hist-gen! st (add1 (gui-state-hist-gen st)))
        (set-box! (gui-state-shared-hist st) (current-history))]))))

(define (hist-bump! st)
  (with-hist-lock st
    (set-gui-state-hist-gen! st (add1 (gui-state-hist-gen st)))))

(define (hist-generation st)
  (with-hist-lock st (gui-state-hist-gen st)))

(define (gui-history st)
  (with-hist-lock st (unbox (gui-state-shared-hist st))))

(define (hist-pull! st)
  (with-hist-lock
   st
   (unless (gui-state-disposed? st)
     (current-history (unbox (gui-state-shared-hist st))))
   (gui-state-hist-gen st)))

(define (enqueue! st msg)
  (unless (gui-state-disposed? st)
    (when (chat-debug?)
      (eprintf "ENQ: ~a\n" (car msg)))
    (with-queue-lock
     st
     (set-gui-state-queue! st (cons msg (gui-state-queue st))))))

(define (drain! st)
  (with-queue-lock
   st
   (define msgs (gui-state-queue st))
   (set-gui-state-queue! st '())
   (reverse msgs)))

(define-syntax with-parent-edit
  (syntax-rules ()
    [(_ st body ...)
     (let ([the-ed (gui-state-parent-ed st)])
       (let ([was (send the-ed is-locked?)])
         (when was (send the-ed lock #f))
         (dynamic-wind void
                       (λ () body ...)
                       (λ () (when was (send the-ed lock #t))))))]))

(define (insert-snip! ed snip pos)
  (with-edit-sequence
   ed
   (send ed insert snip pos)
   (send ed insert "\n" (add1 pos))))

(define (add-message-snip! st msg [busy? #f] [name #f] [scroll? #t])
  (with-parent-edit
   st
   (define ed (gui-state-parent-ed st))
   (define pos (send ed last-position))
   (define snip (make-message-snip msg busy? name (gui-state-canvas st)))
   (insert-snip! ed snip pos)
   (when scroll? (scroll-to-bottom! st))
   snip))

(define (make-message-snip msg [busy? #f] [name #f] [canvas #f])
  (define snip
    (make-object chat-snip% (Msg-role msg) msg name busy? canvas))
  (send snip finalize! msg)
  snip)

(define (insert-message-snip-raw! st msg pos)
  (define ed (gui-state-parent-ed st))
  (define snip (make-message-snip msg #f #f (gui-state-canvas st)))
  (insert-snip! ed snip pos)
  snip)

;; Follow when near the bottom. During streaming the caller
;; (handle-events! chunk branch) only marks scrolled? when the stream
;; bubble was at the bottom before append-chunk! and its height
;; changed, so a scrolled-up view is not yanked. First chunk still
;; scrolls: stream-snip is #f inside add-message-snip!.
(define (scroll-to-bottom! st [force? #f])
  (define ed (gui-state-parent-ed st))
  (when (and (not (getenv "NO_AUTOSCROLL"))
             (or force? (at-bottom? ed)))
    (send ed scroll-to-position (send ed last-position))))

(define (at-bottom? ed [threshold 48])
  (define last-snip
    (and (> (send ed last-position) 0)
         (send ed find-snip (sub1 (send ed last-position)) 'before)))
  (define admin (send ed get-admin))
  (and last-snip admin
       (let ([vy (box 0.0)] [vh (box 0.0)] [by (box 0.0)])
         (send admin get-view #f vy #f vh)
         (send ed get-snip-location last-snip #f by #t)
         (>= (+ (unbox vy) (unbox vh)) (- (unbox by) threshold)))))

(define (set-status-text! st s)
  (send (gui-state-frame st) set-status-text s))

(define (history-prefix? before h)
  (and (<= (length before) (length h))
       (andmap eq? before (take h (length before)))))

(define (report-event-error! st e)
  (eprintf "chat-gui: event error: ~a\n" (exn-message e)))

(define (make-chatter-wrapper st base-chatter gen)
  (λ (i s o)
    (define silent? (internal-chat? st i))
    (update-chat-silent! st gen silent?)
    (when (chat-debug?)
      (eprintf "WRAPPER i=~a hist-len=~a box-len=~a gen=~a silent=~a\n"
               (object-name i)
               (length (current-history))
               (length (unbox (gui-state-shared-hist st)))
               gen silent?))
    (define before
      (if (ToolResult? i)
          (append (current-history) (ToolResult-result i))
          (current-history)))
    (unless silent? (enqueue! st (list 'chat-start gen before)))
    (define m
      (with-handlers
          ([exn? (λ (e)
                   (unless silent? (enqueue! st (list 'chat-abort gen)))
                   (raise e))])
        (base-chatter i s o)))
    (when (chat-debug?)
      (define txt (msg-content-text m))
      (eprintf "BASE DONE content-len=~a tools=~a\n"
               (string-length txt)
               (length (Msg-tool-calls m))))
    (define h (current-history))
    (define stale? (or (gui-state-disposed? st)
                       (not (= gen (hist-generation st)))))
    (unless (or stale? silent?)
      (hist-push! st gen))
    (define added
      (if (and (not stale?) (history-prefix? before h))
          (drop h (length before))
          '()))
    (define extra
      (cond
        [(and (User? i) (not (gui-state-pending-send st)))
         (if (> (length added) 1) (drop-right added 1) added)]
        [(User? i) '()]
        [(and (ToolResult? i) (> (length added) 1)) (drop-right added 1)]
        [else '()]))
    (unless (or stale? silent?)
      (enqueue! st (list 'chat-end gen extra m before h)))
    (update-chat-silent! st gen silent?)
    m))

(define (gui-stream-fn st gen)
  (λ (s type)
    (unless (unbox (gui-state-chat-silent-state st))
      (when (chat-debug?)
        (eprintf "CHUNK FN ~a gen=~a\n" type gen))
      (enqueue! st (list 'chunk gen s type)))))

(define (non-empty-string s)
  (and (string? s) (not (string=? s "")) s))

(define (gui-model-name)
  (non-empty-string (current-model)))

(define (blank-string? s)
  (and (string? s)
       (for/and ([c (in-string s)])
         (char-whitespace? c))))

(define (set-history-actions-enabled! st enabled)
  (for ([item (in-list (gui-state-history-menu-items st))])
    (send item enable enabled)))

(define (event-gen-current? st gen)
  (and (number? gen) (= gen (hist-generation st))))

(define (abort-stream! st)
  (define stream-snip (gui-state-stream-snip st))
  (when stream-snip
    (send stream-snip abort!)
    (set-gui-state-stream-snip! st #f)))

(define (insert-chat-end-bubbles! st msgs final-msg)
  (define stream-snip (gui-state-stream-snip st))
  (when stream-snip
    (send stream-snip finalize! final-msg)
    (send stream-snip set-busy! #f))
  (when (pair? msgs)
    (if stream-snip
        (with-parent-edit
         st
         ;; Each insert occupies snip + newline: 2 positions.
         (let loop ([pos (gui-state-bubble-pos st)] [rest msgs])
           (when (pair? rest)
             (insert-message-snip-raw! st (car rest) pos)
             (loop (+ pos 2) (cdr rest)))))
        (for ([m (in-list msgs)])
          (add-message-snip! st m))))
  (when (and (not stream-snip)
             (or (not (string=? (msg-content-text final-msg) ""))
                 (not (null? (Msg-tool-calls final-msg)))
                 (msg-has-image? final-msg)))
    (add-message-snip! st final-msg #f (gui-model-name)))
  (set-gui-state-stream-snip! st #f))

;; Render history added since last render (e.g. tool results) before next stream.
(define (sync-rendered-history! st before)
  (define rendered (gui-state-rendered-hist st))
  (when (and (not (equal? rendered before))
             (history-prefix? rendered before))
    (for ([m (in-list (drop before (length rendered)))])
      (add-message-snip! st m))
    (set-gui-state-rendered-hist! st before)))

;; Incremental iff rendered extends before and the unrendered suffix
;; is msgs + final-msg; else full rerender.
(define (chat-end-incremental? st msgs final-msg before h)
  (define rendered (gui-state-rendered-hist st))
  (and (history-prefix? before h)
       (history-prefix? rendered h)
       (history-prefix? before rendered)
       (equal? (drop h (length rendered)) (append msgs (list final-msg)))))

(define (handle-chat-end! st gen msgs final-msg before h)
  (when (event-gen-current? st gen)
    (when (chat-debug?)
      (eprintf "CHAT-END nmsgs=~a content=~s tools=~a\n"
               (length msgs) (msg-content-text final-msg)
               (length (Msg-tool-calls final-msg))))
    (if (chat-end-incremental? st msgs final-msg before h)
        (begin
          (insert-chat-end-bubbles! st msgs final-msg)
          (set-gui-state-rendered-hist! st h))
        (begin
          (abort-stream! st)
          (rerender-history! st h)))))

(define (replace-input-text! st text)
  (define ied (gui-state-input-ed st))
  (with-edit-sequence
   ied
   (send ied delete 0 (send ied last-position))
   (when (and (string? text) (not (string=? text "")))
     (send ied insert text (send ied last-position)))))

(define (turn-error-message result)
  (cond
    [(and (pair? result) (eq? (car result) 'error)) (cdr result)]
    [else #f]))

(define (show-error-bubble! st error-message)
  (when error-message
    (add-message-snip! st (make-msg "system" (string-append "⚠ " error-message)))))

(define-syntax guarded-status!
  (syntax-rules ()
    [(_ st body ...)
     (with-handlers ([exn? (λ (e) (set-status-text! st (exn-message e)))])
       body ...)]))

(define (restore-history! st history [error-message #f])
  (current-history history)
  (rerender-history! st history)
  (show-error-bubble! st error-message))

(define (rollback-pending-send! st p [error-message #f])
  (define before (pending-send-history p))
  (define ied (gui-state-input-ed st))
  (define current (unbox (gui-state-shared-hist st)))
  (if (equal? current before)
      (begin
        (current-history before)
        (hist-push! st)
        (rerender-history! st before)
        (replace-input-text! st (pending-send-text p))
        (for ([img (in-list (pending-send-images p))])
          (send ied
                insert
                (make-object image-snip%
                  (make-object bitmap% (open-input-bytes (Image-data img))))
                (send ied last-position)))
        (show-error-bubble! st error-message))
      (restore-history! st current error-message)))

(define (shutdown-chat-custodian! st)
  (define cust (gui-state-chat-custodian st))
  (set-gui-state-chat-custodian! st #f)
  (when cust
    (custodian-shutdown-all cust)))

(define (handle-turn-end! st gen result)
  (define turn-gen (gui-state-turn-gen st))
  (define valid?
    (cond
      [(not gen) (not turn-gen)]
      [(and turn-gen (not (= gen turn-gen))) #f]
      [else (event-gen-current? st gen)]))
  (when valid?
    (define real-turn? (and turn-gen (or (not gen) (= gen turn-gen))))
    (define error-message (turn-error-message result))
    (abort-stream! st)
    (set-gui-state-busy?! st #f)
    (set-gui-state-chat-thread! st #f)
    (shutdown-chat-custodian! st)
    (set-gui-state-turn-gen! st #f)
    (set-history-actions-enabled! st #t)
    (define p (gui-state-pending-send st))
    (set-gui-state-pending-send! st #f)
    (cond
      [(or error-message (eq? result 'stopped))
       (if (not gen)
           (show-error-bubble! st error-message)
           (if p
               (rollback-pending-send! st p error-message)
               (restore-history!
                st (unbox (gui-state-shared-hist st)) error-message)))
       (set-status-text! st (if error-message "error" "stopped"))]
      [else
       (when real-turn?
         (let ([current (unbox (gui-state-shared-hist st))])
           (unless (equal? current (gui-state-rendered-hist st))
             (rerender-history! st current))))
       (set-status-text! st "ready")])
    (send (gui-state-input-canvas st) focus)))

(define (handle-events! st [evs (drain! st)])
  (when (not (gui-state-disposed? st))
    (define scrolled? #f)
    (for ([ev (in-list evs)])
      (with-handlers ([exn? (λ (e) (report-event-error! st e))])
        (match ev
          [(list 'chat-start gen before)
           (when (event-gen-current? st gen)
             (abort-stream! st)
             (sync-rendered-history! st before))]
          [(list 'chunk gen s type)
           (when (event-gen-current? st gen)
             (when (not (gui-state-stream-snip st))
               (unless (blank-string? s)
                 (set-gui-state-bubble-pos! st (send (gui-state-parent-ed st) last-position))
                 (set-gui-state-stream-snip!
                  st
                  (add-message-snip! st (make-assistant "") #t (gui-model-name)))))
             (define snip (gui-state-stream-snip st))
             (when snip
               ;; Scroll after the batch only if the bubble was at the
               ;; bottom before this chunk and grew/shrank: a chunk that
               ;; stays on the same line must not yank the view.
               (define was-at-bottom? (at-bottom? (gui-state-parent-ed st)))
               (define h-before (hash-ref (send snip layout-info) 'total-h))
               (send snip append-chunk! s type)
               (when (and was-at-bottom?
                          (not (= h-before
                                  (hash-ref (send snip layout-info) 'total-h))))
                 (set! scrolled? #t))))]
          [(list 'chat-abort gen)
           (when (event-gen-current? st gen)
             (abort-stream! st))]
          [(list 'chat-end gen msgs final-msg before h)
           (handle-chat-end! st gen msgs final-msg before h)]
          [(list 'turn-end gen result)
           (handle-turn-end! st gen result)]
          [(list 'shell-confirm gen cmd desc)
           (when (event-gen-current? st gen)
             (set-status-text! st (format "shell command rejected by GUI: ~a" cmd)))]
          [(list 'tool-status gen text)
           (when (event-gen-current? st gen)
             (set-status-text! st text))]
          [else (void)])))
    (when scrolled?
      (scroll-to-bottom! st))))

(define (make-gui-shell-confirm st [gen (gui-state-hist-gen st)])
  (λ (cmd desc)
    (enqueue! st (list 'shell-confirm gen cmd desc))
    #f))

(define (make-gui-status-port st [gen (gui-state-hist-gen st)])
  (make-output-port
   #f always-evt
   (λ (bytes start end flush? enable-break?)
     (define raw (subbytes bytes start end))
     (define text
       (with-handlers ([exn? (λ (e) (bytes->string/latin-1 raw))])
         (bytes->string/utf-8 raw)))
     (enqueue! st (list 'tool-status gen text))
     (- end start))
   void))

(define (run-turn! st thunk)
  (unless (or (gui-state-disposed? st) (gui-state-busy? st))
    (hist-pull! st)
    (hist-bump! st)
    (define gen (hist-generation st))
    (define initial-history (current-history))
    (define cust (make-custodian))
    (define status-port (make-gui-status-port st gen))
    (set-gui-state-busy?! st #t)
    (set-gui-state-turn-gen! st gen)
    (set-gui-state-chat-custodian! st cust)
    (set-history-actions-enabled! st #f)
    (set-status-text! st "thinking...")
    (define th
      (parameterize ([current-custodian cust])
        (thread
         (λ ()
           (define result
             (with-handlers ([exn:break? (λ (e) 'stopped)]
                             [exn? (λ (e) (cons 'error (exn-message e)))])
               (call-with-continuation-prompt
                (λ ()
                  (parameterize
                   ([current-history initial-history]
                    [current-interactive-chatter
                     (make-chatter-wrapper st (current-interactive-chatter) gen)]
                    [current-streaming (λ () (gui-stream-fn st gen))]
                    [current-shell-confirm (make-gui-shell-confirm st gen)]
                    [current-output-port status-port])
                   (thunk)
                  (when (and (not (gui-state-disposed? st))
                             (= gen (hist-generation st)))
                    (hist-push! st gen)))
                  'ok)
                break-prompt-tag
                (λ (cc) 'stopped))))
           (when (chat-debug?)
             (eprintf "RESULT: ~a\n" result))
           (enqueue! st (list 'turn-end gen result))))))
    (set-gui-state-chat-thread! st th)))

(define (dispose! st)
  (unless (gui-state-disposed? st)
    (set-gui-state-disposed?! st #t)
    (define timer (gui-state-tick-timer st))
    (when timer
      (send timer stop))
    (define th (gui-state-chat-thread st))
    (define cust (gui-state-chat-custodian st))
    (set-gui-state-chat-thread! st #f)
    (set-gui-state-chat-custodian! st #f)
    (set-gui-state-turn-gen! st #f)
    (set-gui-state-pending-send! st #f)
    (set-gui-state-busy?! st #f)
    (abort-stream! st)
    (when th
      (break-thread th))
    (when cust
      (custodian-shutdown-all cust))
    (let loop ([n 20])
      (when (and th (thread-running? th) (positive? n))
        (sleep 0.01)
        (yield)
        (loop (sub1 n))))
    (drain! st)
    (send (gui-state-frame st) show #f)))

(define (close! st)
  (dispose! st))

;; Send on non-blank text or images; text is kept verbatim.
(define (do-send! st)
  (unless (or (gui-state-busy? st) (gui-state-disposed? st))
    (hist-pull! st)
    (define ied (gui-state-input-ed st))
    (define-values (imgs text) (input-content ied))
    (when (or (not (blank-string? text)) (pair? imgs))
      (define history-before (current-history))
      (define content
        (cond
          [(null? imgs) text]
          [(blank-string? text) imgs]
          [else (append imgs (list text))]))
      (define user-msg (make-user content))
      (define p (pending-send history-before user-msg text imgs))
      (define added? #f)
      (with-handlers
          ([exn? (λ (e)
                   (when added?
                     (rollback-pending-send! st p (exn-message e)))
                   (set-gui-state-pending-send! st #f)
                   (set-status-text! st (format "send failed: ~a" (exn-message e))))])
        (add-message-snip! st user-msg)
        (set! added? #t)
        (set-gui-state-pending-send! st p)
        (set-gui-state-rendered-hist! st (append history-before (list user-msg)))
        (replace-input-text! st "")
        (run-turn! st
                   (λ ()
                     (chat (User #f user-msg))
                     (execute-loop)))))))

(define (do-stop! st)
  (define th (gui-state-chat-thread st))
  (define gen (or (gui-state-turn-gen st) (hist-generation st)))
  (when (or th (gui-state-busy? st))
    (when th
      (break-thread th))
    (handle-turn-end! st gen 'stopped)
    (hist-bump! st)
    (set-gui-state-chat-thread! st #f)))

(define (do-continue! st)
  (unless (or (gui-state-busy? st) (gui-state-disposed? st))
    (run-turn! st
               (λ ()
                 (chat (Continue))
                 (execute-loop)))))

(define (rerender-history! st [history (current-history)])
  (unless (gui-state-disposed? st)
    (current-history history)
    (with-parent-edit
     st
     (define ed (gui-state-parent-ed st))
     (with-edit-sequence
      ed
      (send ed delete 0 (send ed last-position)))
     (set-gui-state-stream-snip! st #f)
     (for ([msg (in-list history)])
       (add-message-snip! st msg #f #f #f))
     (scroll-to-bottom! st #t)
     (set-gui-state-rendered-hist! st history))))

(define (do-clear! st)
  (unless (or (gui-state-busy? st) (gui-state-disposed? st))
    (guarded-status!
     st
     (clear)
     (hist-push! st)
     (rerender-history! st '())
     (set-status-text! st "cleared"))))

(define (structural-undo-history history)
  (define idx
    (let loop ([i (sub1 (length history))])
      (cond
        [(negative? i) #f]
        [(string=? (Msg-role (list-ref history i)) "user") i]
        [else (loop (sub1 i))])))
  (and idx (take history idx)))

(define (do-undo! st)
  (unless (or (gui-state-busy? st) (gui-state-disposed? st))
    (define before (current-history))
    (define after (structural-undo-history before))
    (if (not after)
        (set-status-text! st "nothing to undo")
        (guarded-status!
         st
         (current-history after)
         (hist-push! st)
         (rerender-history! st after)
         (set-status-text! st "undone")))))

(define (input-content ied)
  (let loop ([s (send ied find-snip 0 'after)] [imgs '()] [txt ""])
    (cond
      [(not s) (values (reverse imgs) txt)]
      [(is-a? s image-snip%)
       (define b (open-output-bytes))
       (send (send s get-bitmap) save-file b 'jpeg)
       (loop (send s next) (cons (Image (get-output-bytes b)) imgs) txt)]
      [else
       (loop (send s next) imgs
             (string-append txt (send s get-text 0 (send ied last-position) #f)))])))


(define input-ed%
  (class text%
    (super-new)
    (send this auto-wrap #t)
    (define st #f)
    (define right-down? #f)
    (define right-dragging? #f)
    (define right-down-x 0)
    (define right-down-y 0)
    (define/public (set-st! s) (set! st s))
    (define/private (event-x event) (send event get-x))
    (define/private (event-y event) (send event get-y))
    (define/private (right-down-event? event) (send event button-down? 'right))
    (define/private (right-up-event? event) (send event button-up? 'right))
    (define/private (note-right-motion! event)
      (when right-down?
        (when (or right-dragging? (send event dragging?)
                  (drag-past-threshold? (event-x event) (event-y event)
                                        right-down-x right-down-y))
          (set! right-dragging? #t))))
    (define/public (try-paste-clipboard!)
      (if (or (gui-state-busy? st) (gui-state-disposed? st))
          #t
          (begin (send this paste) #t)))
    (define/private (show-input-menu! event)
      (let ()
        (define pm (make-object popup-menu%))
        (append-editor-operation-menu-items pm #t)
        (new separator-menu-item% [parent pm])
        (new menu-item% [parent pm] [label "Clear"]
             [callback (λ (i e)
                         (with-edit-sequence
                          this
                          (send this delete 0 (send this last-position)))
                         (send this set-modified #f))])
        (new separator-menu-item% [parent pm])
        (append-editor-font-menu-items pm)
        (define c (and st (gui-state-input-canvas st)))
        (when c
          (send c popup-menu pm (event-x event) (event-y event)))))
    (define/override (on-event event)
      (cond
        [(right-down-event? event)
         (set! right-down? #t)
         (set! right-dragging? #f)
         (set! right-down-x (event-x event))
         (set! right-down-y (event-y event))]
        [right-down? (note-right-motion! event)])
      (super on-event event)
      (when (right-up-event? event)
        (note-right-motion! event)
        (define click? (not right-dragging?))
        (set! right-down? #f)
        (set! right-dragging? #f)
        (when click? (show-input-menu! event))))))

(define (env-model-name)
  (or (gui-model-name)
      (non-empty-string (Options-model (default-chatter-options)))))

(define (build-menu! st)
  (define mb (new menu-bar% [parent (gui-state-frame st)]))
  (define m-file (new menu% [label "File"] [parent mb]))
  (define open-item
    (new menu-item% [parent m-file] [label "Open History..."]
         [callback (λ (i e)
                     (unless (gui-state-busy? st)
                       (define p (get-file))
                       (when p
                         (guarded-status!
                          st
                          (load-history (path->string p))
                          (hist-push! st)
                          (rerender-history! st)))))]))
  (define (save-history-callback! i e)
    (unless (gui-state-busy? st)
      (define p (put-file))
      (when p
        (guarded-status!
         st
         (save-history (path->string p))
         (set-status-text! st "saved")))))
  (define save-item
    (new menu-item% [parent m-file] [label "Save History..."]
         [callback save-history-callback!]))
  (new separator-menu-item% [parent m-file])
  (new menu-item% [parent m-file] [label "Quit"]
       [callback (λ (i e) (dispose! st))])

  (define (target-ed)
    (send (gui-state-frame st) get-edit-target-object))
  (define (edit-op! op)
    (λ (i e)
      (define ed (target-ed))
      (when ed (op ed))))
  (define m-edit (new menu% [label "Edit"] [parent mb]))
  (new menu-item% [parent m-edit] [label "Undo"] [shortcut #\z]
       [callback (edit-op! gui-undo)])
  (new menu-item% [parent m-edit] [label "Copy"] [shortcut #\c]
       [callback (edit-op! gui-copy)])
  (new menu-item% [parent m-edit] [label "Cut"] [shortcut #\x]
       [callback (edit-op! gui-cut)])
  (new menu-item% [parent m-edit] [label "Paste"] [shortcut #\v]
       [callback (λ (i e)
                   (define ed (target-ed))
                   (cond
                     [(not ed) (void)]
                     [(is-a? ed input-ed%)
                      (unless (send ed try-paste-clipboard!) (gui-paste ed))]
                     [else (gui-paste ed)]))])
  (new menu-item% [parent m-edit] [label "Select All"] [shortcut #\a]
       [callback (edit-op! gui-select-all)])

  (define m-chat (new menu% [label "Chat"] [parent mb]))
  (new menu-item% [parent m-chat] [label "Send"] [callback (λ (i e) (do-send! st))])
  (new menu-item% [parent m-chat] [label "Stop"] [callback (λ (i e) (do-stop! st))])
  (new separator-menu-item% [parent m-chat])
  (new menu-item% [parent m-chat] [label "Continue"] [callback (λ (i e) (do-continue! st))])
  (define undo-item
    (new menu-item% [parent m-chat] [label "Undo Last Turn"] [callback (λ (i e) (do-undo! st))]))
  (define clear-item
    (new menu-item% [parent m-chat] [label "Clear"] [callback (λ (i e) (do-clear! st))]))
  (set-gui-state-history-menu-items! st (list open-item save-item undo-item clear-item)))

(define (make-chat-gui!)
  (define st-box (box #f))
  ;; Closing the window disposes synchronously; the tick's is-shown?
  ;; check is only a fallback for programmatic hides.
  (define chat-frame%
    (class frame%
      (define/augment (on-close)
        (define s (unbox st-box))
        (when s (dispose! s))
        (inner (void) on-close))
      (super-new)))
  (define f
    (new chat-frame% [label "rkt-llm-chat"] [width 900] [height 700]))
  (send f create-status-line)

  (define vp (new panel:vertical-dragable% [parent f]))

  (define parent-ed (make-object chat-parent-ed%))
  (send parent-ed auto-wrap #t)
  (send parent-ed lock #t)

  (define canvas
    (new editor-canvas% [parent vp]
         [editor parent-ed]
         [style '(no-border auto-vscroll hide-hscroll)]
         [stretchable-width #t]
         [stretchable-height #t]))

  ;; Input area (input canvas + button row) as one child of the
  ;; dragable panel, so dragging the divider resizes it together.
  (define input-panel (new vertical-panel% [parent vp]
                           [stretchable-height #f]))
  (define input-ed (make-object input-ed%))
  (send input-ed set-max-undo-history 100)
  (define input-canvas
    (new editor-canvas% [parent input-panel]
         [editor input-ed]
         [style '(auto-vscroll hide-hscroll)]
         [min-height 88]
         [stretchable-width #t]
         [stretchable-height #t]))

  ;; Positional: see gui-state field order above.
  (define st
    (gui-state f canvas parent-ed input-ed
               '() (make-semaphore 1)
               #f #f 0 #f
               (box (current-history))
               input-canvas
               0 (make-semaphore 1)
               #f #f '()
               #f #f (box #f) #f '()))
  (send input-ed set-st! st)
  (set-box! st-box st)

  (define btn-row (new horizontal-panel% [parent input-panel]
                       [alignment '(right center)]
                       [spacing 4]
                       [stretchable-height #f]))
  (new button% [parent btn-row] [label "Send"]
       [callback (λ (b e) (do-send! st))])
  (new button% [parent btn-row] [label "Stop"]
       [callback (λ (b e) (do-stop! st))])
  (send vp set-percentages '(4/5 1/5))

  (build-menu! st)

  (hist-push! st)
  (rerender-history! st)

  (define tick-count 0)
  (define tick-timer
    (let ([tick
         (λ ()
           (with-handlers ([exn? (λ (e)
                                   (when (chat-debug?)
                                     (eprintf "TICK ERR: ~a\n" e)))])
             (when (chat-debug?)
               (set! tick-count (add1 tick-count)))
             (when (not (gui-state-disposed? st))
               (if (not (send f is-shown?))
                   (dispose! st)
                   (let ()
                     (hist-pull! st)
                     (define evs (drain! st))
                     (when (and (chat-debug?) (pair? evs))
                       (eprintf "TICK ~a EV: ~a\n" tick-count (map car evs)))
                     (handle-events! st evs)
                     (define th (gui-state-chat-thread st))
                     (when (and (gui-state-busy? st) th
                                (not (thread-running? th)))
                       (handle-turn-end! st (gui-state-turn-gen st) 'stopped)))))))])
      (define timer (new timer% [notify-callback tick] [interval 50]))
      (set-gui-state-tick-timer! st timer)
      timer))

  (send f show #t)
  (send input-canvas focus)
  (when (chat-debug?)
    (sleep 1)
    (define (dbg-sz o)
      (call-with-values (λ () (send o get-size)) (λ (a b) (list a b))))
    (eprintf "frame=~a canvas=~a input=~a row=~a\n"
             (dbg-sz f) (dbg-sz canvas) (dbg-sz input-canvas) (dbg-sz btn-row)))
  st)

(define (chat-gui)
  (make-chat-gui!))

(module+ main
  (require racket/cmdline)

  (define host "localhost")
  (define port 9931)
  (define model #f)
  (define token #f)
  (define load-file #f)
  (define tools? #f)

  (define (parse-port s)
    (define n (string->number s))
    (if (and (exact-integer? n) (<= 1 n 65535))
        n
        (raise-user-error 'chat-gui "invalid --port ~s (expected 1-65535)" s)))

  (command-line
    #:program "chat-gui"
    #:once-each
    [("--host") value "endpoint host (default: localhost)" (set! host value)]
    [("--port") value "endpoint port (1-65535, default: 9931)" (set! port (parse-port value))]
    [("--model") value "model name" (set! model value)]
    [("--token") value "authorization token" (set! token value)]
    [("--load") value "load a saved history before opening the GUI" (set! load-file value)]
    [("--tools") "enable agent tools (shell commands are auto-rejected in GUI: no confirmation dialog)" (set! tools? #t)]
    #:args ()
    (use-endpoint #:host host #:port port
                  #:model (or model (env-model-name) "default_model"))
    (when token
      (use-authorization-token token))
    (when tools?
      (current-tools (agent-tools))
      (current-shell-confirm (λ (cmd desc) #f)))
    (when load-file
      (with-handlers ([exn? (λ (e)
                              (eprintf "chat-gui: cannot load ~a: ~a\n"
                                       load-file (exn-message e))
                              (exit 1))])
        (load-history load-file)))
    (chat-gui)))

(module+ test
  (require rackunit
           framework
           rkt-llm-cli)

  ;; yield pumps the GUI event loop (sleep does not fire timer%).
  (define (pump [secs 0.3])
    (let loop ([n (inexact->exact (round (* secs 20)))])
      (unless (zero? n)
        (yield)
        (sleep 0.05)
        (loop (sub1 n)))))
  (define (wait-for pred [tries 80])
    (let loop ([n tries])
      (cond
        [(pred) #t]
        [(zero? n) #f]
        [else (yield) (sleep 0.05) (loop (sub1 n))])))

  ;; compact-context requires <summary>/<outline> tags in the reply.
  (define (tagged-reply user-msg body)
    (define tag
      (if (string-contains? (msg-content-text user-msg) "outliner")
          "outline"
          "summary"))
    (format "<~a>~a</~a>" tag body tag))

  ;; (position . chat-snip) for every bubble, in editor order.
  (define (chat-snips-with-positions st)
    (let loop ([snip (send (gui-state-parent-ed st) find-snip 0 'after)] [pos 0] [acc '()])
      (cond
        [(not snip) (reverse acc)]
        [(is-a? snip chat-snip%)
         (loop (send snip next) (+ pos 1) (cons (cons pos snip) acc))]
        [else (loop (send snip next) (+ pos 1) acc)])))
  (define (bubble-texts st)
    (map (λ (p) (send (cdr p) full-text)) (chat-snips-with-positions st)))
  (define (bubble-snips st) (map cdr (chat-snips-with-positions st)))
  (define (bubble-positions st) (map car (chat-snips-with-positions st)))

  (test-case "chat-end without a stream bubble still shows tool results"
    (current-history '())
    (current-tools '())
    (define st (chat-gui))
    (handle-events!
     st
     (list (list 'chat-end (hist-generation st)
                 (list (make-tool "result-one" "1") (make-tool "result-two" "2"))
                 (make-assistant "done")
                 (current-history)
                 (list (make-tool "result-one" "1") (make-tool "result-two" "2")
                       (make-assistant "done")))))
    (check-equal? (bubble-texts st) '("result-one" "result-two" "done"))
    (check-equal? (bubble-positions st) '(0 2 4))
    (dispose! st))

  (test-case "chat-end with a stream bubble inserts tool results before it"
    (current-history '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (handle-events!
     st
     (list (list 'chat-start gen (current-history))
           (list 'chunk gen "streamed" 'content)
           (list 'chat-end gen (list (make-tool "r1" "1") (make-tool "r2" "2"))
                 (make-assistant "streamed")
                 (current-history)
                 (list (make-tool "r1" "1") (make-tool "r2" "2")
                       (make-assistant "streamed")))))
    (check-equal? (bubble-texts st) '("r1" "r2" "streamed"))
    (check-equal? (bubble-positions st) '(0 2 4))
    (check-false (gui-state-stream-snip st))
    (dispose! st))

  (test-case "turn-end and chat-abort abort the streaming bubble"
    (current-history '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (handle-events!
     st
     (list (list 'chat-start gen (current-history))
           (list 'chunk gen "partial" 'content)
           (list 'turn-end gen (cons 'error "boom"))))
    (check-false (gui-state-stream-snip st))
    (check-false (gui-state-busy? st))
    (check-equal? (bubble-texts st) (list "⚠ boom"))
    (handle-events!
     st
     (list (list 'chat-start gen (current-history))
           (list 'chunk gen "partial2" 'content)
           (list 'chat-abort gen)))
    (check-false (gui-state-stream-snip st))
    (check-true (and (member "partial2" (bubble-texts st)) #t))
    (dispose! st))

  (test-case "stale-generation chunks are dropped"
    (current-history '())
    (define st (chat-gui))
    (handle-events! st (list (list 'chunk 999 "stale" 'content)))
    (check-false (gui-state-stream-snip st))
    (check-equal? (bubble-texts st) '())
    (dispose! st))

  (test-case "clear is refused while busy; clear works when idle"
    (define gate (make-semaphore 0))
    (current-history (list (make-user "old")))
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (semaphore-wait gate)
       (s "new-reply" 'content)
       (define resp (make-assistant "new-reply"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (pump 0.3)
    (send (gui-state-input-ed st) insert "new")
    (do-send! st)
    (pump 0.3) ; chat thread reaches the gate
    (check-true (gui-state-busy? st))
    (define gen-before (hist-generation st))
    (do-clear! st)
    (check-equal? (hist-generation st) gen-before) ; refused: no mutation
    (check-equal? (bubble-texts st) '("old" "new"))
    (semaphore-post gate)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.3)
    (check-equal? (bubble-texts st) '("old" "new" "new-reply"))
    (do-clear! st)
    (pump 0.1)
    (check-equal? (bubble-texts st) '())
    (check-true (> (hist-generation st) gen-before))
    (dispose! st))

  (test-case "scroll-to-bottom! does not yank a scrolled-up view"
    (current-history (for/list ([i (in-range 6)]) (make-assistant (format "history ~a" i))))
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (handle-events! st (list (list 'chunk gen "first\n" 'content)))
    (pump 0.2)
    (define ed (gui-state-parent-ed st))
    (send ed scroll-to-position 0)
    (pump 0.2)
    (define (stream-y)
      (define ty (box 0.0))
      (send ed get-snip-location (gui-state-stream-snip st) #f ty)
      (unbox ty))
    (define y-before (stream-y))
    (handle-events! st (list (list 'chunk gen "second\n" 'content)))
    (pump 0.2)
    (check-true (and (gui-state-stream-snip st) #t))
    (check-equal? (stream-y) y-before)
    (dispose! st))

  (test-case "chat-end incremental when rendered runs ahead by an optimistic user"
    (current-history '())
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (define user-msg (make-user "hello"))
    (define resp (make-assistant "reply"))
    ;; Simulate do-send!: user bubble rendered, rendered-hist ahead of `before`.
    (add-message-snip! st user-msg)
    (set-gui-state-rendered-hist! st (list user-msg))
    (handle-events! st (list (list 'chunk gen "reply" 'content)))
    (define stream (gui-state-stream-snip st))
    (check-true (and stream #t))
    (handle-events!
     st
     (list (list 'chat-end gen '() resp '() (list user-msg resp))))
    (check-false (gui-state-stream-snip st))
    (check-equal? (bubble-texts st) '("hello" "reply"))
    (check-equal? (bubble-positions st) '(0 2))
    ;; The stream bubble itself was finalized, not replaced by a rerender.
    (check-eq? (last (bubble-snips st)) stream)
    (check-equal? (gui-state-rendered-hist st) (list user-msg resp))
    (dispose! st))

  (test-case "do-send! finalizes the stream bubble in place (no full rerender)"
    (define gate (make-semaphore 0))
    (current-history '())
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (s "reply" 'content)
       (semaphore-wait gate)
       (define resp (make-assistant "reply"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "hello")
    (do-send! st)
    (check-true (wait-for (λ () (gui-state-stream-snip st))))
    (define stream (gui-state-stream-snip st))
    (semaphore-post gate)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.3)
    (check-equal? (bubble-texts st) '("hello" "reply"))
    (check-equal? (bubble-positions st) '(0 2))
    (check-eq? (last (bubble-snips st)) stream)
    (check-false (gui-state-stream-snip st))
    (dispose! st))

  (test-case "rerender-history! rebuilds many messages in order"
    (define history
      (for/list ([i (in-range 30)])
        (if (even? i) (make-user (format "user-~a" i))
            (make-assistant (format "assistant-~a" i)))))
    (current-history history)
    (define st (chat-gui))
    (rerender-history! st history)
    (check-equal? (bubble-texts st)
                  (for/list ([i (in-range 30)])
                    (format "~a-~a" (if (even? i) "user" "assistant") i)))
    (check-equal? (bubble-positions st)
                  (for/list ([i (in-range 30)]) (* 2 i)))
    (check-equal? (gui-state-rendered-hist st) history)
    (dispose! st))

  (test-case "images-only send and verbatim text"
    (current-history '())
    (current-tools '())
    (define captured (box #f))
    (current-interactive-chatter
     (λ (i s o)
       (set-box! captured i)
       (define resp (make-assistant "ok"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (define ied (gui-state-input-ed st))
    (send ied insert (make-object image-snip% (make-object bitmap% 8 6))
          (send ied last-position))
    (do-send! st)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.2)
    (define content (Msg-content (User-msg (unbox captured))))
    (check-true (and (User? (unbox captured))
                     (pair? content)
                     (Image? (car content))
                     (null? (cdr content))
                     (let ([bm (make-object bitmap% (open-input-bytes (Image-data (car content))))])
                       (and (= 8 (send bm get-width))
                            (= 6 (send bm get-height))))))
    (send (gui-state-input-ed st) insert "  hello  ")
    (do-send! st)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.2)
    (check-true (and (User? (unbox captured))
                     (equal? (Msg-content (User-msg (unbox captured))) "  hello  ")))
    (dispose! st))

  (test-case "dispose! hides the frame without exiting"
    (current-history '())
    (define st (chat-gui))
    (dispose! st)
    (check-true (gui-state-disposed? st))
    (check-false (send (gui-state-frame st) is-shown?))
    (define st2 (chat-gui))
    (check-false (gui-state-disposed? st2))
    (close! st2)
    (check-true (gui-state-disposed? st2)))

  (test-case "closing the window disposes synchronously via on-close"
    (current-history '())
    (define st (chat-gui))
    (check-false (gui-state-disposed? st))
    (send (gui-state-frame st) on-close)
    (check-true (gui-state-disposed? st))
    (check-false (send (gui-state-frame st) is-shown?)))

  (test-case "stop immediately clears busy and drops late worker events"
    (define gate (make-semaphore 0))
    (current-history '())
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (semaphore-wait gate)
       (s "late-reply" 'content)
       (define resp (make-assistant "late-reply"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "go")
    (do-send! st)
    (pump 0.2)
    (check-true (gui-state-busy? st))
    (do-stop! st)
    (check-false (gui-state-busy? st))
    (check-false (gui-state-stream-snip st))
    (semaphore-post gate)
    (pump 0.3)
    (check-false (gui-state-busy? st))
    (check-false (and (member "late-reply" (bubble-texts st)) #t))
    (dispose! st))

  (test-case "dispose terminates a blocked worker"
    (define gate (make-semaphore 0))
    (current-history '())
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (semaphore-wait gate)
       (make-assistant "unreachable")))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "go")
    (do-send! st)
    (pump 0.2)
    (define th (gui-state-chat-thread st))
    (dispose! st)
    (check-true (gui-state-disposed? st))
    (check-false (and th (thread-running? th)))
    (semaphore-post gate)
    (pump 0.1))

  (test-case "undo removes a complete tool turn and handles short histories"
    (define u1 (make-user "one"))
    (define a1 (make-assistant "first"))
    (define u2 (make-user "two"))
    (define at (Msg "assistant" "" (list (ToolCall "read" "{}" "1")) #f #f))
    (define tr (make-tool "result" "1"))
    (define af (make-assistant "final"))
    (current-history (list u1 a1 u2 at tr af))
    (define st (chat-gui))
    (define gen (hist-generation st))
    (do-undo! st)
    (check-equal? (current-history) (list u1 a1))
    (check-true (> (hist-generation st) gen))
    (current-history (list u1 a1))
    (do-undo! st)
    (check-equal? (current-history) '())
    (define gen2 (hist-generation st))
    (do-undo! st)
    (check-equal? (hist-generation st) gen2)
    (dispose! st))

  (test-case "event errors are isolated and stale turn-end is ignored"
    (current-history '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (set-gui-state-busy?! st #t)
    (set-gui-state-turn-gen! st gen)
    (handle-events!
     st
     (list (list 'chat-end gen '() #f (current-history) (current-history))
           (list 'turn-end gen 'ok)))
    (check-false (gui-state-busy? st))
    (set-gui-state-busy?! st #t)
    (set-gui-state-turn-gen! st gen)
    (handle-events! st (list (list 'turn-end 999 'ok)))
    (check-true (gui-state-busy? st))
    (handle-events! st (list (list 'turn-end gen 'ok)))
    (check-false (gui-state-busy? st))
    (dispose! st))

  (test-case "failed send rolls back optimistic user and restores input"
    (current-history '())
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o) (error "boom")))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "hello")
    (send (gui-state-input-ed st)
          insert (make-object image-snip% (make-object bitmap% 4 4))
          (send (gui-state-input-ed st) last-position))
    (do-send! st)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.2)
    (check-equal? (current-history) '())
    (check-false (and (member "hello" (bubble-texts st)) #t))
    (check-equal? (send (gui-state-input-ed st) get-text 0 (send (gui-state-input-ed st) last-position) #f)
                  "hello.")
    (define-values (imgs txt) (input-content (gui-state-input-ed st)))
    (check-equal? (length imgs) 1)
    (check-equal? txt "hello")
    (dispose! st))

  (test-case "Continue replaces the old assistant bubble"
    (define u (make-user "hi"))
    (define a (make-assistant "hello"))
    (current-history (list u a))
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (define previous (last (current-history)))
       (define resp (make-assistant " world"))
       (define merged (merge-message previous resp))
       (current-history (append (drop-right (current-history) 1) (list merged)))
       merged))
    (define st (chat-gui))
    (do-continue! st)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.2)
    (check-equal? (bubble-texts st) '("hi" "hello world"))
    (dispose! st))

  (test-case "multiple chat-gui requests create independent windows"
    (current-history '())
    (define st1 (chat-gui))
    (define st2 (chat-gui))
    (check-false (eq? st1 st2))
    (dispose! st1)
    (check-false (gui-state-disposed? st2))
    (dispose! st2))

  (test-case "pasting clipboard images inserts image snips into the input"
    (current-history '())
    (define st (chat-gui))
    (send the-clipboard set-clipboard-bitmap
          (make-object bitmap% 6 4) (current-milliseconds))
    (define ied (gui-state-input-ed st))
    (check-true (send ied try-paste-clipboard!))
    (define-values (imgs txt) (input-content ied))
    (check-equal? (length imgs) 1)
    (check-equal? txt "")
    (set-gui-state-busy?! st #t)
    (check-true (send ied try-paste-clipboard!))
    (define-values (imgs2 txt2) (input-content ied))
    (check-equal? (length imgs2) 1)
    (check-equal? txt2 "")
    (set-gui-state-busy?! st #f)
    (dispose! st))

  (test-case "GUI shell confirmation denies without terminal stdin"
    (current-history '())
    (define st (chat-gui))
    (define confirm (make-gui-shell-confirm st))
    (check-false (confirm "echo unsafe" "test command"))
    (handle-events! st (drain! st))
    (check-false (gui-state-busy? st))
    (dispose! st))
  (test-case "compaction internal chats stay silent and final history is rendered"
    (define old-u (make-user "old"))
    (define old-a (make-assistant "old answer"))
    (current-history (list old-u old-a))
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (cond
         [(User? i)
          (define resp
            (make-assistant
             (tagged-reply (User-msg i) (make-string 100 #\x))))
          (current-history (append (current-history) (list (User-msg i) resp)))
          resp]
         [(Continue? i)
          (define resp (make-assistant "continued"))
          (current-history (append (current-history) (list resp)))
          resp]
         [else (error "unexpected interactive message")])))
    (define st (chat-gui))
    (run-turn! st (λ () (compact-context) (chat (Continue))))
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.3)
    (check-equal? (length (bubble-texts st)) (length (current-history)))
    (check-equal? (length (bubble-texts st)) 2)
    (check-false (and (member "old answer" (bubble-texts st)) #t))
    (check-true (and (member "continued" (bubble-texts st)) #t))
    (dispose! st))

  (test-case "input right drag is forwarded without a popup"
    (current-history '())
    (define st (chat-gui))
    (define input (gui-state-input-ed st))
    (define popups (box 0))
    (define mock-canvas
      (make-object
       (class object%
         (super-new)
         (define/public (popup-menu pm x y)
           (set-box! popups (add1 (unbox popups)))))))
    (set-gui-state-input-canvas! st mock-canvas)
    (define (mouse type x y [right? #f])
      (new mouse-event% [event-type type] [right-down right?] [x x] [y y]))
    (send input on-event (mouse 'right-down 10 10 #t))
    (send input on-event (mouse 'motion 30 30 #t))
    (send input on-event (mouse 'right-up 30 30))
    (check-equal? (unbox popups) 0)
    (send input on-event (mouse 'right-down 10 10 #t))
    (send input on-event (mouse 'right-up 10 10))
    (check-equal? (unbox popups) 1)
    (dispose! st))

  (test-case "a new turn rejects the previous turn's turn-end"
    (define gate (make-semaphore 0))
    (define calls (box 0))
    (current-history '())
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (define n (unbox calls))
       (set-box! calls (add1 n))
       (when (= n 1) (semaphore-wait gate))
       (define resp (make-assistant (format "reply-~a" n)))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "first")
    (do-send! st)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.1)
    (define old-gen (hist-generation st))
    (send (gui-state-input-ed st) insert "second")
    (do-send! st)
    (pump 0.2)
    (check-true (gui-state-busy? st))
    (check-true (and (gui-state-turn-gen st) #t))
    (handle-events! st (list (list 'turn-end old-gen 'ok)))
    (check-true (gui-state-busy? st))
    (semaphore-post gate)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (dispose! st))

  (test-case "busy Ctrl-V is handled as a refusal"
    (current-history '())
    (define st (chat-gui))
    (define input (gui-state-input-ed st))
    (send input insert "keep")
    (set-gui-state-busy?! st #t)
    (check-true (send input try-paste-clipboard!))
    (check-equal? (send input get-text 0 (send input last-position) #f) "keep")
    (set-gui-state-busy?! st #f)
    (dispose! st))

  (test-case "compaction completion publishes history without a following Continue"
    (current-history (list (make-user "old") (make-assistant "old answer")))
    (current-tools '())
    (current-interactive-chatter
     (λ (i s o)
       (define resp
         (make-assistant
          (tagged-reply (User-msg i) (make-string 100 #\y))))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (define st (chat-gui))
    (run-turn! st compact-context)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.3)
    (check-equal? (length (current-history)) 1)
    (check-equal? (length (bubble-texts st)) 1)
    (check-false (and (member "old answer" (bubble-texts st)) #t))
    (dispose! st))


  (test-case "unrendered tool results show before the next stream"
    ;; Agent loop: history grows with tool results between chats;
    ;; chat-start must render them before the next stream.
    (current-history (list (make-user "q") (make-assistant "a1")))
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (define tm (make-tool "tool-out" "1"))
    (current-history (append (current-history) (list tm)))
    (handle-events! st (list (list 'chat-start gen (current-history))))
    (handle-events! st (list (list 'chunk gen "streaming" 'content)))
    (check-equal? (bubble-texts st) '("q" "a1" "tool-out" "streaming"))
    (handle-events!
     st
     (list (list 'chat-end gen '() (make-assistant "a2")
                 (list (make-user "q") (make-assistant "a1") tm)
                 (list (make-user "q") (make-assistant "a1") tm (make-assistant "a2")))))
    (check-equal? (bubble-texts st) '("q" "a1" "tool-out" "a2"))
    (dispose! st))

  (test-case "tool results render before the streamed continuation reply"
    ;; Tool loop: the chatter prepends tool results to the history before
    ;; streaming the continuation; they must appear immediately (at
    ;; chat-start), not only after the stream finishes (chat-end).
    (current-history '())
    (current-tools (list (Tool "read" #f (λ (arg) "tool output"))))
    (define at (Msg "assistant" "" (list (ToolCall "read" "{}" "1")) #f #f))
    (define gate (make-semaphore 0))
    (current-interactive-chatter
     (λ (i s o)
       (cond
         [(User? i)
          (current-history (append (current-history) (list (User-msg i) at)))
          at]
         [(ToolResult? i)
          ;; Mimic make-interactive-chat: append tool results before streaming.
          (current-history (append (current-history) (ToolResult-result i)))
          (s "answer" 'content)
          (semaphore-wait gate)
          (define resp (make-assistant "answer"))
          (current-history (append (current-history) (list resp)))
          resp])))
    (define st (chat-gui))
    (send (gui-state-input-ed st) insert "go")
    (do-send! st)
    ;; The continuation is streaming (blocked on the gate); the tool call
    ;; bubble and the tool result must already be rendered by now.
    (check-true (wait-for (λ () (gui-state-stream-snip st))))
    (define mid (bubble-texts st))
    (check-true (and (member "go" mid) #t))
    (check-true (and (member "tool output" mid) #t))
    (check-true (let ([i (index-of mid "tool output")]
                      [j (index-of mid "answer")])
                  (and i j (< i j))))
    (semaphore-post gate)
    (check-true (wait-for (λ () (not (gui-state-busy? st)))))
    (pump 0.3)
    ;; Final state: user, tool-call assistant, tool result, streamed answer.
    (check-equal? (length (bubble-texts st)) 4)
    (check-equal? (gui-state-rendered-hist st) (current-history))
    (dispose! st))

  (test-case "scroll-to-bottom! follows while a stream bubble is live when at the bottom"
    (current-history (for/list ([i (in-range 30)])
                       (make-assistant (format "history ~a ~a~a" i "lorem ipsum dolor sit amet " "consectetur adipiscing elit "))))
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (handle-events! st (list (list 'chunk gen "first\n" 'content)))
    (pump 0.2)
    (define ed (gui-state-parent-ed st))
    (define (view-y)
      (define vy (box 0.0))
      (send (send ed get-admin) get-view #f vy #f #f)
      (unbox vy))
    (define y-before (view-y))
    (for ([i (in-range 5)])
      (handle-events! st (list (list 'chunk gen (format "stream line ~a\n" i) 'content)))
      (pump 0.15))
    (check-true (and (gui-state-stream-snip st) #t))
    ;; Each chunk adds a line: height changes, view follows down.
    (check-true (> (view-y) y-before))
    (dispose! st))

  (test-case "streaming scrolls only when the stream bubble height changes"
    (current-history (for/list ([i (in-range 30)])
                       (make-assistant (format "history ~a ~a~a" i "lorem ipsum dolor sit amet " "consectetur adipiscing elit "))))
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (handle-events! st (list (list 'chunk gen "x" 'content)))
    (pump 0.2)
    (define ed (gui-state-parent-ed st))
    (define (view-y)
      (define vy (box 0.0))
      (send (send ed get-admin) get-view #f vy #f #f)
      (unbox vy))
    (define y0 (view-y))
    ;; Same line: height unchanged, no scroll.
    (handle-events! st (list (list 'chunk gen "y" 'content)))
    (pump 0.2)
    (check-equal? (view-y) y0)
    ;; New line: height grows, scroll to bottom.
    (handle-events! st (list (list 'chunk gen "\n" 'content)))
    (pump 0.2)
    (check-true (> (view-y) y0))
    (dispose! st))


  (test-case "collapsed stream bubble height is stable once collapsed"
    ;; Collapsed height must not depend on a trailing \n.
    (current-history '())
    (current-tools '())
    (define st (chat-gui))
    (define gen (hist-generation st))
    (for ([i (in-range 6)])
      (handle-events! st (list (list 'chunk gen (format "line~a\n" i) 'content))))
    (pump 0.2)
    (define (total-h)
      (define snip (gui-state-stream-snip st))
      (and snip (hash-ref (send snip layout-info) 'total-h)))
    (define h (total-h))
    (check-true (and h #t))
    (handle-events! st (list (list 'chunk gen "x" 'content)))
    (pump 0.15)
    (check-equal? (total-h) h)
    (handle-events! st (list (list 'chunk gen "\n" 'content)))
    (pump 0.15)
    (check-equal? (total-h) h)
    (dispose! st))


)
