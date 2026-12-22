#lang typed/racket/base/shallow
(require "main.rkt"
         "types.rkt"
         (submod "types.rkt" ext)
         racket/match
         racket/string
         racket/port)
(provide chat completion current-reasoning-delta build-oai-compat-message)

(define-parameter current-reasoning-delta 'reasoning_content : Symbol)

(define (build-oai-compat-message [message : Msg]) : JObj
  (match-define (Msg role content tool-calls tool-call-id reasoning-content) message)
  (jobj-build
   'role role
   'tool_calls
   (null->nullable
    (map (λ ([tc : ToolCall])
           (match-define (ToolCall name arguments id) tc)
           (jobj-build
            'type "function"
            'id id
            'function
            (jobj-build 'name name 'arguments arguments)))
         tool-calls))
   'tool_call_id (false->nullable tool-call-id)
   'content
   (cond
     [(string? content) content]
     [else
      (map (λ ([item : (U String Image)])
             (cond
               [(string? item)
                (jobj-build 'type "text" 'text item)]
               [else
                (define d (string-append "data:image/jpeg;base64,"
                                         (bytes->string/latin-1 (base64-encode (Image-data item) #""))))
                (jobj-build 'type "image_url" 'image_url (jobj-build 'url d))]))
           content)])
   (current-reasoning-delta) (false->nullable reasoning-content)))

(define (build-body-common [options : Options])
  (jobj-add
   (if (is-null? (Options-extra-options options))
       (JObj '())
       (Options-extra-options options))
   'temperature (Options-temperature options)
   'top_k (Options-top-k options)
   'top_p (Options-top-p options)
   'min_p (Options-min-p options)
   'repeat_penalty (Options-repeat-penalty options)
   'stream (merge-right #t (Options-stream options))
   'stream_options (if (Options-stream options)
                       (jobj-build 'include_usage #t)
                       'null)
   'max_tokens (Options-max-tokens options)
   'stop (null->nullable (Options-stop options))
   'grammar (Options-grammar options)
   'model (Options-model options)
   'chat_template_kwargs (jobj-build 'reasoning_effort (Options-reasoning-effort options)
                                     'enable_thinking (Options-enable-thinking options))))

(define (build-chat-body [messages : History] [options : Options])
  (ojson->bytes
   (jobj-add (build-body-common options)
             'messages (map build-oai-compat-message messages)
             'tools (null->nullable (map Tool-desc (Options-tools options))))))

(define (parse-content-type-streaming? [headers : (Listof Bytes)])
  (let/ec k : Boolean
    (for ([line (in-list headers)])
      (define l (string-locale-downcase (bytes->string/utf-8 line)))
      (when (string-contains? l "content-type:")
        (cond
          [(string-contains? l "application/json") (k #f)]
          [(string-contains? l "text/event-stream") (k #t)]
          [else (error 'parse-content-type-stream "invalid: ~a" l)])))
    (error 'parse-content-type-stream "no content-type")))

(define (check-total-tokens [j : Ordered-JSExpr] [tok : (Boxof (Option Exact-Positive-Integer))]) : Void
  (match j
    [(jobj* ['usage (jobj* ['total_tokens t])])
     #:when (exact-positive-integer? t)
     (set-box! tok t)]
    [else (void)]))

(define (log-verbose [j : Ordered-JSExpr]) : Void
  (when (current-verbose)
    (match j
      [(jobj* ['timings (jobj* ['prompt_n pp] ['prompt_per_second ppt]
                               ['predicted_n tg] ['predicted_per_second tgt])])
       (call/color
        'blue
        (λ ()
          (printf "PROMPT\t~a tokens, ~a tokens/s~%" pp ppt)
          (printf "EVAL\t~a tokens, ~a tokens/s" tg tgt)))]
      [(jobj* ['usage (jobj* ['prompt_tokens pp] ['completion_tokens tg])])
       (call/color
        'blue
        (λ ()
          (printf "PROMPT\t~a tokens~%" pp)
          (printf "EVAL\t~a tokens" tg)))]
      [else (void)])))

(define (handle-json-body [port : Input-Port] [streaming : Streaming]) : Msg
  (define s (port->bytes port))
  (define tok : (Boxof (Option Exact-Positive-Integer)) (box #f))
  ((current-network-trace) 'recv s)
  (define j (bytes->ojson s))
  (log-verbose j)
  (check-total-tokens j tok)
  (match (json-ref j 'choices 0 'message)
    [(jobj* ['content content #:default ""]
            ['tool_calls (? list? tool-calls) #:default '()]
            [(current-reasoning-delta) reasoning-content #:default #f])
     (define str-content
       (match content
         [(? string?) content]
         ['null ""]))
     (when (non-empty-string? reasoning-content)
       (streaming reasoning-content 'think))
     (when (non-empty-string? content)
       (streaming str-content 'content))
     (with-meta
         (Msg "assistant" str-content
              (map (λ ([tc : Ordered-JSExpr]) : ToolCall
                     (match tc
                       [(jobj* ['id (? string? id) #:default ""]
                               ['function (jobj* ['name (? string? name)]
                                                 ['arguments (? string? arguments)])])
                        (ToolCall name arguments id)]))
                   tool-calls)
              #f
              (and (non-empty-string? reasoning-content) reasoning-content))
       total-tokens (unbox tok))]))

(define (on-event-stream [port : Input-Port] [handler : (-> Ordered-JSExpr Void)])
  (let loop : Void ()
    (define l (read-line port 'any))
    (unless (eof-object? l)
      ((current-network-trace) 'recv l))
    (cond
      [(eof-object? l) (void)]
      [(not (non-empty-string? l)) (loop)]
      [(string=? l "data: [DONE]") (void)]
      [(string-prefix? l "data: ")
       (handler (string->ojson (substring l 6)))
       (loop)]
      [else (loop)])))

(define (handle-event-stream [port : Input-Port] [streaming : Streaming])
  (define whole-content (open-output-string))
  (define reasoning-content (open-output-string))
  (define streaming-tools : (Mutable-HashTable Integer (Option ToolCall)) (make-hasheqv))
  (define tok : (Boxof (Option Exact-Positive-Integer)) (box #f))
  (define (merge-streaming-tools [a : (Option ToolCall)] [b : ToolCall])
    (match* (a b)
      [((ToolCall na aa ia) (ToolCall nb ab ib))
       (ToolCall (string-append na nb) (string-append aa ab) (string-append ia ib))]
      [(#f b) b]))
  (define (handle [j : Ordered-JSExpr]) : Void
    (log-verbose j)
    (check-total-tokens j tok)
    (define delta (json-ref j 'choices 0 'delta))
    (match delta
      [(jobj* ['content (? non-empty-string? content)])
       (write-string content whole-content)
       (streaming content 'content)]
      [_ (void)])
    (match delta
      [(jobj* [(current-reasoning-delta) (? non-empty-string? content)])
       (write-string content reasoning-content)
       (streaming content 'think)]
      [_ (void)])
    (match delta
      [(jobj* ['tool_calls
               (list tool-calls ...)])
       (for ([tool-call (in-list tool-calls)])
         (match tool-call
           [(jobj* ['index index #:default 0]
                   ['id id #:default ""]
                   ['function
                    (jobj* ['name (? string? name) #:default ""]
                           ['arguments (? string? arguments) #:default ""])])
            ((inst hash-update! Integer (Option ToolCall))
             streaming-tools (if (exact-integer? index) index 0)
             (λ ([tc : (Option ToolCall)])
               (merge-streaming-tools tc (ToolCall name arguments (if (string? id) id ""))))
             (λ () #f))]))]
      [_ (void)])
    (void))
  (define (build-msg)
    (with-meta
        (Msg "assistant" (get-output-string whole-content)
             (for/list ([k (in-list (sort (hash-keys streaming-tools) <))]
                        #:do [(define v (hash-ref streaming-tools k))]
                        #:when v)
               v)
             #f
             (let ([s (get-output-string reasoning-content)])
               (if (non-empty-string? s) s #f)))
      total-tokens (unbox tok)))
  (call/interrupt
   (λ ()
     (on-event-stream port handle))
   (λ ()
     (hash-clear! streaming-tools)
     (last-interrupted-msg (build-msg))))
  (build-msg))

(define (chat [msgs : History] [streaming : Streaming] [opt : Options])
  (define data (build-chat-body msgs opt))
  ((current-network-trace) 'send data)
  (define-values (status headers body)
    (http-sendrecv/url (string->url (cast (Options-endpoint opt) String))
                       #:method "POST"
                       #:headers (cons "Content-Type: application/json" (Options-headers opt))
                       #:data data))
  (unless (string-contains? (bytes->string/latin-1 status) "200")
    (error 'send "status: ~a" status))
  (define streaming? (parse-content-type-streaming? headers))
  (begin0
    (cond
      [(not streaming?) (handle-json-body body streaming)]
      [else (handle-event-stream body streaming)])
    (close-input-port body)))

(define (build-completion-body [prompt : String] [options : Options])
  (ojson->bytes
   (jobj-set (build-body-common options) 'prompt prompt)))

(define (completion [prompt : String] [streaming : Streaming] [opt : Options])
  (define data (build-completion-body prompt opt))
  ((current-network-trace) 'send data)
  (define-values (status headers body)
    (http-sendrecv/url (string->url (cast (Options-endpoint opt) String))
                       #:method "POST"
                       #:headers (cons "Content-Type: application/json" (Options-headers opt))
                       #:data data))
  (unless (string-contains? (bytes->string/latin-1 status) "200")
    (error 'send "status: ~a" status))
  (define streaming? (parse-content-type-streaming? headers))
  (define (handle [j : Ordered-JSExpr])
    (log-verbose j)
    (define text (json-ref j 'choices 0 'text))
    (when (string? text)
      (streaming text 'content)
      (write-string text all-text))
    (void))
  (define all-text (open-output-string))
  (cond
    [(not streaming?)
     (define s (port->bytes body))
     ((current-network-trace) 'recv s)
     (define j (bytes->ojson s))
     (handle j)]
    [else
     (call/interrupt
      (λ ()
        (on-event-stream body handle))
      void)])
  (close-input-port body)
  (get-output-string all-text))