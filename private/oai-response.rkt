#lang typed/racket/base/shallow
(require "main.rkt"
         "types.rkt"
         "chat.rkt"
         (submod "types.rkt" ext)
         racket/match
         racket/string
         racket/list
         racket/port)

(provide chat)

(: build-message (Msg -> (Listof Ordered-JSExpr)))
(define (build-message msg)
  (match-define (Msg role content tcs id reasoning) msg)
  (define (->text-type)
    (cond
      [(string=? role "assistant") "output_text"]
      [else "input_text"]))
  (cond
    [(or (string=? role "user") (string=? role "assistant"))
     (append
      (if (and (string=? role "assistant") (string? reasoning) (non-empty-string? reasoning))
          (list (jobj-build 'type "reasoning"
                            'content (list (jobj-build 'type "reasoning_text" 'text reasoning))
                            'summary '()))
          '())
      (list
       (cond
         [(string? content)
          (jobj-build 'role role 'type "message" 'content (list (jobj-build 'type (->text-type) 'text content)))]
         [else
          (jobj-build
           'role role
           'type "message"
           'content
           (map (λ ([item : (U String Image)])
                  (cond
                    [(string? item)
                     (jobj-build 'type (->text-type) 'text item)]
                    [else
                     (define d (string-append "data:image/jpeg;base64,"
                                              (bytes->string/latin-1 (base64-encode (Image-data item) #""))))
                     (jobj-build 'type "input_image" 'image_url d)]))
                content))]))
      (map (λ ([tc : ToolCall])
             (match-define (ToolCall name arg id) tc)
             (jobj-build 'type "function_call"
                         'name name
                         'arguments arg
                         'call_id id))
           tcs))]
    [(string=? role "tool")
     (assert (string? content))
     (list (jobj-build
            'type "function_call_output"
            'call_id id
            'role role
            'output content))]
    [else
     (error 'build-messages "unknown role: ~a" role)]))

(define (build-messages [msgs : (Listof Msg)])
  (let loop : (Listof Ordered-JSExpr) ([h msgs])
    (cond
      [(null? h) '()]
      [else (append (build-message (car h)) (loop (cdr h)))])))

(define (rewrite-tool [tool : Ordered-JSExpr]) : Ordered-JSExpr
  (match tool
    [(jobj* ['function (? JObj? func)] ['type "function"])
     (jobj-set func 'type "function")]
    [_ (error 'rewrite-tool "invalid tool: ~a" tool)]))

(define (build-oai-response-request [msgs : (Listof Msg)] [prev-resp-id : (Option String)] [options : Options]) : Ordered-JSExpr
  (define-values (system his)
    (match msgs
      [(cons (and h (struct* Msg ([role "system"] [content (? string? s)]))) r) (values s r)]
      [_ (values #f msgs)]))
  (define input
    (match his
      [(list msg) (build-message msg)]
      [_ (build-messages his)]))
  (jobj-add
   (if (is-null? (Options-extra-options options))
       (JObj '())
       (Options-extra-options options))
   'model (Options-model options)
   'input input
   'instructions (false->nullable system)
   'stream (merge-right #t (Options-stream options))
   'tools (null->nullable (map rewrite-tool (map Tool-desc (Options-tools options))))
   'previous_response_id (false->nullable prev-resp-id)
   'temperature (Options-temperature options)
   'top_k (Options-top-k options)
   'top_p (Options-top-p options)
   'min_p (Options-min-p options)
   'repeat_penalty (Options-repeat-penalty options)
   'max_output_tokens (Options-max-tokens options)))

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

(define (handle-completed [j : Ordered-JSExpr] [streaming : (Option Streaming) #f])
  : (Values String Msg)
  (define tok : (Boxof (Option Exact-Positive-Integer)) (box #f))
  (match j
    [(jobj* ['usage (jobj* ['total_tokens t])])
     #:when (exact-positive-integer? t)
     (set-box! tok t)]
    [else (void)])
  (match j
    [(jobj* ['id (? string? id)] ['output (list outputs ...)])
     (define-values (reason content tools)
       (for/fold
        ([reason : (Option String) #f]
         [content : String ""]
         [tools : (Listof ToolCall) '()])
        ([o (in-list outputs)])
         (match o
           [(jobj* ['content c])
            (cond
              [(string? c) (values reason (string-append content c) tools)]
              [(list? c)
               (for/fold ([reason : (Option String) reason]
                          [content : String content]
                          [tools : (Listof ToolCall) tools])
                         ([o2 (in-list c)])
                 (match o2
                   [(jobj* ['type "reasoning_text"] ['text (? string? text)])
                    (values (if reason (string-append reason text) text)
                            content
                            tools)]
                   [(jobj* ['type "output_text"] ['text (? string? text)])
                    (values reason (string-append content text) tools)]))]
              [else
               (error 'handle-completed "invalid response: ~a" c)])]
           [(jobj* ['type "function_call"] ['call_id (? string? call-id)] ['name (? string? name)] ['arguments (? string? arguments)])
            (values reason
                    content
                    (cons (ToolCall name arguments call-id) tools))]
           [_ (values reason content tools)])))
     (when streaming
       (when reason (streaming reason 'think))
       (streaming content 'content))
     (values id
             (with-meta (Msg "assistant" content (reverse tools) #f reason) total-tokens (unbox tok)))]))

(define ((handle-output [streaming : Streaming] [finish : (String Msg -> Void)]) [j : Ordered-JSExpr]) : Void
  (match j
    [(jobj* ['type "response.completed"] ['response response])
     (let-values ([(id msg) (handle-completed response)])
       (finish id msg))]
    [(jobj* ['type "response.output_text.delta"] ['delta (? string? text)])
     (streaming text 'content)]
    [(jobj* ['type "response.reasoning_text.delta"] ['delta (? string? text)])
     (streaming text 'think)]
    [else (void)]))


(define (chat
         [msgs : History] [streaming : Streaming] [opt : Options])
  (define data (ojson->bytes (build-oai-response-request msgs #f opt)))
  ((current-network-trace) 'send data)
  (define-values (status headers body)
    (http-sendrecv/url (string->url (cast (Options-endpoint opt) String))
                       #:method "POST"
                       #:headers (cons "Content-Type: application/json" (Options-headers opt))
                       #:data data))
  (unless (string-contains? (bytes->string/latin-1 status) "200")
    (error 'send "status: ~a" status))
  (define-values (id msg)
    (begin0
      (if (parse-content-type-streaming? headers)
          (let/ec k : (Values String Msg)
            (call/interrupt
             (λ () (on-event-stream body (handle-output streaming k)))
             void)
            (error 'chat "incomplete"))
          (let ([b (port->bytes body)])
            ((current-network-trace) 'recv b)
            (handle-completed (bytes->ojson b) streaming)))
      (close-input-port body)))
  msg)