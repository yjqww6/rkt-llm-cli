#lang typed/racket/base/shallow
(require "types.rkt"
         racket/match
         racket/string
         syntax/parse/define
         (for-syntax racket/base
                     racket/syntax))
(provide (all-defined-out))

(define-type Role (U "system" "user" "assistant" "tool"))
(define-type MessageContent (U String (Listof (U String Image))))
(struct ToolCall ([name : String] [arguments : String] [id : String]) #:prefab)
(struct Image ([data : Bytes]) #:prefab)
(struct Msg ([role : Role]
             [content : MessageContent]
             [tool-calls : (Listof ToolCall)]
             [tool-call-id : (Option String)]
             [reasoning-content : (Option String)]) #:prefab)

(define msg-meta-propagator : (Boxof (Listof (-> Msg Msg Void))) (box '()))
(define (propagate-meta! [from : Msg] [to : Msg])
  (for ([p (in-list (unbox msg-meta-propagator))])
    (p from to)))

(define (merge-message [a : Msg] [b : Msg])
  (match* (a b)
    [((Msg role-a content-a tc-a id-a r-a) (Msg role-b content-b tc-b id-b r-b))
     (define merged
       (Msg role-a
            (if (string? content-a)
                (if (string? content-b)
                    (if (string-prefix? content-b content-a)
                        content-b
                        (string-append content-a content-b))
                    (cons content-a content-b))
                (if (string? content-b)
                    (append content-a (list content-b))
                    (append content-a content-b)))
            (append tc-a tc-b)
            (or id-a id-b)
            (cond
              [(not r-a) r-b]
              [(not r-b) r-a]
              [(string-prefix? r-b r-a) r-b]
              [else (string-append r-a r-b)])))
     (propagate-meta! a merged)
     (propagate-meta! b merged)
     merged]))

(define (make-user [prompt : MessageContent])
  (Msg "user" prompt '() #f #f))

(define (make-system [prompt : MessageContent])
  (Msg "system" prompt '() #f #f))

(define (make-assistant [content : MessageContent])
  (Msg "assistant" content '() #f #f))

(define (make-tool [resp : MessageContent] [id : (Option String)])
  (Msg "tool" resp '() id #f))

(define (make-msg [role : Role] [content : String])
  (Msg role content '() #f #f))

(define-type History (Listof Msg))

(struct Tool ([name : String] [desc : Ordered-JSExpr] [callback : (-> String MessageContent)])
  #:property prop:custom-write
  (λ (tool port mode)
    (fprintf port "#<Tool:~a>" (Tool-name tool))))

(struct InteractiveCommon ([prefix : (Option String)]))
(struct User InteractiveCommon ([msg : Msg]))
(struct ToolResult InteractiveCommon ([result : (Listof Msg)]))
(struct Redo InteractiveCommon ())
(struct Continue ())

(define-type Chatter (History Streaming Options -> Msg))
(define-type Interactive (U User ToolResult Redo Continue))
(define-type InteractiveChatter (Interactive Streaming Options -> Msg))
(define-type Completer (String Streaming Options -> String))
(define-type ChatTemplate (History Options -> String))
(define-type StreamingType (U 'content 'think))
(define-type Streaming (-> String StreamingType Void))

(define-type (Nullable t) (U 'null t))

(: is-null? (All (a) (-> (Nullable a) Boolean : 'null)))
(define (is-null? a) (eq? 'null a))

(: null->nullable (All (a) (Listof a) -> (Nullable (Pairof a (Listof a)))))
(define (null->nullable l)
  (if (null? l)
      'null
      l))

(: false->nullable (All (a) (Option a) -> (Nullable a)))
(define (false->nullable a)
  (if a a 'null))

(: json-ref (Ordered-JSExpr (U Integer Symbol) * -> Ordered-JSExpr))
(define (json-ref j . k*)
  (let loop ([j j] [k* k*])
    (match* (j k*)
      [(_ '()) j]
      [((? list? j) (cons (? integer? k) k*))
       (if (> (length j) k)
           (loop (list-ref j k) k*)
           'null)]
      [((? JObj? j) (cons (? symbol? k) k*))
       (loop (jobj-ref j k (λ () 'null)) k*)]
      [(_ _) 'null])))

(: jobj-build (->* () #:rest-star (Symbol Ordered-JSExpr) JObj))
(define (jobj-build . kv*)
  (JObj (let loop ([kv* kv*])
          (match kv*
            ['() '()]
            [(list* k v r) #:when (is-null? v) (loop r)]
            [(list* k v r) (cons (cons k v) (loop r))]))))

(: jobj-add (->* (JObj) #:rest-star (Symbol Ordered-JSExpr) JObj))
(define (jobj-add o . kv*)
  (let loop ([o : JObj o] [kv* kv*])
    (match kv*
      ['() o]
      [(list* k v r)
       (if (is-null? v)
           (loop o r)
           (loop (jobj-set o k v) r))])))

(: merge-right (All (a) (Nullable a) (Nullable a) -> (Nullable a)))
(define (merge-right a b)
  (if (is-null? b) a b))

;; enforcing early shape check
(define-syntax-parse-rule (define-parameter Name:id Def:expr (~literal :) Type)
  (define Name (make-parameter (ann Def Type) (λ ([v : Type]) v))))

(begin-for-syntax
  (define-syntax-class Opt-Type #:datum-literals (:)
    (pattern ((~literal Nullable) _)
      #:with Merger #'merge-right
      #:with Def #''null)
    (pattern ((~literal Listof) _)
      #:with Merger #'append
      #:with Def #''())))

(define-syntax-parser define-option
  [(_ Name:id [Id:id (~literal :) Type:Opt-Type] ...)
   #:with make-Name (format-id #'Name "make-~a" #'Name)
   #:with current-Name (format-id #'Name "current-~a" #'Name)
   #:with merge-Name (format-id #'Name "merge-~a" #'Name)
   #:with (current-Id ...) (map (λ (id) (format-id id "current-~a" id)) (syntax->list #'(Id ...)))
   #:with (K ...) (datum->syntax #'Name
                                 (map string->keyword
                                      (map symbol->string
                                           (syntax->datum #'(Id ...)))))
   #:with (a ...) (generate-temporaries #'(Id ...))
   #:with (b ...) (generate-temporaries #'(Id ...))
   #'(begin
       (struct Name ([Id : Type] ...) #:prefab)
       (define (make-Name (~@ K [Id : Type Type.Def]) ...)
         (Name Id ...))
       (define-parameter current-Id Type.Def : Type)
       ...
       (define (current-Name) : Name
         (Name (current-Id) ...))
       (define (merge-Name [opta : Name] [optb : Name])
         (match-define (Name a ...) opta)
         (match-define (Name b ...) optb)
         (Name (Type.Merger a b) ...)))])

(define-option Options
  [endpoint : (Nullable String)]
  [model : (Nullable String)]
  [headers : (Listof String)]
  [stream : (Nullable Boolean)]
  [tools : (Listof Tool)]
  [max-tokens : (Nullable Integer)]
  [stop : (Listof String)]
  [grammar : (Nullable String)]
  [enable-thinking : (Nullable Boolean)]
  [reasoning-effort : (Nullable String)]
  [extra-options : (Nullable JObj)]
  ;; sampling
  [temperature : (Nullable Flonum)]
  [top-k : (Nullable Positive-Integer)]
  [top-p : (Nullable Flonum)]
  [min-p : (Nullable Flonum)]
  [repeat-penalty : (Nullable Flonum)])

(define-parameter current-verbose #f : Boolean)
(define-parameter current-network-trace void : (-> (U 'send 'recv) (U Bytes String) Void))

(define-parameter last-interrupted-msg #f : (Option Msg))

(define break-prompt-tag : (Prompt-Tagof Void (-> (-> Nothing) Void))
  (make-continuation-prompt-tag))

(: call/interrupt (-> (-> Void) (-> Void) Void))

(define (call/interrupt proc on-abort)
  (with-handlers* ([(λ (e) (and (exn:break? e)
                                (continuation-prompt-available? break-prompt-tag)))
                    (λ (e)
                      (call/cc
                       (λ ([cc : (-> Nothing)])
                         (abort-current-continuation break-prompt-tag cc)))
                      (on-abort))])
    (proc)))

(define (call/color [color : (U 'blue 'red 'gray)] [thunk : (-> Void)]
                    #:output [output : Output-Port (current-output-port)]
                    #:reset? [reset? : Boolean #t]
                    #:newline? [newline? : Boolean #t])
  (when reset?
    (define-values (line col pos) (port-next-location output))
    (when (and col (> col 0))
      (newline output)))
  (cond
    [(terminal-port? output)
     (write-string (cond
                     [(eq? color 'red) "\033[31m"]
                     [(eq? color 'blue) "\033[34m"]
                     [(eq? color 'gray) "\033[37m"])
                   output)
     (thunk)
     (write-string "\033[0m" output)]
    [else (thunk)])
  (when newline?
    (newline output)))

(define #:forall (a) (with-meta [msg : Msg] [table : (Weak-HashTable Msg a)] [value : (Option a)])
  (when value
    (hash-set! table msg value))
  msg)

(define-syntax-parse-rule (define-msg-meta-table Name:id (~literal :) Type)
  (begin
    (define Name : (Weak-HashTable Msg Type) (make-weak-hasheq))
    (set-box!
     msg-meta-propagator
     (cons
      (λ ([from : Msg] [to : Msg])
        (when (hash-has-key? Name from)
          (hash-set! Name to (hash-ref Name from))))
      (unbox msg-meta-propagator)))))

(define-msg-meta-table total-tokens : Exact-Positive-Integer)