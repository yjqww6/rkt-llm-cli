#lang racket/base
(require "tools.rkt"
         "mcp-client.rkt"
         "private/main.rkt"
         "private/ordered-json.rkt"
         (submod "private/types.rkt" ext)
         racket/match
         racket/exn
         net/base64)
(provide mymcp-tools current-mcp-client load-mcp-config current-raise-on-mcp-fail)

(define current-mcp-client (make-parameter #f))

(define (mymcp-list-tools [client (current-mcp-client)])
  (mcp-client-get-tools client))

(define current-raise-on-mcp-fail (make-parameter #f))

(define (mymcp-tool-call name [client (current-mcp-client)])
  (λ (arguments)
    (with-handlers ([exn:fail? (if (current-raise-on-mcp-fail) raise exn->string)])
      (define j (mcp-client-call-tool client name (string->ojson arguments)))
      (for/list ([content (in-list (jobj-ref j 'content))])
        (match content
          [(jobj* ['type "text"] ['text text]) text]
          [(jobj* ['type "image"] ['data data]) (Image (base64-decode (string->bytes/latin-1 data)))])))))

(define (mymcp-tools [client (current-mcp-client)])
  (define tools (mymcp-list-tools client))
  (for/list ([t (in-list tools)])
    (Tool (jobj-ref t 'name)
          (jobj-build 'type "function" 'function t)
          (mymcp-tool-call (jobj-ref t 'name) client))))

(define (load-mcp-config path)
  (call-with-input-file path
    (λ (p)
      (define j (read-json-ordered p))
      (for/fold ([cfgs '()])
                ([kv (in-list (JObj-assoc (jobj-ref j 'mcpServers)))])
        (match-define (cons _ v) kv)
        (match v
          [(jobj* ['url url])
           (cons (mcp-http-server-config url) cfgs)]
          [(jobj* ['command command] ['args args #:default '()])
           (cons (mcp-stdio-server-config command args) cfgs)]
          [_ cfgs])))))
