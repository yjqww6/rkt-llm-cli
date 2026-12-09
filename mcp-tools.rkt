#lang racket/base
(require "tools.rkt"
         "mcp-client.rkt"
         "private/main.rkt"
         "private/ordered-json.rkt"
         (submod "private/types.rkt" ext)
         racket/match)
(provide mymcp-tools current-mcp-client load-mcp-config)

(define current-mcp-client (make-parameter #f))

(define (mymcp-list-tools)
  (mcp-client-get-tools (current-mcp-client)))

(define (mymcp-tool-call name)
  (λ (arguments)
    (define j (mcp-client-call-tool (current-mcp-client) name (string->ojson arguments)))
    (jobj-ref (car (jobj-ref j 'content)) 'text)))

(define (mymcp-tools)
  (define tools (mymcp-list-tools))
  (for/list ([t (in-list tools)])
    (Tool (jobj-ref t 'name)
          (jobj-build 'type "function" 'function t)
          (mymcp-tool-call (jobj-ref t 'name)))))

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
