#lang typed/racket/base/shallow
(require "main.rkt"
         "suffix.rkt"
         racket/match
         racket/list)
(provide (all-defined-out))

(define-parameter current-system #f : (Option String))
(define-parameter current-history '() : History)

(define (make-history [history : History] [new-msgs : (Listof Msg)])
  (define h (if (null? new-msgs) history (append history new-msgs)))
  (define sys (current-system))
  (if sys
      (cons (make-system sys) h)
      h))

(define (make-interactive-chat [chatter : Chatter]) : InteractiveChatter
  (define (prefix-chatter [prefix : (Option String)]) : Chatter
    (if (not prefix)
        chatter
        (λ (h s o)
          (s prefix 'content)
          (define prefill (make-assistant prefix))
          (define resp (chatter (append h (list prefill)) s o))
          (merge-message prefill resp))))
  (λ ([msg : Interactive] streaming options)
    (define history (current-history))
    (cond
      [(Continue? msg)
       (match history
         [(list past ... (and assist (struct* Msg ([role "assistant"]))))
          (define resp (chatter (make-history history '()) streaming options))
          (define new-resp (merge-message assist resp))
          (current-history (append (drop-right history 1) (list new-resp)))
          new-resp]
         [_
          (define resp (chatter history streaming options))
          (current-history (append (current-history) (list resp)))
          resp])]
      [else
       (define pchatter (prefix-chatter (InteractiveCommon-prefix msg)))
       (cond
         [(Redo? msg)
          (match/values
           (split-at-right history 1)
           [(history (list (struct* Msg ([role "assistant"]))))
            (define resp (pchatter (make-history history '()) streaming options))
            (current-history (append history (list resp)))
            resp])]
         [(ToolResult? msg)
          (current-history (append history (ToolResult-result msg)))
          (define resp (pchatter (make-history (current-history) '())
                                 streaming options))
          (current-history (append (current-history) (list resp)))
          resp]
         [(User? msg)
          (define resp (pchatter (make-history history (list (User-msg msg)))
                                 streaming options))
          (current-history (append history (list (User-msg msg) resp)))
          resp])])))

(define (make-chat-by-template [completer : Completer] [chat-template : ChatTemplate]) : Chatter
  (λ (history streaming options)
    (define output (completer (chat-template history options) streaming options))
    (make-assistant output)))

(define (undo)
  (current-history (drop-right (current-history) 2)))

(define recent-histories : (Parameterof (Listof History)) (make-parameter '()))

(define (clear)
  (define h (current-history))
  (define recent (recent-histories))
  (define new-recent
    (cons h
          (cond
            [(>= (length recent) 3) (drop-right recent 1)]
            [else recent])))
  (recent-histories new-recent)
  (current-history '()))

(define (map-chatter [chatter : Chatter] [proc : (-> History History)])
  : Chatter
  (λ (h s o)
    (chatter (proc h) s o)))

(define (save-history [file : Path-String])
  (call-with-output-file*
   file
   (λ ([p : Output-Port])
     (write (current-history) p))
   #:exists 'replace))

(define (load-history [file : Path-String])
  (call-with-input-file* file
    (λ ([p : Input-Port])
      (current-history (cast (read p) History)))))

(define ((base-streaming) [s : String] [type : StreamingType])
  (cond
    [(eq? type 'think) (void)]
    [else
     (display s)
     (flush-output)]))

(define (gray-cot-streaming)
  (define last-type : (Option StreamingType) #f)
  (λ ([s : String] [type : StreamingType])
    (when (and last-type (not (eq? type last-type)))
      (newline))
    (set! last-type type)
    (define (f)
      (display s)
      (flush-output))
    (cond
      [(eq? type 'think)
       (call/color 'gray f #:reset? #f #:newline? #f)]
      [else (f)])))

(define (gray-dot-streaming) : Streaming
  (define last-type : (Option StreamingType) #f)
  (define char-count 0)
  (λ (s type)
    (when (and last-type (not (eq? type last-type)))
      (newline))
    (set! last-type type)

    (cond
      [(eq? type 'think)
       (define total (+ char-count (string-length s)))
       (define-values (new-dots new-char-count) (quotient/remainder total 80))
       (set! char-count new-char-count)

       (when (> new-dots 0)
         (call/color 'gray
                     (λ () (write-string (make-string new-dots #\.)) (void))
                     #:reset? #f
                     #:newline? #f)
         (flush-output))]
      [else
       (when (> (string-length s) 0)
         (display s)
         (flush-output))])))

(define (make-check-streaming [check : (-> Char Boolean)]
                              [up : (-> String StreamingType Void)]
                              #:include? [include? #f]) : (-> String StreamingType Void)
  (define done : Boolean #f)
  (λ (s t)
    (cond
      [(not done)
       (let loop ([i : Nonnegative-Fixnum 0])
         (when (< i (string-length s))
           (cond
             [(check (string-ref s i))
              (up (substring s (if include? i (+ i 1))) t)
              (set! done #t)]
             [else (loop (add1 i))])))]
      [else (up s t)])))

(define-parameter current-cot-suffix "</think>" : String)

(define (skip-content-cot-streaming)
  (define checker (make-suffixes-checker (list (current-cot-suffix))))
  (make-check-streaming
   (λ ([c : Char]) (string? (checker c)))
   (make-check-streaming
    (λ ([c : Char]) (not (char-whitespace? c)))
    (base-streaming)
    #:include? #t)))

(define current-streaming (make-parameter gray-dot-streaming))

(define (check-current-total-tokens)
  (hash-ref total-tokens (last (current-history)) (λ () #f)))

(define-parameter current-autosave-file #f : (Option Path-String))

(define (with-autosave [chat : InteractiveChatter]) : InteractiveChatter
  (λ (i s o)
    (begin0
      (chat i s o)
      (cond
        [(current-autosave-file)
         =>
         (λ (p)
           (with-handlers* ([exn:fail? void])
             (save-history p)))]))))