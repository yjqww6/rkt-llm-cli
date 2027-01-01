#lang racket/base
(require racket/exn racket/file racket/match "tools.rkt" "private/main.rkt")
(provide (all-defined-out))

(define-tool (read_file
              [path : string #:desc "Path to the file"]
              [start_line : integer #:desc "First line to read, 1-based (default: 1)" #:def 1]
              [end_line : integer #:desc "Last line to read, 1-based inclusive (default: end of file)" #:def #f]
              [number_lines : boolean #:desc "Prefix each line with its line number and a tab character" #:def #f])
  #:desc "Read the contents of a file."
  (define s (open-output-string))
  (with-handlers ([exn:fail? (λ (e) (exn->string e))])
    (call-with-input-file path
      (λ (p)
        (for ([line (in-lines p 'linefeed)]
              [num (in-naturals 1)]
              #:when (>= num start_line)
              #:break (and end_line (> num end_line)))
          (when number_lines
            (fprintf s "~a\t" num))
          (fprintf s "~a\n" line))))
    (get-output-string s)))

(define-tool (write_file [path : string #:desc "Path to the file"] [content : string #:desc "Content to write"])
  #:desc "Write content to a file, creating it (including parent directories) if it does not exist."
  (with-handlers ([exn:fail? (λ (e) (exn->string e))])
    (make-parent-directory* path)
    (display-to-file content path #:exists 'truncate/replace)
    "Done"))

(define-tool (edit_file [path : string #:desc "Path to the file"]
                        [old : string #:desc "exact text to find"]
                        [new : string #:desc "text to replace old with"])
  #:desc "edit a file using exact text replacement. old must be unique in the file."
  (with-handlers ([exn:fail? (λ (e) (exn->string e))])
    (define input (file->string path))
    (when (string=? old "")
      (error 'edit_file "old text must not be empty"))
    (define pat (regexp-quote old))
    (match (regexp-match-positions* pat input)
      ['()
       "old text not found"]
      [(list (cons start end))
       (define new-file (string-append (substring input 0 start) new (substring input end)))
       (display-to-file new-file path #:exists 'truncate/replace)
       "Done"]
      [_ "multiple occurences of old text"])))

(define (bytes-starts-with? input prefix)
  (and (>= (bytes-length input) (bytes-length prefix))
       (for/and ([input-byte (in-bytes input)]
                 [prefix-byte (in-bytes prefix)])
         (= input-byte prefix-byte))))

(define (supported-image? input)
  (or (bytes-starts-with? input #"\x89PNG\r\n\x1a\n")
      (bytes-starts-with? input #"\xff\xd8\xff")
      (bytes-starts-with? input #"BM")))

(define-tool (read_image [path : string #:desc "Path to the image file"])
  #:desc "Read the content of an image. Only supports PNG, JPEG, and BMP formats."
  (with-handlers ([exn:fail? (λ (e) (exn->string e))])
    (define input (file->bytes path))
    (unless (supported-image? input)
      (error 'read_image "unsupported image format; expected PNG, JPEG, or BMP"))
    (list (Image input))))

(define (file-tools [with-read-image? #t])
  (list* read_file write_file edit_file (if with-read-image? (list read_image) '())))
