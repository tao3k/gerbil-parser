;;; -*- Gerbil -*-
;;; Closed tokenizer and balanced-token traversal for ANTLR4 grammar sources.
;;; Optimization boundary: scanners carry character and delimiter state in
;;; tail calls so they preserve exact source offsets without allocating suffix
;;; substrings or reparsing already admitted input.

(export antlr4-token token-kind
        token-value
        scan-antlr4-tokens
        identifier-token?
        punctuation-token?
        antlr4-tokens->datum
        antlr4-tokens-from-datum
        skip-balanced
        collect-rule-expression)

;;; ANTLR4 source tokens are a named internal protocol, not anonymous pairs;
;;; the compatibility selectors below keep parser call sites stable.
(defstruct antlr4-token ((kind :- :symbol) (value :- :string)) transparent: #t final: #t)

(def (token (kind : :symbol) (value : :string))
  => antlr4-token
  (make-antlr4-token kind value))

(def (token-kind (value : antlr4-token))
  => :symbol
  (antlr4-token-kind value))

(def (token-value (value : antlr4-token))
  => :string
  (antlr4-token-value value))

(def (antlr4-tokens->datum (tokens : :list))
  (map (lambda (input-token)
         (list (token-kind input-token) (token-value input-token)))
       tokens))

(def (antlr4-tokens-from-datum (rows : :list))
  (map (lambda (row)
         (unless (and (list? row) (= (length row) 2))
           (error "invalid materialized ANTLR4 token" row))
         (token (car row) (cadr row)))
       rows))

(def (antlr4-space? ch)
  => :boolean
  (if (char-whitespace? ch) #t #f))

(def (antlr4-identifier-start? ch)
  => :boolean
  (if (or (char-alphabetic? ch) (char=? ch #\_)) #t #f))

(def (antlr4-identifier-rest? ch)
  => :boolean
  (if (or (antlr4-identifier-start? ch) (char-numeric? ch)) #t #f))

(def (literal-at? (source : :string) (offset : :fixnum) (literal : :string))
  => :boolean
  (let ((source-length (string-length source))
        (literal-length (string-length literal)))
    (if (and (<= (+ offset literal-length) source-length)
             (string=? (substring source offset (+ offset literal-length))
                       literal))
      #t #f)))

(def (source-character=? (source : :string) (offset : :fixnum) (character : :char))
  => :boolean
  (if (char=? (string-ref source offset) character) #t #f))

(def (line-end? (source : :string) (cursor : :fixnum) (length : :fixnum))
  => :boolean
  (if (or (= cursor length) (source-character=? source cursor #\newline)) #t #f))

(def (source-space? (source : :string) (offset : :fixnum))
  => :boolean
  (antlr4-space? (string-ref source offset)))

(def (source-identifier-start? (source : :string) (offset : :fixnum))
  => :boolean
  (antlr4-identifier-start? (string-ref source offset)))

(def (source-identifier-rest? (source : :string) (offset : :fixnum) (length : :fixnum))
  => :boolean
  (if (and (< offset length)
           (antlr4-identifier-rest? (string-ref source offset)))
    #t #f))

(def (sliced-token (kind : :symbol) (source : :string) (start : :fixnum) (end : :fixnum))
  => antlr4-token
  (token kind (substring source start end)))

(def (punctuation-token-at (source : :string) (offset : :fixnum))
  => antlr4-token
  (token 'punctuation (string (string-ref source offset))))

(def (scan-until-line-end-from (source : :string) (cursor : :fixnum) (length : :fixnum))
  (if (line-end? source cursor length)
    cursor
    (scan-until-line-end-from source (+ cursor 1) length)))

(def (scan-until-line-end (source : :string) (offset : :fixnum))
  (scan-until-line-end-from source offset (string-length source)))

(def (scan-block-comment-end-from (source : :string) (offset : :fixnum) (cursor : :fixnum) (length : :fixnum))
  (cond
   ((>= cursor length)
    (error "unterminated ANTLR4 block comment" offset))
   ((literal-at? source cursor "*/") (+ cursor 2))
   (else
    (scan-block-comment-end-from source offset (+ cursor 1) length))))

(def (scan-block-comment-end (source : :string) (offset : :fixnum))
  (scan-block-comment-end-from
   source offset (+ offset 2) (string-length source)))

(def (scan-delimited-end-from
      (source : :string) (offset : :fixnum) (cursor : :fixnum) (length : :fixnum)
      (delimiter : :char) (owner : :symbol) (escaped? : :boolean))
  (cond
   ((>= cursor length)
    (error "unterminated ANTLR4 delimited token" owner offset))
   (escaped?
    (scan-delimited-end-from
     source offset (+ cursor 1) length delimiter owner #f))
   ((source-character=? source cursor #\\)
    (scan-delimited-end-from
     source offset (+ cursor 1) length delimiter owner #t))
   ((source-character=? source cursor delimiter) (+ cursor 1))
   (else
    (scan-delimited-end-from
     source offset (+ cursor 1) length delimiter owner #f))))

(def (scan-delimited-end (source : :string) (offset : :fixnum) (delimiter : :char) (owner : :symbol))
  (scan-delimited-end-from
   source offset (+ offset 1) (string-length source) delimiter owner #f))

(def (scan-identifier-end (source : :string) (end : :fixnum) (length : :fixnum))
  (if (source-identifier-rest? source end length)
    (scan-identifier-end source (+ end 1) length)
    end))

(def (scan-antlr4-tokens-from (source : :string) (length : :fixnum) (offset : :fixnum) (tokens : :list))
  (cond
   ((= offset length) (reverse tokens))
   ((source-space? source offset)
    (scan-antlr4-tokens-from source length (+ offset 1) tokens))
   ((literal-at? source offset "//")
    (scan-antlr4-tokens-from
     source length (scan-until-line-end source (+ offset 2)) tokens))
   ((literal-at? source offset "/*")
    (scan-antlr4-tokens-from
     source length (scan-block-comment-end source offset) tokens))
   ((source-character=? source offset #\')
    (let (end (scan-delimited-end source offset #\' 'literal))
      (scan-antlr4-tokens-from
       source length end
       (cons (sliced-token 'literal source (+ offset 1) (- end 1))
             tokens))))
   ((source-character=? source offset #\[)
    (let (end (scan-delimited-end source offset #\] 'character-class))
      (scan-antlr4-tokens-from
       source length end
       (cons (sliced-token 'character-class source offset end)
             tokens))))
   ((source-identifier-start? source offset)
    (let (end (scan-identifier-end source (+ offset 1) length))
      (scan-antlr4-tokens-from
       source length end
       (cons (sliced-token 'identifier source offset end) tokens))))
   ((literal-at? source offset "->")
    (scan-antlr4-tokens-from
     source length (+ offset 2) (cons (token 'punctuation "->") tokens)))
   ((literal-at? source offset "+=")
    (scan-antlr4-tokens-from
     source length (+ offset 2) (cons (token 'punctuation "+=") tokens)))
   (else
    (scan-antlr4-tokens-from
     source length (+ offset 1)
     (cons (punctuation-token-at source offset)
           tokens)))))

;; scan-antlr4-tokens
;;   | doc m%
;;       Tokenizes the closed ANTLR4 grammar-source subset used by admission.
;;
;;       # Examples
;;
;;       ```scheme
;;       (scan-antlr4-tokens "grammar Tiny; rule : 'x';")
;;       ;; => ordered identifier, punctuation, and literal token pairs
;;       ```
;;       Result: comments and whitespace are omitted; source order is retained.
;;     %
(def (scan-antlr4-tokens (source : :string))
  (scan-antlr4-tokens-from source (string-length source) 0 '()))

(def (identifier-token? value (wanted : :string))
  => :boolean
  (if (and (antlr4-token? value)
           (eq? (token-kind value) 'identifier)
           (string=? (token-value value) wanted))
    #t #f))

(def (punctuation-token? value (wanted : :string))
  => :boolean
  (if (and (antlr4-token? value)
           (eq? (token-kind value) 'punctuation)
           (string=? (token-value value) wanted))
    #t #f))

;;; Balanced traversal is parser state, not a collection transform: depth
;;; controls the exact suffix returned to the declaration parser.
(def (skip-balanced-from (rest : :list) (depth : :fixnum) (opening : :string) (closing : :string))
  (unless (pair? rest)
    (error "unterminated ANTLR4 balanced block" opening closing))
  (cond
   ((punctuation-token? (car rest) opening)
    (skip-balanced-from (cdr rest) (+ depth 1) opening closing))
   ((and (= depth 1) (punctuation-token? (car rest) closing))
    (cdr rest))
   ((punctuation-token? (car rest) closing)
    (skip-balanced-from (cdr rest) (- depth 1) opening closing))
   (else
    (skip-balanced-from (cdr rest) depth opening closing))))

;; skip-balanced
;;   | doc m%
;;       Consumes one balanced token block and returns its exact suffix.
;;
;;       # Examples
;;
;;       ```scheme
;;       (skip-balanced (list (token 'punctuation "{")
;;                            (token 'punctuation "}")) "{" "}")
;;       ;; => ()
;;       ```
;;       Result: malformed or unterminated nesting fails closed.
;;     %
(def (skip-balanced tokens (opening : :string) (closing : :string))
  (unless (and (pair? tokens) (punctuation-token? (car tokens) opening))
    (error "ANTLR4 balanced block expected" opening))
  (skip-balanced-from (cdr tokens) 1 opening closing))

;;; Rule collection is likewise stateful: semicolons terminate only at depth
;;; zero, while the returned suffix remains owned by the top-level parser.
(def (collect-rule-expression-from rest (depth : :fixnum) (found : :list))
  (unless (pair? rest)
    (error "unterminated ANTLR4 rule"))
  (let (current (car rest))
    (cond
     ((and (zero? depth) (punctuation-token? current ";"))
      (values (reverse found) (cdr rest)))
     ((or (punctuation-token? current "(")
          (punctuation-token? current "[")
          (punctuation-token? current "{"))
      (collect-rule-expression-from
       (cdr rest) (+ depth 1) (cons current found)))
     ((or (punctuation-token? current ")")
          (punctuation-token? current "]")
          (punctuation-token? current "}"))
      (when (zero? depth)
        (error "unbalanced ANTLR4 rule expression" (token-value current)))
      (collect-rule-expression-from
       (cdr rest) (- depth 1) (cons current found)))
     (else
      (collect-rule-expression-from (cdr rest) depth (cons current found))))))

;; collect-rule-expression
;;   | doc m%
;;       Splits one rule expression at its first depth-zero semicolon.
;;
;;       # Examples
;;
;;       ```scheme
;;       (collect-rule-expression (list (token 'identifier "x")
;;                                      (token 'punctuation ";")))
;;       ;; => values: expression tokens and empty suffix
;;       ```
;;       Result: nested delimiters remain part of the returned expression.
;;     %
(def (collect-rule-expression tokens)
  (collect-rule-expression-from tokens 0 '()))
