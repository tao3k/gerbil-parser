;;; -*- Gerbil -*-
;;; Lossless-enough ANTLR4 grammar catalog used only at language compilation.

(import :gerbil-parser/src/runtime/identity
        (only-in ./antlr4-source-lexer
                 antlr4-tokens-from-datum
                 antlr4-tokens->datum
                 collect-rule-expression
                 identifier-token?
                 punctuation-token?
                 scan-antlr4-tokens
                 skip-balanced
                 token-kind
                 token-value))
(export antlr4-rule antlr4-source +antlr4-source-schema+
        antlr4-rule?
        antlr4-rule-name
        antlr4-rule-kind
        antlr4-rule-fragment?
        antlr4-rule-expression
        antlr4-rule-references
        antlr4-source?
        antlr4-source-language
        antlr4-source-version
        antlr4-source-commit
        antlr4-source-digest
        antlr4-source-name
        antlr4-source-options
        antlr4-source-rules
        antlr4-source-parser-rules
        antlr4-source-lexer-rules
        antlr4-source-rule
        antlr4-source-parser-grammar-rules
        antlr4-source-parser-syntax-kinds
        antlr4-source-parser-literals
        antlr4-source-declaration-sources
        antlr4-source->datum
        antlr4-source-from-datum
        parse-antlr4-source
        parse-antlr4-source/expected)

(def +antlr4-source-schema+ "gerbil-parser.antlr4-source.v1")

(defstruct antlr4-rule
  ((name :- :string) (kind :- :symbol) (fragment? :- :boolean)
   (expression :- :list) (references :- :list))
  transparent: #t final: #t)
(defstruct antlr4-source
  ((schema :- :string) (language :- :string) (version :- :string)
   (commit :- :string) (digest :- :string) (name :- :string)
   (options :- :list) (rules :- :list))
  transparent: #t final: #t)

(def (uppercase-rule-name? name)
  => :boolean
  (if (and (positive? (string-length name))
           (char-upper-case? (string-ref name 0)))
    #t #f))

(def (string-member? (value : :string) (items : :list))
  => :boolean
  (if (and (pair? items)
           (or (string=? value (car items))
               (string-member? value (cdr items))))
    #t #f))

(def (unique-strings-from (rest : :list) (found : :list))
  (if (null? rest)
    (reverse found)
    (unique-strings-from
     (cdr rest)
     (if (string-member? (car rest) found)
       found
       (cons (car rest) found)))))

(def (unique-strings (items : :list))
  (unique-strings-from items '()))

(def (expression-before-command-from (rest : :list) (found : :list))
  (if (or (null? rest) (punctuation-token? (car rest) "->"))
    (reverse found)
    (expression-before-command-from (cdr rest) (cons (car rest) found))))

(def (expression-before-command (expression : :list))
  (expression-before-command-from expression '()))

(def (reference-token? previous current next)
  => :boolean
  (if (and (eq? (token-kind current) 'identifier)
           (not (and previous (punctuation-token? previous "#")))
           (not (and next
                     (or (punctuation-token? next "=")
                         (punctuation-token? next "+="))))
           (not (string=? (token-value current) "options")))
    #t #f))

(def (expression-references-from (rest : :list) previous (found : :list))
  (if (null? rest)
    (unique-strings (reverse found))
    (let* ((current (car rest))
           (next (and (pair? (cdr rest)) (cadr rest))))
      (expression-references-from
       (cdr rest) current
       (if (reference-token? previous current next)
         (cons (token-value current) found)
         found)))))

(def (expression-references (expression : :list))
  (expression-references-from (expression-before-command expression) #f '()))

(def (parse-rule (tokens : :list) (fragment? : :boolean))
  (unless (and (pair? tokens) (eq? (token-kind (car tokens)) 'identifier))
    (error "ANTLR4 rule name expected"))
  (let* ((name (token-value (car tokens)))
         (after-name (cdr tokens))
         (after-options
          (if (and (pair? after-name)
                   (identifier-token? (car after-name) "options"))
            (skip-balanced (cdr after-name) "{" "}")
            after-name)))
    (unless (and (pair? after-options)
                 (punctuation-token? (car after-options) ":"))
      (error "ANTLR4 rule separator expected" name))
    (let-values (((expression rest)
                  (collect-rule-expression (cdr after-options))))
      (values
       (make-antlr4-rule
        name
        (if (or fragment? (uppercase-rule-name? name)) 'lexer 'parser)
        fragment?
        expression
        (expression-references expression))
       rest))))

(def (parse-top-level-from (name : :string) (rest : :list) (options : :list) (rules : :list))
  (cond
   ((null? rest) (values name (reverse options) (reverse rules)))
   ((identifier-token? (car rest) "options")
    (unless (pair? (cdr rest))
      (error "ANTLR4 options block expected"))
    (parse-top-level-from
     name (skip-balanced (cdr rest) "{" "}")
     (cons 'options options) rules))
   ((identifier-token? (car rest) "fragment")
    (let-values (((rule next) (parse-rule (cdr rest) #t)))
      (parse-top-level-from name next options (cons rule rules))))
   ((eq? (token-kind (car rest)) 'identifier)
    (let-values (((rule next) (parse-rule rest #f)))
      (parse-top-level-from name next options (cons rule rules))))
   (else
    (error "unexpected ANTLR4 top-level token" (car rest)))))

(def (parse-top-level (tokens : :list))
  (unless (and (pair? tokens) (identifier-token? (car tokens) "grammar")
               (pair? (cdr tokens))
               (eq? (token-kind (cadr tokens)) 'identifier)
               (pair? (cddr tokens))
               (punctuation-token? (caddr tokens) ";"))
    (error "ANTLR4 grammar header expected"))
  (parse-top-level-from (token-value (cadr tokens))
                        (cdddr tokens) '() '()))

(def (rule-names (rules : :list))
  (map antlr4-rule-name rules))

(def (validate-rules (rules : :list))
  => :list
  ;; Build the catalog once.  The former implementation filtered the complete
  ;; rule-name list once per rule and then linearly scanned it for every
  ;; reference, making admission quadratic for full language grammars.
  (let (catalog (make-table test: equal?))
    (for-each
     (lambda (rule)
       (let (name (antlr4-rule-name rule))
         (when (table-ref catalog name #f)
           (error "duplicate ANTLR4 rule" name))
         (table-set! catalog name rule)))
     rules)
    (for-each
     (lambda (rule)
       (let (name (antlr4-rule-name rule))
         (for-each
          (lambda (reference)
            (unless (or (string=? reference "EOF")
                        (table-ref catalog reference #f))
              (error "unresolved ANTLR4 rule reference" name reference)))
          (antlr4-rule-references rule))))
     rules)
    rules))

(def (parse-antlr4-source language version commit source)
  => antlr4-source
  (unless (and (string? language) (string? version) (string? commit)
               (string? source))
    (error "ANTLR4 source identity and content must be strings"))
  (using ((language :- :string) (version :- :string)
          (commit :- :string) (source :- :string))
    (let-values (((name options rules)
                  (parse-top-level (scan-antlr4-tokens source))))
      (make-antlr4-source
       +antlr4-source-schema+ language version commit (sha256-text source)
       name options (validate-rules rules)))))

(def (parse-antlr4-source/expected language version commit (expected-digest : :string) source)
  => antlr4-source
  (let (catalog (parse-antlr4-source language version commit source))
    (unless (string=? (antlr4-source-digest catalog) expected-digest)
      (error "ANTLR4 source digest mismatch"
             expected-digest (antlr4-source-digest catalog)))
    catalog))

(def (antlr4-source-parser-rules (source : antlr4-source))
  (filter (lambda (rule) (eq? (antlr4-rule-kind rule) 'parser))
          (antlr4-source-rules source)))

(def (antlr4-source-lexer-rules (source : antlr4-source))
  (filter (lambda (rule) (eq? (antlr4-rule-kind rule) 'lexer))
          (antlr4-source-rules source)))

(def (antlr4-source-rule (source : antlr4-source) (name : :string))
  (find (lambda (rule) (string=? (antlr4-rule-name rule) name))
        (antlr4-source-rules source)))

(def (antlr4-source-rule-index (source : antlr4-source))
  => :table
  (let (index (make-table test: equal?))
    (for-each
     (lambda (rule)
       (table-set! index (antlr4-rule-name rule) rule))
     (antlr4-source-rules source))
    index))

(def (antlr4-rule->datum (rule : antlr4-rule))
  (list (antlr4-rule-name rule)
        (antlr4-rule-kind rule)
        (antlr4-rule-fragment? rule)
        (antlr4-tokens->datum (antlr4-rule-expression rule))
        (antlr4-rule-references rule)))

(def (antlr4-source->datum (source : antlr4-source))
  (list +antlr4-source-schema+
        (antlr4-source-language source)
        (antlr4-source-version source)
        (antlr4-source-commit source)
        (antlr4-source-digest source)
        (antlr4-source-name source)
        (antlr4-source-options source)
        (map antlr4-rule->datum (antlr4-source-rules source))))

(def (antlr4-source-from-datum value)
  => antlr4-source
  (unless (and (list? value) (= (length value) 8)
               (string=? (car value) +antlr4-source-schema+))
    (error "invalid materialized ANTLR4 source v1" value))
  (make-antlr4-source
   (car value) (cadr value) (caddr value) (cadddr value)
   (list-ref value 4) (list-ref value 5) (list-ref value 6)
   (map (lambda (row)
          (make-antlr4-rule
           (car row) (cadr row) (caddr row)
           (antlr4-tokens-from-datum (list-ref row 3))
           (list-ref row 4)))
        (list-ref value 7))))

(def (antlr4-empty)
  => :pair
  '(empty))

(def (antlr4-sequence (expressions : :list))
  (cond
   ((null? expressions) (antlr4-empty))
   ((null? (cdr expressions)) (car expressions))
   (else (cons 'sequence expressions))))

(def (antlr4-choice (expressions : :list))
  (cond
   ((null? expressions) (antlr4-empty))
   ((null? (cdr expressions)) (car expressions))
   (else (cons 'choice expressions))))

(def (parse-expression-choice-from (rest : :list) (resolve : :procedure) (alternatives : :list))
  (let-values (((sequence next) (parse-expression-sequence rest resolve)))
    (if (and (pair? next) (punctuation-token? (car next) "|"))
      (parse-expression-choice-from
       (cdr next) resolve (cons sequence alternatives))
      (values (antlr4-choice (reverse (cons sequence alternatives))) next))))

(def (parse-expression-choice (tokens : :list) (resolve : :procedure))
  (parse-expression-choice-from tokens resolve '()))

(def (parse-expression-sequence-from (rest : :list) (resolve : :procedure) (expressions : :list))
  (cond
   ((or (null? rest)
        (punctuation-token? (car rest) "|")
        (punctuation-token? (car rest) ")"))
    (values (antlr4-sequence (reverse expressions)) rest))
   ((punctuation-token? (car rest) "#")
    (unless (and (pair? (cdr rest))
                 (eq? (token-kind (cadr rest)) 'identifier))
      (error "ANTLR4 alternative label expected"))
    (values (antlr4-sequence (reverse expressions)) (cddr rest)))
   (else
    (let-values (((expression next) (parse-expression-postfix rest resolve)))
      (parse-expression-sequence-from
       next resolve (cons expression expressions))))))

(def (parse-expression-sequence (tokens : :list) (resolve : :procedure))
  (parse-expression-sequence-from tokens resolve '()))

(def (postfix-tail (rest : :pair))
  (let (tail (cdr rest))
    (if (and (pair? tail) (punctuation-token? (car tail) "?"))
      (cdr tail)
      tail)))

(def (apply-expression-postfix atom (rest : :pair))
  (let (operator (token-value (car rest)))
    (cond
     ((string=? operator "?")
      (values (list 'optional atom) (cdr rest)))
     ((string=? operator "*")
      (values (list 'repeat atom) (postfix-tail rest)))
     ((string=? operator "+")
      (values (list 'repeat1 atom) (postfix-tail rest)))
     (else (values atom rest)))))

(def (parse-expression-postfix (tokens : :list) (resolve : :procedure))
  (let-values (((atom rest) (parse-expression-atom tokens resolve)))
    (cond
     ((null? rest) (values atom rest))
     ((not (eq? (token-kind (car rest)) 'punctuation))
      (values atom rest))
     (else (apply-expression-postfix atom rest)))))

(def (parse-expression-atom (tokens : :list) (resolve : :procedure))
  (unless (pair? tokens)
    (error "ANTLR4 expression atom expected"))
  (let ((current (car tokens))
        (next (and (pair? (cdr tokens)) (cadr tokens))))
    (cond
     ((eq? (token-kind current) 'literal)
      (values (list 'literal (token-value current)) (cdr tokens)))
     ((eq? (token-kind current) 'identifier)
      (if (and next
               (or (punctuation-token? next "=")
                   (punctuation-token? next "+=")))
        (let-values (((value rest)
                      (parse-expression-postfix (cddr tokens) resolve)))
          (values (list 'field (string->symbol (token-value current)) value)
                  rest))
        (values (resolve (token-value current)) (cdr tokens))))
     ((punctuation-token? current "(")
      (let-values (((expression rest)
                    (parse-expression-choice (cdr tokens) resolve)))
        (unless (and (pair? rest) (punctuation-token? (car rest) ")"))
          (error "unterminated ANTLR4 grouped expression"))
        (values expression (cdr rest))))
     (else
      (error "unsupported ANTLR4 expression atom" current)))))

(def (parse-rule-grammar-expression (rule : antlr4-rule) (resolve : :procedure))
  (let-values (((expression rest)
                (parse-expression-choice
                 (expression-before-command (antlr4-rule-expression rule))
                 resolve)))
    (unless (null? rest)
      (error "unconsumed ANTLR4 rule expression"
             (antlr4-rule-name rule) rest))
    expression))

(def (string-contains-from? (text : :string) (fragment : :string)
                            (offset : :fixnum) (text-length : :fixnum)
                            (fragment-length : :fixnum))
  => :boolean
  (if (and (<= (+ offset fragment-length) text-length)
           (or (string=? (substring text offset (+ offset fragment-length))
                         fragment)
               (string-contains-from?
                text fragment (+ offset 1) text-length fragment-length)))
    #t #f))

(def (string-contains? (text : :string) (fragment : :string))
  => :boolean
  (string-contains-from?
   text fragment 0 (string-length text) (string-length fragment)))

(def (constant-lexer-expression (rule-index : :table) (name : :string) (seen : :list))
  (and (not (string-member? name seen))
       (let (rule (table-ref rule-index name #f))
         (and rule
              (eq? (antlr4-rule-kind rule) 'lexer)
              (with-catch
               (lambda (_) #f)
               (lambda ()
                 (parse-rule-grammar-expression
                  rule
                  (lambda (reference)
                    (or (constant-lexer-expression
                         rule-index reference (cons name seen))
                        (error "non-constant lexer rule" reference))))))))))

(def (parser-terminal-expression (rule-index : :table) (name : :string) (token-bindings : :list))
  (def (lower (name : :string) (seen : :list))
    (cond
     ((string=? name "EOF") (antlr4-empty))
     ((constant-lexer-expression rule-index name '()) => values)
     ((assoc name token-bindings) => cdr)
     ((string-member? name seen)
      (error "cyclic ANTLR4 lexer rule" name))
     (else
      (let (rule (table-ref rule-index name #f))
        (unless (and rule (eq? (antlr4-rule-kind rule) 'lexer))
          (error "ANTLR4 lexer rule expected" name))
        (with-catch
         (lambda (_)
           (error "ANTLR4 lexer token requires an explicit lexical binding"
                  name))
         (lambda ()
           (parse-rule-grammar-expression
            rule
            (lambda (reference)
              (lower reference (cons name seen))))))))))
  (lower name '()))

;; ANTLR alternatives are ordered decisions, including outside direct left
;; recursion. Project every alternative rank into the native LR precedence
;; model used by this adapter. This projection avoids an unordered fork for
;; the admitted controls; it is not a general proof of ANTLR decision equivalence.
(def (apply-antlr-precedence-from (rest : :list) (rank : :fixnum) (found : :list))
  (if (null? rest)
    (reverse found)
    (let (alternative (car rest))
      (apply-antlr-precedence-from
       (cdr rest) (- rank 1)
       (cons (list 'precedence 'left rank alternative) found)))))

(def (apply-antlr-precedence expression)
  (if (and (pair? expression) (eq? (car expression) 'choice))
    (let (alternatives (cdr expression))
      (cons 'choice
            (apply-antlr-precedence-from
             alternatives (length alternatives) '())))
    expression))

;;; ANTLR direct-left-recursive precedence belongs to the surrounding
;;; alternative.  When an operator is factored through a parser rule (for
;;; example `expression compOp expression`), leaving that reference opaque
;;; makes the referenced rule's local alternative rank leak into the LR shift
;;; action.  Inline only finite terminal parser rules at that operator site,
;;; retaining their alias so the CST stays source-faithful.
(def (antlr4-terminal-expression? expression)
  => :boolean
  (if (case (car expression)
        ((empty literal token) #t)
        ((field alias) (antlr4-terminal-expression? (caddr expression)))
        ((optional repeat repeat1)
         (antlr4-terminal-expression? (cadr expression)))
        ((choice sequence)
         (andmap antlr4-terminal-expression? (cdr expression)))
        ((precedence)
         (antlr4-terminal-expression? (cadddr expression)))
        (else #f))
    #t #f))

(def (inline-antlr4-terminal-reference expression (rule-index : :table) (resolve : :procedure))
  (if (and (pair? expression) (eq? (car expression) 'reference))
    (let* ((name (symbol->string (cadr expression)))
           (rule (table-ref rule-index name #f)))
      (if (and rule (eq? (antlr4-rule-kind rule) 'parser))
        (let (candidate (parse-rule-grammar-expression rule resolve))
          (if (antlr4-terminal-expression? candidate)
            (list 'alias (upper-initial-symbol name) candidate)
            expression))
        expression))
    expression))

(def (inline-antlr4-left-recursive-operators (owner : :symbol) expression (rule-index : :table) (resolve : :procedure))
  (def owner-reference (list 'reference owner))
  (def (inline-alternative alternative)
    (if (and (pair? alternative)
             (eq? (car alternative) 'sequence)
             (pair? (cdr alternative))
             (equal? (cadr alternative) owner-reference)
             (member owner-reference (cddr alternative)))
      (cons 'sequence
            (map (lambda (operand)
                   (if (equal? operand owner-reference)
                     operand
                     (inline-antlr4-terminal-reference
                      operand rule-index resolve)))
                 (cdr alternative)))
      alternative))
  (if (and (pair? expression) (eq? (car expression) 'choice))
    (cons 'choice (map inline-alternative (cdr expression)))
    (inline-alternative expression)))

;; Nonliteral terminals require the importing language's explicit profile.
(def (antlr4-source-parser-grammar-rules (source : antlr4-source) (token-bindings '()))
  (unless (and (list? token-bindings)
               (andmap (lambda (row) (and (pair? row) (string? (car row))
                                          (pair? (cdr row)))) token-bindings)
               (let loop ((rows token-bindings) (seen '()))
                 (or (null? rows)
                     (and (not (member (caar rows) seen))
                          (loop (cdr rows) (cons (caar rows) seen))))))
    (error "invalid or duplicate ANTLR4 lexical bindings" token-bindings))
  (let ((rule-index (antlr4-source-rule-index source))
        (terminal-cache (make-table test: equal?)))
    (def (resolve (reference : :string))
      (if (uppercase-rule-name? reference)
        (or (table-ref terminal-cache reference #f)
            (let (expression
                  (parser-terminal-expression rule-index reference token-bindings))
              (table-set! terminal-cache reference expression)
              expression))
        (list 'reference (string->symbol reference))))
    (map
     (lambda (rule)
       (let* ((name (string->symbol (antlr4-rule-name rule)))
              (expression (parse-rule-grammar-expression rule resolve))
              (expression
               (inline-antlr4-left-recursive-operators
                name expression rule-index resolve)))
         (list name
               (list 'alias
                     (upper-initial-symbol (antlr4-rule-name rule))
                     (apply-antlr-precedence expression)))))
     (antlr4-source-parser-rules source))))

(def (upper-initial-symbol (name : :string))
  (let (copy (string-copy name))
    (string-set! copy 0 (char-upcase (string-ref copy 0)))
    (string->symbol copy)))

(def (antlr4-source-parser-syntax-kinds (source : antlr4-source))
  (map (lambda (rule)
         (list (upper-initial-symbol (antlr4-rule-name rule)) 'node '()))
       (antlr4-source-parser-rules source)))

(def (grammar-literals (expression : :pair))
  (case (car expression)
    ((literal) (list (cadr expression)))
    ((sequence choice)
     (apply append (map grammar-literals (cdr expression))))
    ((optional repeat repeat1)
     (grammar-literals (cadr expression)))
    ((field alias)
     (grammar-literals (caddr expression)))
    ((precedence)
     (grammar-literals (cadddr expression)))
    (else '())))

(def (antlr4-source-parser-literals (source : antlr4-source) (token-bindings '()))
  (unique-strings
   (apply append
          (map (lambda (row) (grammar-literals (cadr row)))
               (antlr4-source-parser-grammar-rules source token-bindings)))))

;;; ANTLR rule names remain native grammar names in Bound Grammar IR.  The
;;; catalog currently owns rule identity but not token offsets, so location is
;;; an explicit path-plus-rule coordinate rather than a fabricated line.
(def (antlr4-source-declaration-sources (source : antlr4-source) (path : :string))
  (list
   (cons
    'rule
    (map (lambda (rule)
           (let (name (string->symbol (antlr4-rule-name rule)))
             (cons
              name
              (list (cons 'path path)
                    (cons 'location
                          (string-append path "#" (antlr4-rule-name rule)))
                    (cons 'rule name)
                    (cons 'generated? #t)))))
         (antlr4-source-parser-rules source)))))
