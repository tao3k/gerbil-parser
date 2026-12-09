;;; Grammar IR to immutable parser-machine IR compilation.

(import (only-in ../schema +grammar-ir-schema+)
        (prefix-in ../runtime/parser-ir-data irdata-)
        (only-in ./lr-compiler compile-lr-spec)
        (only-in ../grammar/algebra
                 grammar-expression? grammar-expression-references
                 grammar-expression-terminals)
        (only-in ../grammar/lexical-algebra lexical-expression?))
(export compile-parser
        parser-ir-ref
        parser-ir-canonical)

;; Derive aliased roots from the entry rule; raw contracts retain catalog roots.
(def (require-root (syntax-kinds : :list) (rules : :list) (root-rule : :symbol))
  (when (null? syntax-kinds) (error "parser grammar requires a root syntax kind"))
  (let* ((expression (cadr (assq root-rule rules)))
         (kind (if (and (pair? expression) (eq? (car expression) 'alias))
                 (cadr expression) (caar syntax-kinds)))
         (row (assq kind syntax-kinds)))
    (unless (and row (eq? (cadr row) 'node))
      (error "parser entrypoint must publish a declared node root" root-rule kind))
    kind))

(def (row-names (rows : :list))
  (map car rows))

(def (require-known (names : :list) (known : :list) (owner : :symbol))
  (for-each
   (lambda (name)
     (unless (memq name known)
       (error "unresolved grammar identity" owner name)))
   names))

(def (validate-terminals (terminals : :list) (syntax-kinds : :list))
  (for-each
   (lambda (terminal)
     (let* ((kind (cadr terminal))
            (syntax-kind (assq kind syntax-kinds)))
       (unless syntax-kind
         (error "terminal references an unknown syntax kind"
                (car terminal) kind))
       (unless (eq? (cadr syntax-kind) 'token)
         (error "terminal syntax kind must be categorized as token"
                (car terminal) kind))))
   terminals))

(def (validate-lexical-rules (lexical-rules : :list) (terminals : :list))
  (let ((lexical-names (row-names lexical-rules))
        (terminal-names (row-names terminals)))
    (require-known lexical-names terminal-names 'lexical-rules)
    (require-known terminal-names lexical-names 'terminals)
    (for-each
     (lambda (row)
       (unless (lexical-expression? (cadr row))
         (error "invalid normalized lexical expression" (car row) (cadr row))))
     lexical-rules)))

(def (validate-rules (rules : :list) (terminals : :list))
  (when (null? rules)
    (error "parser grammar requires at least one production"))
  (let ((rule-names (row-names rules))
        (terminal-names (row-names terminals)))
    (for-each
     (lambda (row)
       (let (expression (cadr row))
         (unless (grammar-expression? expression)
           (error "invalid normalized grammar production" (car row)))
         (require-known
          (grammar-expression-references expression)
          rule-names
          (car row))
         (require-known
          (grammar-expression-terminals expression)
          terminal-names
          (car row))))
     rules)))

(def (validate-extras (extras : :list) (terminals : :list))
  (require-known (row-names extras) (row-names terminals) 'extras))

(def (flow-connected? flow) => :boolean
  (if (and (pair? flow)
           (equal? (car flow) '(source lexical))
           (equal? (cadr (car (reverse flow))) 'cst)
           (or (null? (cdr flow))
               (andmap (lambda (edge next-edge)
                         (equal? (cadr edge) (car next-edge)))
                       flow
                       (cdr flow))))
    #t #f))

(def (require-entrypoint (entrypoints : :list) (rules : :list))
  (when (null? entrypoints)
    (error "parser grammar requires an entrypoint"))
  (let (root-rule (caar entrypoints))
    (require-known (list root-rule) (row-names rules) 'entrypoint)
    root-rule))

(def (compile-parser grammar (construction 'lalr))
  (unless (and (list? grammar)
               (equal? (let (row (assq 'schema grammar))
                         (and row (cdr row)))
                       +grammar-ir-schema+))
    (error "compile-parser requires canonical Grammar IR v1" grammar))
  (using ((grammar :- :list) (construction : :symbol))
    (let* ((grammar-ir grammar)
           (syntax-kinds (parser-ir-ref grammar-ir 'syntax-kinds))
           (terminals (parser-ir-ref grammar-ir 'terminals))
           (lexical-rules (parser-ir-ref grammar-ir 'lexical-rules))
           (rules (parser-ir-ref grammar-ir 'rules))
           (extras (parser-ir-ref grammar-ir 'extras))
           (entrypoints (parser-ir-ref grammar-ir 'parser-entrypoints))
           (flow (parser-ir-ref grammar-ir 'flow))
           (conflict-policy
            (or (parser-ir-ref grammar-ir 'conflict-policy) 'reject))
           (case-insensitive?
            (if (parser-ir-ref grammar-ir 'case-insensitive?) #t #f)))
      (validate-terminals terminals syntax-kinds)
      (validate-lexical-rules lexical-rules terminals)
      (validate-rules rules terminals)
      (validate-extras extras terminals)
      (unless (flow-connected? flow)
        (error "parser flow must connect source through lexical to cst"))
      (list
       (cons 'schema "gerbil-parser.parser-ir.v1")
       (cons 'grammar (parser-ir-ref grammar-ir 'grammar))
       (cons 'compositionDigest
             (parser-ir-ref grammar-ir 'compositionDigest))
       (cons 'root-kind (require-root syntax-kinds rules (require-entrypoint entrypoints rules)))
       (cons 'root-rule (require-entrypoint entrypoints rules))
       (cons 'lr-spec
             (compile-lr-spec rules (require-entrypoint entrypoints rules)
                              conflict-policy case-insensitive? construction))
       (cons 'conflict-policy conflict-policy)
       (cons 'case-insensitive? case-insensitive?)
       (cons 'syntax-kinds syntax-kinds)
       (cons 'terminals terminals)
       (cons 'lexical-rules lexical-rules)
       (cons 'rules rules)
       (cons 'extras extras)
       (cons 'keywords (parser-ir-ref grammar-ir 'keywords))
       (cons 'parser-entrypoints entrypoints)
       (cons 'recoveries (parser-ir-ref grammar-ir 'recoveries))
       (cons 'flow flow)))))

(def parser-ir-ref irdata-parser-ir-ref)

(def (parser-ir-canonical (ir : :list))
  (call-with-output-string
   (lambda (port) (write ir port))))
