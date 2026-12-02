;;; -*- Gerbil -*-
;;; Canonical GrammarExpr v1 constructors and structural analysis.

(import (only-in :gerbil/runtime/syntax __AST-list?))

(export grammar-expression
        grammar-expression?
        grammar-expression-header?
        grammar-expression-kind
        grammar-expression-nullable?
        grammar-expression-fields
        grammar-expression-references
        grammar-expression-terminals)

;; Shared constructor arity and scalar metadata checks. Children are checked by
;; grammar-expression? or by the source-aware compiler traversal, not here.
(def (grammar-expression-header? value) => :boolean
  (if (and (__AST-list? value)
           (pair? value)
           (case (car value)
             ((empty) (null? (cdr value)))
             ((layout-end)
              (every (lambda (boundary)
                       (and (string? boundary) (positive? (string-length boundary))))
                     (cdr value)))
             ((literal layout-start layout-next)
              (and (= (length value) 2)
                   (string? (cadr value))
                   (positive? (string-length (cadr value)))))
             ((token reference)
              (and (= (length value) 2) (symbol? (cadr value))))
             ((sequence choice) (pair? (cdr value)))
             ((optional repeat repeat1) (= (length value) 2))
             ((field alias)
              (and (= (length value) 3) (symbol? (cadr value))))
             ((precedence)
              (and (= (length value) 4)
                   (memq (cadr value) '(none left right dynamic))
                   (integer? (caddr value))))
             (else #f)))
    #t #f))

(def (grammar-expression? value) => :boolean
  (if (and (grammar-expression-header? value)
           (case (car value)
             ((sequence choice) (grammar-expressions? (cdr value)))
             ((optional repeat repeat1) (grammar-expression? (cadr value)))
             ((field alias) (grammar-expression? (caddr value)))
             ((precedence) (grammar-expression? (cadddr value)))
             (else #t)))
    #t #f))

(def (grammar-expressions? expressions) => :boolean
  (if (let loop ((rest expressions))
        (or (null? rest)
            (and (grammar-expression? (car rest))
                 (loop (cdr rest)))))
    #t #f))

(def (require-expression expression (owner : :symbol))
  (unless (grammar-expression? expression)
    (error "invalid grammar expression" owner expression))
  expression)

(def (grammar-empty) => :pair
  '(empty))

(def (grammar-literal value)
  (unless (and (string? value) (positive? (string-length value)))
    (error "grammar literal must be a non-empty string" value))
  (list 'literal value))

(def (grammar-layout-marker role value)
  (unless (and (memq role '(layout-start layout-next))
               (string? value) (positive? (string-length value)))
    (error "layout marker must be a non-empty literal" role value))
  (list role value))

(def (grammar-layout-end (boundaries '()))
  (let (expression (cons 'layout-end boundaries))
    (require-expression expression 'layout-end)))

(def (grammar-token name)
  (unless (symbol? name)
    (error "grammar token reference must be a symbol" name))
  (list 'token name))

(def (grammar-reference name)
  (unless (symbol? name)
    (error "grammar rule reference must be a symbol" name))
  (list 'reference name))

(def (grammar-sequence expressions)
  (unless (and (pair? expressions) (grammar-expressions? expressions))
    (error "grammar sequence requires one or more expressions" expressions))
  (cons 'sequence expressions))

(def (grammar-choice expressions)
  (unless (and (pair? expressions) (grammar-expressions? expressions))
    (error "grammar choice requires one or more expressions" expressions))
  (cons 'choice expressions))

(def (grammar-optional expression)
  (list 'optional (require-expression expression 'optional)))

(def (grammar-repeat expression)
  (require-expression expression 'repeat)
  (when (grammar-expression-nullable? expression)
    (error "grammar repeat operand must consume input" expression))
  (list 'repeat expression))

(def (grammar-repeat1 expression)
  (require-expression expression 'repeat1)
  (when (grammar-expression-nullable? expression)
    (error "grammar repeat1 operand must consume input" expression))
  (list 'repeat1 expression))

(def (grammar-field name expression)
  (unless (symbol? name)
    (error "grammar field name must be a symbol" name))
  (list 'field name (require-expression expression 'field)))

(def (grammar-alias name expression)
  (unless (symbol? name)
    (error "grammar alias must be a symbol" name))
  (list 'alias name (require-expression expression 'alias)))

(def (grammar-precedence direction rank expression)
  (unless (memq direction '(none left right dynamic))
    (error "unknown grammar precedence direction" direction))
  (unless (integer? rank)
    (error "grammar precedence rank must be an integer" rank))
  (list 'precedence direction rank
        (require-expression expression 'precedence)))

;;; Expands the closed grammar algebra while preserving declared child order.
;;; Each template delegates validation and runtime data construction to ordinary helpers.
;; grammar-expression
;;   : (-> Syntax Syntax)
;;   | doc m%
;;       `grammar-expression` expands one declarative grammar expression.
;;
;;       # Examples
;;
;;       ```scheme
;;       (grammar-expression (seq (token Identifier)))
;;       ;; => canonical sequence expression
;;       ```
;;     %
(defrules grammar-expression
  (empty literal layout-start layout-next layout-end
   token reference seq choice optional repeat repeat1
   field alias prec none left right dynamic)
  ((_ (empty))
   (grammar-empty))
  ((_ (literal value))
   (grammar-literal value))
  ((_ (layout-start value))
   (grammar-layout-marker 'layout-start value))
  ((_ (layout-next value))
   (grammar-layout-marker 'layout-next value))
  ((_ (layout-end boundary ...))
   (grammar-layout-end (list boundary ...)))
  ((_ (token name))
   (grammar-token 'name))
  ((_ (reference name))
   (grammar-reference 'name))
  ((_ (seq expression ...))
   (grammar-sequence (list (grammar-expression expression) ...)))
  ((_ (choice expression ...))
   (grammar-choice (list (grammar-expression expression) ...)))
  ((_ (optional expression))
   (grammar-optional (grammar-expression expression)))
  ((_ (repeat expression))
   (grammar-repeat (grammar-expression expression)))
  ((_ (repeat1 expression))
   (grammar-repeat1 (grammar-expression expression)))
  ((_ (field name expression))
   (grammar-field 'name (grammar-expression expression)))
  ((_ (alias name expression))
   (grammar-alias 'name (grammar-expression expression)))
  ((_ (prec none rank expression))
   (grammar-precedence 'none rank (grammar-expression expression)))
  ((_ (prec left rank expression))
   (grammar-precedence 'left rank (grammar-expression expression)))
  ((_ (prec right rank expression))
   (grammar-precedence 'right rank (grammar-expression expression)))
  ((_ (prec dynamic rank expression))
   (grammar-precedence 'dynamic rank (grammar-expression expression))))

(def (grammar-expression-kind expression)
  (car (require-expression expression 'kind)))

;; grammar-expression-nullable?
;;   | doc m%
;;       `grammar-expression-nullable?` decides whether an expression accepts empty input.
;;
;;       # Examples
;;
;;       ```scheme
;;       (grammar-expression-nullable? (grammar-empty))
;;       ;; => #t
;;       ```
;;     %
(def (grammar-expression-nullable? expression) => :boolean
  (require-expression expression 'nullable)
  (case (car expression)
    ((empty layout-end optional repeat) #t)
    ((sequence)
     (if (let loop ((rest (cdr expression)))
           (or (null? rest)
               (and (grammar-expression-nullable? (car rest))
                    (loop (cdr rest)))))
       #t #f))
    ((choice)
     (if (let loop ((rest (cdr expression)))
           (and (pair? rest)
                (or (grammar-expression-nullable? (car rest))
                    (loop (cdr rest)))))
       #t #f))
    ((field alias) (grammar-expression-nullable? (caddr expression)))
    ((precedence) (grammar-expression-nullable? (cadddr expression)))
    ((repeat1) (grammar-expression-nullable? (cadr expression)))
    (else #f)))

(def (grammar-expression-collect expression (wanted : :symbol))
  (require-expression expression 'collect)
  (case (car expression)
    ((reference token)
     (if (eq? (car expression) wanted) (list (cadr expression)) '()))
    ((sequence choice)
     (apply append
            (map (lambda (child)
                   (grammar-expression-collect child wanted))
                 (cdr expression))))
    ((optional repeat repeat1)
     (grammar-expression-collect (cadr expression) wanted))
    ((field)
     (let (nested (grammar-expression-collect (caddr expression) wanted))
       (if (eq? wanted 'field)
         (cons (cadr expression) nested)
         nested)))
    ((alias)
     (grammar-expression-collect (caddr expression) wanted))
    ((precedence)
     (grammar-expression-collect (cadddr expression) wanted))
    (else '())))

(def (grammar-expression-references expression)
  (grammar-expression-collect expression 'reference))

(def (grammar-expression-fields expression)
  (grammar-expression-collect expression 'field))

(def (grammar-expression-terminals expression)
  (grammar-expression-collect expression 'token))
