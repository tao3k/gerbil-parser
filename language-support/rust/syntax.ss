;;; -*- Gerbil -*-
;;; Restricted Rust syntax values for deterministic AOT table generation.

(import :std/encoding/json)

(export rust-field rust-array-form rust-some-form rust-none-form rust-number-form rust-string-form rust-identifier-form rust-module-form rust-block-form rust-function-form rust-let-form rust-call-form rust-method-form rust-tuple-index-form rust-before-form rust-after-form rust-first-word-form rust-words-form rust-any-form rust-fold-form rust-empty-form rust-string-in-form rust-single-ascii-uppercase-form rust-unsigned-at-most-form rust-if-form rust-binary-form rust-line-event-function-form rust-event-node-form rust-event-token-form rust-event-if-form rust-struct rust-static rust-array rust-some rust-none
        rust-number rust-string rust-identifier rust-module rust-render
        write-rust-module write-rust-syntax
        rust-function-ir-json write-rust-function-ir
        rust-function rust-function-value rust-block rust-let rust-call rust-method
        rust-tuple-index rust-before rust-after rust-first-word
        rust-words rust-any rust-fold
        rust-empty rust-string-in rust-single-ascii-uppercase
        rust-unsigned-at-most rust-if
        rust-binary
        rust-line-event-function rust-event-node rust-event-token rust-event-if
        rust-line-event-function-form? rust-line-event-function-form-name
        rust-line-event-function-form-root rust-line-event-function-form-body
        rust-line-event-function-form-digest
        rust-event-node-form? rust-event-node-form-kind
        rust-event-node-form-children rust-event-token-form?
        rust-event-if-form? rust-event-if-form-condition
        rust-event-if-form-consequent rust-event-if-form-alternate
        rust-function-form? rust-function-form-name
        rust-function-form-parameters rust-function-form-result
        rust-function-form-body rust-block-form? rust-block-form-statements
        rust-block-form-result rust-let-form? rust-let-form-name
        rust-let-form-value
        rust-method-form? rust-method-form-method
        rust-first-word-form? rust-tuple-index-form?
        rust-string-in-form?
        rust-any-form? rust-empty-form?
        rust-if-form? rust-if-form-condition rust-if-form-alternate
        rust-struct-form? rust-struct-form-name rust-struct-form-fields
        rust-field-name rust-field-value
        rust-array-form? rust-array-form-values
        rust-string-form? rust-string-form-value
        rust-identifier-form? rust-identifier-form-value
        rust-some-form? rust-some-form-value
        rust-number-form? rust-number-form-value
        rust-module-form? rust-module-form-item rust-module-form-origin
        rust-static-form? rust-static-form-value)

(defstruct rust-field ((name :- :symbol) value) transparent: #t final: #t)
(defstruct rust-struct-form ((name :- :symbol) (fields :- :list)) transparent: #t final: #t)
(defstruct rust-static-form ((name :- :symbol) (type :- :symbol) value) transparent: #t final: #t)
(defstruct rust-array-form ((values :- :list)) transparent: #t final: #t)
(defstruct rust-some-form (value) transparent: #t final: #t)
(defstruct rust-none-form () transparent: #t final: #t)
(defstruct rust-number-form ((value :- :number)) transparent: #t final: #t)
(defstruct rust-string-form ((value :- :string)) transparent: #t final: #t)
(defstruct rust-identifier-form (value) transparent: #t final: #t)
(defstruct rust-module-form ((imports :- :list) item (origin :- :string)) transparent: #t final: #t)
(defstruct rust-block-form ((statements :- :list) result) transparent: #t final: #t)
(defstruct rust-function-form
  ((name :- :symbol) (parameters :- :list) (result :- :string) (body :- rust-block-form))
  transparent: #t final: #t)
(defstruct rust-let-form (name value) transparent: #t final: #t)
(defstruct rust-call-form (callee (arguments :- :list)) transparent: #t final: #t)
(defstruct rust-method-form (receiver method (arguments :- :list)) transparent: #t final: #t)
(defstruct rust-tuple-index-form (tuple (index :- :integer)) transparent: #t final: #t)
(defstruct rust-before-form (value delimiter (owned? :- :boolean)) transparent: #t final: #t)
(defstruct rust-after-form (value delimiter) transparent: #t final: #t)
(defstruct rust-first-word-form (value) transparent: #t final: #t)
(defstruct rust-words-form (value) transparent: #t final: #t)
(defstruct rust-any-form (collection (variable :- :string) body slice?) transparent: #t final: #t)
(defstruct rust-fold-form (iterator (accumulator :- :symbol) (item :- :symbol) initial step) transparent: #t final: #t)
(defstruct rust-empty-form (value) transparent: #t final: #t)
(defstruct rust-string-in-form (value collection) transparent: #t final: #t)
(defstruct rust-single-ascii-uppercase-form (value) transparent: #t final: #t)
(defstruct rust-unsigned-at-most-form (value (maximum :- :integer)) transparent: #t final: #t)
(defstruct rust-if-form (condition consequent alternate) transparent: #t final: #t)
(defstruct rust-binary-form ((operator :- :string) left right) transparent: #t final: #t)
(defstruct rust-line-event-function-form
  ((name :- :symbol) (root :- :integer) body (digest :- :string))
  transparent: #t final: #t)
(defstruct rust-event-node-form (kind (children :- :list)) transparent: #t final: #t)
(defstruct rust-event-token-form (kind start end) transparent: #t final: #t)
(defstruct rust-event-if-form (condition consequent alternate) transparent: #t final: #t)

;; The macro admits only named fields. Callers build Rust syntax values, not
;; snippets of Rust text; the renderer is the sole textual boundary.
(defrules rust-struct ()
  ((_ name (field value) ...)
   (make-rust-struct-form 'name
                     (list (make-rust-field 'field value) ...))))

(defrules rust-static ()
  ((_ name type value)
   (make-rust-static-form 'name 'type value)))

(def (rust-array (items : :list)) => rust-array-form (make-rust-array-form items))
(def (rust-some value) => rust-some-form (make-rust-some-form value))
(def (rust-none) => rust-none-form (make-rust-none-form))
(def (rust-number (value : :number)) => rust-number-form (make-rust-number-form value))
(def (rust-string (value : :string)) => rust-string-form (make-rust-string-form value))
(def (rust-identifier value) => rust-identifier-form (make-rust-identifier-form value))
;; Required arity keeps compiled cross-module callers on the same symbol;
;; an optional origin compiled one caller to an undefined rust-module__%.
(def (rust-module (imports : :list) item origin)
  => rust-module-form
  (unless (and (string? origin) (not (string-contains origin "\n")))
    (error "invalid Rust module origin" origin))
  (make-rust-module-form imports item origin))

;; A bounded function surface for pure Scheme algorithms lowered ahead of time.
;; Parameters and result types are explicit: the renderer never infers Rust
;; types or accepts a pre-rendered function body.
(defrules rust-function ()
  ((_ name ((parameter type) ...) result body)
   (rust-function-value 'name
                        (list (cons 'parameter type) ...)
                        result body)))

(def (rust-function-value name parameters result body)
  => rust-function-form
  (unless (and (symbol? name)
               (list? parameters)
               (andmap (lambda (parameter)
                         (and (pair? parameter)
                              (symbol? (car parameter))
                              (string? (cdr parameter))
                              (> (string-length (cdr parameter)) 0)))
                       parameters)
               (string? result) (> (string-length result) 0)
               (rust-block-form? body))
    (error "invalid Rust function syntax" name parameters result body))
  (make-rust-function-form name parameters result body))

(def (rust-block (statements : :list) result)
  => rust-block-form
  (make-rust-block-form statements result))
(def (rust-let name value)
  => rust-let-form
  (make-rust-let-form name value))
(def (rust-call callee (arguments : :list))
  => rust-call-form
  (make-rust-call-form callee arguments))
(def (rust-method receiver method (arguments : :list))
  => rust-method-form
  (make-rust-method-form receiver method arguments))
(def (rust-tuple-index tuple index)
  => rust-tuple-index-form
  (unless (and (integer? index) (<= 0 index))
    (error "Rust tuple index must be nonnegative" index))
  (make-rust-tuple-index-form tuple index))
(def (rust-before value delimiter (owned? : :boolean))
  => rust-before-form
  (unless (rust-identifier-form? value)
    (error "Rust before requires a single bound value" value))
  (make-rust-before-form value delimiter owned?))
(def (rust-after value delimiter)
  => rust-after-form
  (make-rust-after-form value delimiter))
(def (rust-first-word value)
  => rust-first-word-form
  (make-rust-first-word-form value))
(def (rust-words value) => rust-words-form (make-rust-words-form value))
(def (rust-any collection (variable : :string) body slice?)
  => rust-any-form
  (make-rust-any-form collection variable body slice?))
(def (rust-fold iterator accumulator item initial step)
  => rust-fold-form
  (unless (and (symbol? accumulator) (symbol? item)
               (not (eq? accumulator item)))
    (error "Rust fold needs distinct accumulator and item names"
           accumulator item))
  (make-rust-fold-form iterator accumulator item initial step))
(def (rust-empty value) => rust-empty-form (make-rust-empty-form value))
(def (rust-string-in value collection)
  => rust-string-in-form
  (make-rust-string-in-form value collection))
(def (rust-single-ascii-uppercase value)
  => rust-single-ascii-uppercase-form
  (make-rust-single-ascii-uppercase-form value))
(def (rust-unsigned-at-most value maximum)
  => rust-unsigned-at-most-form
  (unless (and (integer? maximum) (exact? maximum) (<= 0 maximum))
    (error "Rust unsigned bound must be nonnegative" maximum))
  (make-rust-unsigned-at-most-form value maximum))
(def (rust-if condition consequent alternate)
  => rust-if-form
  (make-rust-if-form condition consequent alternate))
(def (rust-binary operator left right)
  => rust-binary-form
  (unless (member operator '("||" "&&" "==" "+"))
    (error "unsupported Rust pure binary operator" operator))
  (make-rust-binary-form operator left right))

(def (rust-line-event-function name root body digest)
  => rust-line-event-function-form
  (unless (and (symbol? name) (integer? root) (exact? root) (>= root 0)
               (string? digest) (= (string-length digest) 71))
    (error "invalid Rust line event function" name root digest))
  (make-rust-line-event-function-form name root body digest))

(def (rust-event-node kind (children : :list))
  => rust-event-node-form
  (make-rust-event-node-form kind children))
(def (rust-event-token kind start end)
  => rust-event-token-form
  (make-rust-event-token-form kind start end))
(def (rust-event-if condition consequent alternate)
  => rust-event-if-form
  (make-rust-event-if-form condition consequent alternate))

(def (render-event-field (port : :port) (name : :symbol) value)
  (display name port)
  (unless (and (rust-identifier-form? value)
               (eq? (rust-identifier-form-value value) name))
    (display ": " port)
    (render-node port value)))

(def (render-event-statement (port : :port) event)
  (cond
   ((rust-event-node-form? event)
    (display "events.push(TreeEvent::StartNode(" port)
    (display (rust-event-node-form-kind event) port)
    (display "));\n" port)
    (for-each (lambda (child) (render-event-statement port child))
              (rust-event-node-form-children event))
    (display "events.push(TreeEvent::FinishNode);\n" port))
   ((rust-event-token-form? event)
    (display "events.push(TreeEvent::Token { kind: " port)
    (display (rust-event-token-form-kind event) port)
    (display ", " port)
    (render-event-field port 'start (rust-event-token-form-start event))
    (display ", " port)
    (render-event-field port 'end (rust-event-token-form-end event))
    (display " });\n" port))
   ((rust-event-if-form? event)
    (display "if " port)
    (render-node port (rust-event-if-form-condition event))
    (display " {\n" port)
    (render-event-statement port (rust-event-if-form-consequent event))
    (display "} else {\n" port)
    (render-event-statement port (rust-event-if-form-alternate event))
    (display "}\n" port))
   (else (error "unsupported Rust event statement" event))))

(def (render-sequence (port : :port) (items : :list))
  (let loop ((rest items) (first? #t))
    (when (pair? rest)
      (unless first? (display ", " port))
      (render-node port (car rest))
      (loop (cdr rest) #f))))

(def (render-field (port : :port) (field : rust-field))
  (display (rust-field-name field) port)
  (display ": " port)
  (render-node port (rust-field-value field)))

(def (render-block (port : :port) (block : rust-block-form))
  (display "{\n" port)
  (for-each (lambda (statement)
              (display "    " port)
              (render-node port statement)
              (display ";\n" port))
            (rust-block-form-statements block))
  (display "    " port)
  (render-node port (rust-block-form-result block))
  (display "\n}" port))

(def (render-binary-operand (port : :port) operand (operator : :string))
  (let (group? (and (rust-binary-form? operand)
                   (not (equal? (rust-binary-form-operator operand)
                                operator))))
    (when group? (display "(" port))
    (render-node port operand)
    (when group? (display ")" port))))

(def (render-node (port : :port) node)
  (cond
   ((rust-struct-form? node)
    (display (rust-struct-form-name node) port)
    (display " { " port)
    (let loop ((fields (rust-struct-form-fields node)) (first? #t))
      (when (pair? fields)
        (unless first? (display ", " port))
        (render-field port (car fields))
        (loop (cdr fields) #f)))
    (display " }" port))
   ((rust-static-form? node)
    (display "pub static " port)
    (display (rust-static-form-name node) port)
    (display ": " port)
    (display (rust-static-form-type node) port)
    (display " = " port)
    (render-node port (rust-static-form-value node))
    (display ";\n" port))
   ((rust-array-form? node)
    (display "&[" port)
    (render-sequence port (rust-array-form-values node))
    (display "]" port))
   ((rust-some-form? node)
    (display "Some(" port)
    (render-node port (rust-some-form-value node))
    (display ")" port))
   ((rust-none-form? node) (display "None" port))
   ((rust-number-form? node) (display (rust-number-form-value node) port))
   ((rust-string-form? node) (write (rust-string-form-value node) port))
   ((rust-identifier-form? node)
    (display (rust-identifier-form-value node) port))
   ((rust-module-form? node)
    (display "// @generated by gerbil-parser/src/compiler/" port)
    (display (rust-module-form-origin node) port)
    (newline port)
    (display "use gerbil_parser_runtime::{" port)
    (let loop ((imports (rust-module-form-imports node)) (first? #t))
      (when (pair? imports)
        (unless first? (display ", " port))
        (display (car imports) port)
        (loop (cdr imports) #f)))
    (display "};\n\n" port)
    (render-node port (rust-module-form-item node)))
   ((rust-function-form? node)
    (display "pub fn " port)
    (display (rust-function-form-name node) port)
    (display "(" port)
    (let loop ((parameters (rust-function-form-parameters node))
               (first? #t))
      (when (pair? parameters)
        (unless first? (display ", " port))
        (display (caar parameters) port)
        (display ": " port)
        (display (cdar parameters) port)
        (loop (cdr parameters) #f)))
    (display ") -> " port)
    (display (rust-function-form-result node) port)
    (display " " port)
    (render-block port (rust-function-form-body node))
    (newline port))
   ((rust-line-event-function-form? node)
    (display "pub const PARSER_DIGEST: &str = " port)
    (write (rust-line-event-function-form-digest node) port)
    (display ";\n\n" port)
    (display "pub fn " port)
    (display (rust-line-event-function-form-name node) port)
    (display "(source: &str) -> Vec<TreeEvent> {\n" port)
    (display "let bytes = source.as_bytes();\n" port)
    (display "let mut events = Vec::with_capacity(bytes.len() / 16 + 2);\n" port)
    (display "events.push(TreeEvent::StartNode(" port)
    (display (rust-line-event-function-form-root node) port)
    (display "));\n" port)
    (display "let mut start = 0usize;\n" port)
    (display "while start < bytes.len() {\n" port)
    (display "let mut end = start;\n" port)
    (display "while end < bytes.len() && bytes[end] != b'\\n' && bytes[end] != b'\\r' { end += 1; }\n" port)
    (display "if end < bytes.len() {\n" port)
    (display "if bytes[end] == b'\\r' && bytes.get(end + 1) == Some(&b'\\n') { end += 2; } else { end += 1; }\n" port)
    (display "}\nlet line = &source[start..end];\n" port)
    (render-event-statement port (rust-line-event-function-form-body node))
    (display "start = end;\n}\n" port)
    (display "events.push(TreeEvent::FinishNode);\nevents\n}\n" port))
   ((rust-block-form? node) (render-block port node))
   ((rust-let-form? node)
    (display "let " port)
    (display (rust-let-form-name node) port)
    (display " = " port)
    (render-node port (rust-let-form-value node)))
   ((rust-call-form? node)
    (render-node port (rust-call-form-callee node))
    (display "(" port)
    (render-sequence port (rust-call-form-arguments node))
    (display ")" port))
   ((rust-method-form? node)
    (render-node port (rust-method-form-receiver node))
    (display "." port)
    (display (rust-method-form-method node) port)
    (display "(" port)
    (render-sequence port (rust-method-form-arguments node))
    (display ")" port))
   ((rust-tuple-index-form? node)
    (render-node port (rust-tuple-index-form-tuple node))
    (display "." port)
    (display (rust-tuple-index-form-index node) port))
   ((rust-before-form? node)
    (render-node port (rust-before-form-value node))
    (display ".split_once(" port)
    (render-node port (rust-before-form-delimiter node))
    (display ").map_or(" port)
    (render-node port (rust-before-form-value node))
    (display ", |(head, _)| head)" port)
    (when (rust-before-form-owned? node)
      (display ".to_owned()" port)))
   ((rust-after-form? node)
    (render-node port (rust-after-form-value node))
    (write-string ".split_once(" port)
    (render-node port (rust-after-form-delimiter node))
    (write-string ").map_or(\"\", |(_, tail)| tail)" port))
   ((rust-first-word-form? node)
    (render-node port (rust-first-word-form-value node))
    (display ".split_whitespace().next().unwrap_or(\"\")" port))
   ((rust-words-form? node)
    (render-node port (rust-words-form-value node))
    (write-string ".split_whitespace()" port))
   ((rust-any-form? node)
    (render-node port (rust-any-form-collection node))
    (when (rust-any-form-slice? node)
      (write-string ".iter().map(String::as_str)" port))
    (write-string ".any(|" port)
    (write-string (rust-any-form-variable node) port)
    (write-string "| " port)
    (render-node port (rust-any-form-body node))
    (write-string ")" port))
   ((rust-fold-form? node)
    (display "(" port)
    (render-node port (rust-fold-form-iterator node))
    (display ").fold(" port)
    (render-node port (rust-fold-form-initial node))
    (display ", |" port)
    (display (rust-fold-form-accumulator node) port)
    (display ", " port)
    (display (rust-fold-form-item node) port)
    (display "| " port)
    (render-node port (rust-fold-form-step node))
    (display ")" port))
   ((rust-empty-form? node)
    (render-node port (rust-empty-form-value node))
    (write-string ".is_empty()" port))
   ((rust-string-in-form? node)
    (render-node port (rust-string-in-form-collection node))
    (display ".contains(&" port)
    (render-node port (rust-string-in-form-value node))
    (display ")" port))
   ((rust-single-ascii-uppercase-form? node)
    (write-string "{ let candidate = " port)
    (render-node port (rust-single-ascii-uppercase-form-value node))
    (write-string "; candidate.len() == 1 && candidate.as_bytes()[0].is_ascii_uppercase() }" port))
   ((rust-unsigned-at-most-form? node)
    (write-string "{ let candidate = " port)
    (render-node port (rust-unsigned-at-most-form-value node))
    (write-string "; !candidate.is_empty() && candidate.bytes().all(|byte| byte.is_ascii_digit()) && candidate.parse::<u64>().is_ok_and(|number| number <= " port)
    (write (rust-unsigned-at-most-form-maximum node) port)
    (write-string ") }" port))
   ((rust-if-form? node)
    (display "if " port)
    (render-node port (rust-if-form-condition node))
    (display " { " port)
    (render-node port (rust-if-form-consequent node))
    (if (rust-if-form? (rust-if-form-alternate node))
      (begin
        (display " } else " port)
        (render-node port (rust-if-form-alternate node)))
      (begin
        (display " } else { " port)
        (render-node port (rust-if-form-alternate node))
        (display " }" port))))
   ((rust-binary-form? node)
    (render-binary-operand port (rust-binary-form-left node)
                           (rust-binary-form-operator node))
    (display " " port)
    (display (rust-binary-form-operator node) port)
    (display " " port)
    (render-binary-operand port (rust-binary-form-right node)
                           (rust-binary-form-operator node)))
   (else (error "unsupported Rust syntax value" node))))

(def (rust-render node)
  (call-with-output-string
   (lambda (port) (render-node port node))))

;; The pure-function path crosses to gerbil-scheme-rust as data, not as Rust
;; source. Unknown syntax forms fail closed before the Rust backend sees them.
(def (rust-ir-name value)
  (if (symbol? value) (symbol->string value) value))

(def (rust-expression-ir node)
  (cond
   ((rust-block-form? node)
    (hash (kind "block")
          (bindings (rust-block-bindings-ir node))
          (result (rust-expression-ir (rust-block-form-result node)))))
   ((rust-string-form? node)
    (hash (kind "string") (value (rust-string-form-value node))))
   ((rust-identifier-form? node)
    (hash (kind "name")
          (value (rust-ir-name (rust-identifier-form-value node)))))
   ((rust-call-form? node)
    (hash (kind "call")
          (callee (rust-expression-ir (rust-call-form-callee node)))
          (arguments
           (list->vector (map rust-expression-ir
                              (rust-call-form-arguments node))))))
   ((rust-method-form? node)
    (hash (kind "method")
          (receiver (rust-expression-ir (rust-method-form-receiver node)))
          (method (rust-ir-name (rust-method-form-method node)))
          (arguments
           (list->vector (map rust-expression-ir
                              (rust-method-form-arguments node))))))
   ((rust-tuple-index-form? node)
    (hash (kind "tuple_index")
          (tuple (rust-expression-ir (rust-tuple-index-form-tuple node)))
          (index (rust-tuple-index-form-index node))))
   ((rust-before-form? node)
    (hash (kind "before")
          (value (rust-expression-ir (rust-before-form-value node)))
          (delimiter (rust-expression-ir (rust-before-form-delimiter node)))
          (owned (rust-before-form-owned? node))))
   ((rust-after-form? node)
    (hash (kind "after")
          (value (rust-expression-ir (rust-after-form-value node)))
          (delimiter (rust-expression-ir (rust-after-form-delimiter node)))))
   ((rust-first-word-form? node)
    (hash (kind "first_word")
          (value (rust-expression-ir (rust-first-word-form-value node)))))
   ((rust-words-form? node)
    (hash (kind "words")
          (value (rust-expression-ir (rust-words-form-value node)))))
   ((rust-any-form? node)
    (hash (kind "any")
          (collection (rust-expression-ir (rust-any-form-collection node)))
          (variable (rust-any-form-variable node))
          (body (rust-expression-ir (rust-any-form-body node)))
          (string_slice (rust-any-form-slice? node))))
   ((rust-fold-form? node)
    (hash (kind "fold")
          (iterator (rust-expression-ir (rust-fold-form-iterator node)))
          (accumulator (rust-ir-name (rust-fold-form-accumulator node)))
          (item (rust-ir-name (rust-fold-form-item node)))
          (initial (rust-expression-ir (rust-fold-form-initial node)))
          (step (rust-expression-ir (rust-fold-form-step node)))))
   ((rust-number-form? node)
    (hash (kind "number") (value (rust-number-form-value node))))
   ((rust-empty-form? node)
    (hash (kind "empty")
          (value (rust-expression-ir (rust-empty-form-value node)))))
   ((rust-string-in-form? node)
    (hash (kind "string_in")
          (value (rust-expression-ir (rust-string-in-form-value node)))
          (collection
           (rust-expression-ir (rust-string-in-form-collection node)))))
   ((rust-single-ascii-uppercase-form? node)
    (hash (kind "single_ascii_uppercase")
          (value (rust-expression-ir
                  (rust-single-ascii-uppercase-form-value node)))))
   ((rust-unsigned-at-most-form? node)
    (hash (kind "unsigned_at_most")
          (value (rust-expression-ir
                  (rust-unsigned-at-most-form-value node)))
          (maximum (rust-unsigned-at-most-form-maximum node))))
   ((rust-if-form? node)
    (hash (kind "if")
          (condition (rust-expression-ir (rust-if-form-condition node)))
          (consequent (rust-expression-ir (rust-if-form-consequent node)))
          (alternate (rust-expression-ir (rust-if-form-alternate node)))))
   ((rust-binary-form? node)
    (hash (kind "binary")
          (operator
           (cond
            ((equal? (rust-binary-form-operator node) "||") "or")
            ((equal? (rust-binary-form-operator node) "&&") "and")
            ((equal? (rust-binary-form-operator node) "==") "equal")
            ((equal? (rust-binary-form-operator node) "+") "add")
            (else (error "unsupported Rust IR binary operator" node))))
          (left (rust-expression-ir (rust-binary-form-left node)))
          (right (rust-expression-ir (rust-binary-form-right node)))))
   (else (error "unsupported Rust function IR expression" node))))

(def (rust-block-bindings-ir (block : rust-block-form))
  (list->vector
   (map (lambda (binding)
          (hash (name (rust-ir-name (rust-let-form-name binding)))
                (value (rust-expression-ir (rust-let-form-value binding)))))
        (rust-block-form-statements block))))

(def (rust-function-ir-json function)
  (unless (rust-function-form? function)
    (error "Rust function IR requires a pure function" function))
  (using ((function :- rust-function-form))
    (let (body (rust-function-form-body function))
      (json->string
       (hash
        (schema "gerbil-scheme-rust.rust-function-ir.v1")
        (name (rust-ir-name (rust-function-form-name function)))
        (parameters
         (list->vector
          (map (lambda (parameter)
                 (hash (name (rust-ir-name (car parameter)))
                       (ty (cdr parameter))))
               (rust-function-form-parameters function))))
        (result (rust-function-form-result function))
        (body
         (hash
          (bindings (rust-block-bindings-ir body))
          (result (rust-expression-ir
                   (rust-block-form-result body))))))))))

(def (write-rust-function-ir (path : :string) function)
  (call-with-output-file path
    (lambda (port)
      (write-string (rust-function-ir-json function) port))))

(def (write-rust-syntax (path : :string) syntax)
  (unless (or (rust-module-form? syntax)
              (rust-function-form? syntax)
              (rust-line-event-function-form? syntax))
    (error "Rust output requires structured syntax" syntax))
  (call-with-output-file path
    (lambda (port) (write-string (rust-render syntax) port))))

(def (write-rust-module (path : :string) module)
  (unless (rust-module-form? module)
    (error "Rust module output requires structured syntax" module))
  (write-rust-syntax path module))
