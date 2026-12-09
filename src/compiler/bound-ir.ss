;;; -*- Gerbil -*-
;;; Expansion-owned declaration identities beside the frozen Grammar IR v1.

(import (only-in ../schema +grammar-ir-schema+)
        (only-in ../grammar/algebra
                 grammar-expression-references
                 grammar-expression-terminals)
        (only-in :std/list/list-builder with-list-builder)
        (only-in ../runtime/identity sha256-bytes))
(export +bound-grammar-ir-schema+
        bind-grammar-ir
        bound-grammar-ir-ref
        bound-grammar-ir-section
        bound-grammar-ir-binding
        bound-grammar-ir-canonical)

;; +bound-grammar-ir-schema+
;; : BoundGrammarIRSchema
(def +bound-grammar-ir-schema+
  "gerbil-parser.bound-grammar-ir.v1")

(def (bound-grammar-ir-ref (ir : :list) (key : :symbol))
  (let (row (assq key ir))
    (and row (cdr row))))

(def (bound-grammar-ir-section (ir : :list) (namespace : :symbol))
  (let* ((sections (bound-grammar-ir-ref ir 'sections))
         (section (and sections (assq namespace sections))))
    (if section (cdr section) '())))

(def (bound-grammar-ir-binding (ir : :list) (namespace : :symbol) (name : :symbol) (scope #f))
  (find (lambda (binding)
          (and (eq? (bound-grammar-ir-ref binding 'name) name)
               (or (not scope)
                   (eq? (bound-grammar-ir-ref binding 'scope) scope))))
        (bound-grammar-ir-section ir namespace)))

(def (canonical value)
  (call-with-output-string (lambda (port) (write value port))))

;;; Preserve the canonical writer while emitting digest input directly in UTF-8.
;;; Implicit port encoding is not part of the canonical identity contract.
(def (canonical-digest/raw value)
  (sha256-bytes
   (call-with-output-u8vector '(char-encoding: UTF-8 eol-encoding: lf)
     (lambda (port) (write value port)))))

;;; Most declaration rows have no references. Retain this immutable datum's
;;; digest once, while returning an independent mutable string to every caller.
;;; Nonempty declarations keep the exact canonical byte writer and hash path.
(def +empty-reference-digest+ (canonical-digest/raw '()))
(def (canonical-digest value)
  (if (null? value) (string-copy +empty-reference-digest+)
    (canonical-digest/raw value)))

;;; Binding identity is structured package data.  Native grammar names are not
;;; rewritten into a second slash-delimited namespace.
(def (binding-id (owner : :symbol) (namespace : :symbol) name)
  (list (cons 'package 'gerbil-parser)
        (cons 'grammar owner)
        (cons 'namespace namespace)
        (cons 'name name)))

(def (default-source (origin : :string))
  (list (cons 'path origin)
        (cons 'location origin)
        (cons 'generated? #f)))

;;; One invocation owns the lookup index. Retain association entries so a
;;; present false source remains distinct from absence; first occurrences win.
(def (index-declaration-sources (source-map : :list))
  (let (sections (make-table test: eq?))
    (for-each
     (lambda (namespace)
       (let (section (assq namespace source-map))
         (when section
           (let (names (make-table test: equal?))
             (for-each
              (lambda (row)
                (unless (table-ref names (car row) #f)
                  (table-set! names (car row) row)))
              (cdr section))
             (table-set! sections namespace names)))))
     '(syntax-kind terminal lexical-rule rule field))
    sections))

(def (declaration-source (source-index : :table) (namespace : :symbol) name (origin : :string))
  (let* ((section (table-ref source-index namespace #f))
         (row (and section (table-ref section name #f))))
    (if row (cdr row) (default-source origin))))

(def (reference-binding-id (owner : :symbol) (namespace : :symbol) name)
  (binding-id owner namespace name))

(def (row-references (owner : :symbol) (namespace : :symbol) (row : :list))
  (case namespace
    ((syntax-kind)
     (map (lambda (field)
            (reference-binding-id
             owner 'field
             (list (car row) field)))
          (caddr row)))
    ((terminal)
     (list (reference-binding-id owner 'syntax-kind (cadr row))))
    ((rule)
     (append
      (map (lambda (name) (reference-binding-id owner 'rule name))
           (grammar-expression-references (cadr row)))
      (map (lambda (name) (reference-binding-id owner 'terminal name))
           (grammar-expression-terminals (cadr row)))))
    ((field)
     (list (reference-binding-id owner 'syntax-kind (cadr row))))
    (else '())))

(def (bind-row (owner : :symbol) (namespace : :symbol) (row : :list) (origin : :string) (lineage : :list) (source-index : :table))
  (let* ((name (car row))
         (scope (and (eq? namespace 'field) (cadr row)))
         (identity-name (if scope (list scope name) name))
         (identity (binding-id owner namespace identity-name))
         (source (declaration-source source-index namespace identity-name origin))
         (references (row-references owner namespace row))
         (declaration
          (list owner namespace row source lineage references)))
    (list
     (cons 'bindingId identity)
     (cons 'declarationId (canonical-digest declaration))
     (cons 'namespace namespace)
     (cons 'name name)
     (cons 'scope scope)
     (cons 'owner owner)
     (cons 'originModule origin)
     (cons 'source source)
     (cons 'expansionLineage lineage)
     (cons 'references references)
     (cons 'referenceDigest (canonical-digest references)))))

;;; Keep a section-local name index while preserving declaration order.  A
;;; duplicate declaration fails before any partially bound section escapes.
(def (bind-section (owner : :symbol) (namespace : :symbol) (rows : :list) (origin : :string) (lineage : :list) (source-index : :table))
  (let (seen (make-table test: eq?))
    (with-list-builder (emit)
      (for-each
       (lambda (row)
         (let (name (and (pair? row) (car row)))
           (unless (symbol? name)
             (error "bound grammar declaration requires a symbolic identity"
                    namespace row))
           (when (table-ref seen name #f)
             (error "duplicate bound grammar declaration" namespace name))
           (table-set! seen name #t)
           (emit (bind-row owner namespace row origin lineage source-index))))
       rows))))

(def (grammar-ir-value (grammar : :list) (key : :symbol))
  (let (row (assq key grammar))
    (and row (cdr row))))

;;; This is the sole Bound IR publication boundary: it derives every namespace
;;; from canonical Grammar IR and validates the complete reference closure
;;; before publishing digests or counts.
(def (bind-grammar-ir grammar (origin : :string) (lineage : :list) (source-map '()))
  (unless (and (list? grammar)
               (equal? (let (row (assq 'schema grammar))
                         (and row (cdr row)))
                       +grammar-ir-schema+))
    (error "binding requires canonical Grammar IR v1" grammar))
  (using ((grammar :- :list) (source-map : :list))
    (let* ((owner (grammar-ir-value grammar 'grammar))
           (syntax-kinds (grammar-ir-value grammar 'syntax-kinds))
           (terminals (grammar-ir-value grammar 'terminals))
           (lexical-rules (grammar-ir-value grammar 'lexical-rules))
           (rules (grammar-ir-value grammar 'rules))
           (source-index (index-declaration-sources source-map))
           (sections
            (list
             (cons 'syntax-kind
                   (bind-section owner 'syntax-kind syntax-kinds origin lineage source-index))
             (cons 'terminal
                   (bind-section owner 'terminal terminals origin lineage source-index))
             (cons 'lexical-rule
                   (bind-section owner 'lexical-rule lexical-rules origin lineage source-index))
             (cons 'rule
                   (bind-section owner 'rule rules origin lineage source-index))
             ;; Field identity is qualified by its node owner, so the same field
             ;; spelling in two syntax kinds is not a namespace collision.
             (cons 'field
                   (with-list-builder (emit)
                     (for-each
                      (lambda (row)
                        (for-each
                         (lambda (field)
                           (emit (bind-row owner 'field (list field (car row))
                                           origin lineage source-index)))
                         (caddr row)))
                      syntax-kinds))))))
      (let* ((binding-ids (make-table test: equal?))
             (binding-count 0)
             (references
              (with-list-builder (emit)
                (for-each
                 (lambda (section)
                   (for-each
                    (lambda (binding)
                      (set! binding-count (+ binding-count 1))
                      (table-set! binding-ids (bound-grammar-ir-ref binding 'bindingId) #t)
                      (for-each emit (bound-grammar-ir-ref binding 'references)))
                    (cdr section)))
                 sections))))
        ;; Admission closes the sidecar over the exact declaration set.  Missing
        ;; targets are never retained as advisory or deferred references.
        (for-each
         (lambda (reference)
           (unless (table-ref binding-ids reference #f)
             (error "unresolved bound grammar reference" reference)))
         references)
        (list
         (cons 'schema +bound-grammar-ir-schema+)
         (cons 'grammar owner)
         (cons 'originModule origin)
         (cons 'expansionLineage lineage)
         (cons 'sections sections)
         (cons 'bindingCount binding-count)
         (cons 'referenceCount (length references))
         (cons 'referenceDigest (canonical-digest references))
         (cons 'grammarDigest (canonical-digest grammar))
         (cons 'identityDigest (canonical-digest sections)))))))

(def (bound-grammar-ir-canonical (ir : :list)) (canonical ir))
