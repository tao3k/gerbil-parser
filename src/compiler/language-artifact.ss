;;; -*- Gerbil -*-
;;; Build-time declaration expansion and immutable language IR storage.

(import (only-in ../schema
                 +parser-artifact-cache-schema+ +language-declaration-cache-schema+
                 +lr-program-cache-schema+ +grammar-ir-schema+ +parser-ir-schema+
                 +language-grammar-schema+ compiler-generator-metadata)
        (only-in ./lr current-grammar-source-map validate-resolved-repetitions lr-spec-ref)
        (only-in ./lr-contextual-program compile-lr-contextual-program)
        (only-in ../grammar/algebra grammar-expression-header?)
        (only-in :gerbil/core/expander
                 with-syntax syntax-case syntax datum->syntax syntax->datum syntax->list
                 identifier? stx-source stx-map stx-for-each stx-list? stx-pair? stx-car stx-cdr raise-syntax-error)
        (only-in :std/list/list delete-duplicates/hash take drop)
        (only-in :std/list/list-builder with-list-builder)
        (only-in ../runtime/identity sha256-text sha256-bytes)
        (only-in ../runtime/language-artifact
                 compiled-language-artifact-relative-path
                 load-compiled-language-artifact/roots
                 sha256-identity-filename)
        (only-in :gerbil/compiler/base current-compile-output-dir)
        (only-in :std/misc/ports read-all-as-u8vector)
        (only-in ../runtime/embedded-image pack-language-artifact-image)
        (only-in :std/encoding/zlib compress uncompress))
(export language-declaration compiled-language-declaration admitted-language-declaration language-declaration-bindings expand-language-grammar-syntax expand-language-declaration-syntax
        expand-admitted-language-declaration-syntax
        make-language-declaration make-admitted-language-declaration
        compile-admitted-language-declaration
        compiled-language-declaration-grammar
        compiled-language-declaration-grammar-locator
        compiled-language-declaration-bound-locator
        compiled-language-declaration-parser-locator
        compiled-language-declaration-program-locator
        project-language-catalog materialize-compiled-language-artifact
        materialize-compiled-language-artifact/output-dirs
        compile-language-parser-artifact
        compile-language-parser-artifact/output-dirs
        compile-language-declaration-artifacts
        compile-language-declaration-artifacts/output-dirs
        encode-compiled-language-artifact)

(def (serialize value)
  (call-with-output-string (lambda (port) (write value port))))

;; Artifact identity, compression, and immutable verification share these
;; owned bytes. Text cache receipts retain their character-port writer.
(def (serialize-artifact-bytes value)
  (call-with-output-u8vector '(char-encoding: UTF-8 eol-encoding: lf)
    (lambda (port) (write value port))))

(def (content-matches? (path : :string) expected (read-content : :procedure)) => :boolean
  (if (and (file-exists? path)
           (with-exception-catcher
            (lambda (_) #f)
            (lambda ()
              (equal? expected
                      (call-with-input-file path read-content)))))
    #t #f))

(def (materialized-content-matches? (path : :string) (bytes : :u8vector)) => :boolean
  (content-matches?
   path bytes
   (lambda (port)
     (uncompress (read-all-as-u8vector port)))))

;; Both sidecars and cache receipts are immutable. A competing writer is
;; accepted only after its complete content has been independently verified.
(def (publish-immutable-content! (path : :string) expected (matches? : :procedure)
                                 (write-content! : :procedure)
                                 (conflict-message : :string) (temporary-message : :string))
  (if (file-exists? path)
    (unless (matches? path expected)
      (error conflict-message path))
    (let make-temporary ()
      (let (temporary
            (string-append path ".tmp."
                           (number->string (random-integer 1073741824))))
        (if (file-exists? temporary)
          (make-temporary)
          (with-exception-catcher
           (lambda (exception)
             (when (file-exists? temporary)
               (delete-file temporary))
             (if (matches? path expected)
               (void)
               (raise exception)))
           (lambda ()
             (call-with-output-file temporary write-content!)
             (unless (matches? temporary expected)
               (error temporary-message temporary))
             (rename-file temporary path #f))))))))

(def (publish-materialized-content! (path : :string) (compressed : :u8vector) (bytes : :u8vector))
  (publish-immutable-content!
   path bytes materialized-content-matches?
   (lambda (port)
     (write-subu8vector compressed 0 (u8vector-length compressed) port))
   "compiled language artifact target contains different bytes"
   "compiled language artifact temporary write is invalid"))

(def (materialize-compiled-language-artifact/output-dirs value (output-dirs : :list))
  (let* ((bytes (serialize-artifact-bytes value))
         (digest (sha256-bytes bytes))
         (relative-path
          (compiled-language-artifact-relative-path digest))
         (paths (map (lambda (output-dir)
                       (path-expand relative-path output-dir))
                     output-dirs))
         (missing (filter (lambda (path) (not (file-exists? path))) paths)))
    ;; Compression level 9 is intentionally paid only when publishing new
    ;; content. Warm expansion validates existing immutable sidecars without
    ;; recompressing multi-megabyte Grammar/LR datums.
    (for-each
     (lambda (path)
       (when (file-exists? path)
         (unless (materialized-content-matches? path bytes)
           (error "compiled language artifact target contains different bytes"
                  path))))
     paths)
    (unless (null? missing)
      (let (compressed (compress bytes compression: 9))
        (for-each
         (lambda (path)
           (create-directory* (path-directory path))
           (publish-materialized-content! path compressed bytes))
         missing)))
    (list relative-path digest)))

(def (text-content-matches? (path : :string) (serialized : :string)) => :boolean
  (content-matches?
   path serialized
   (lambda (port) (read-line port #f))))

(def (publish-text-content! (path : :string) (serialized : :string))
  (publish-immutable-content!
   path serialized text-content-matches?
   (lambda (port) (display serialized port))
   "compiled language cache receipt contains different bytes"
   "compiled language cache temporary write is invalid"))

(def (parser-cache-relative-path (key : :string))
  (string-append "gerbil-parser/compiled-language-parser-cache/"
                 (sha256-identity-filename key) ".scm"))

(def (cache-receipt-field (receipt : :list) (field : :symbol))
  (let (row (assq field receipt))
    (and row (cdr row))))

;; A receipt must contain exactly one datum with the expected identity and
;; all fields needed by its caller. Cache kinds differ only in their schema
;; and required locator fields.
(def (read-cache-receipt (relative-path : :string) (output-dirs : :list) (schema : :string)
                         (key : :string) (required-fields : :list)
                         (invalid-message : :string) (generator #f))
  (let (path (find file-exists?
                   (map (lambda (root) (path-expand relative-path root))
                        output-dirs)))
    (and path
         (call-with-input-file
          path
          (lambda (port)
            (let ((receipt (read port)) (trailing (read port)))
              (unless (and (eof-object? trailing)
                           (list? receipt)
                           (equal? (cache-receipt-field receipt 'schema)
                                   schema)
                           (equal? (cache-receipt-field receipt 'key) key)
                           (or (not generator)
                               (equal? (cache-receipt-field receipt 'generator) generator))
                           (andmap (lambda (field) (assq field receipt))
                                   required-fields))
                (error invalid-message path receipt))
              receipt))))))

(def (read-parser-cache-receipt (key : :string) (output-dirs : :list))
  (read-cache-receipt
   (parser-cache-relative-path key) output-dirs
   +parser-artifact-cache-schema+ key '(artifact generator)
   "invalid compiled language parser cache receipt" (compiler-generator-metadata 'parser)))

(def (parser-artifact-with-materialization (value : :pair))
  (if (assq 'materialization value)
    value
    (cons (car value)
          (cons '(materialization . aot-expansion) (cdr value)))))

;;; Expensive LR generation is keyed before it runs. A fresh expander import
;;; validates and loads the immutable sidecar instead of rebuilding the same
;;; automaton during std/make's dependency-planning phase.
(def (compile-language-parser-artifact/output-dirs (grammar : :list) (compile : :procedure) (output-dirs : :list))
  (let* ((key
          (sha256-text
           (serialize
            (list (compiler-generator-metadata 'parser) grammar))))
         (receipt (read-parser-cache-receipt key output-dirs)))
    (if receipt
      (let (locator (cache-receipt-field receipt 'artifact))
        (values
         (load-compiled-language-artifact/roots
          +parser-ir-schema+ locator output-dirs)
         locator
         'hit))
      (begin
        (let ((port (current-error-port))
              (row (assq 'grammar grammar)))
          (display "... generate parser artifact " port)
          (display (if row (cdr row) key) port)
          (newline port)
          (force-output port))
        (let* ((value (parser-artifact-with-materialization (compile)))
               (locator
                (materialize-compiled-language-artifact/output-dirs
                 value output-dirs))
               (cache-receipt
                `((schema . ,+parser-artifact-cache-schema+)
                  (key . ,key)
                  (generator . ,(compiler-generator-metadata 'parser))
                  (artifact . ,locator)))
               (serialized (serialize cache-receipt))
               (relative-path (parser-cache-relative-path key)))
          (for-each
           (lambda (root)
             (let (path (path-expand relative-path root))
               (create-directory* (path-directory path))
               (publish-text-content! path serialized)))
           output-dirs)
          (values value locator 'miss))))))

(def (current-artifact-output-dirs)
  (let* ((compile-output-dir (current-compile-output-dir))
         (canonical-output-dir (path-expand "lib" (gerbil-path)))
         (output-dirs
          (if (and (string? compile-output-dir)
                   (not (equal? compile-output-dir "."))
                   (not (equal? (path-expand compile-output-dir)
                                canonical-output-dir)))
            (list (path-expand compile-output-dir) canonical-output-dir)
            (list canonical-output-dir))))
    output-dirs))

;;; Encodes the already compressed immutable artifact for a linked AOT image.
;;; The sidecar remains the build cache; only its compressed bytes cross into
;;; the runtime module, so the uncompressed Grammar/LR datum is never emitted
;;; as per-character generated C.
(def (encode-compiled-language-artifact (locator : :pair))
  (let* ((relative-path (car locator))
         (path
          (or (find file-exists?
                    (map (lambda (root) (path-expand relative-path root))
                         (current-artifact-output-dirs)))
              (error "compiled language artifact sidecar is unavailable"
                     relative-path))))
    (pack-language-artifact-image
     (call-with-input-file path read-all-as-u8vector))))

(def (compile-language-parser-artifact (grammar : :list) (compile : :procedure))
  (compile-language-parser-artifact/output-dirs
   grammar compile (current-artifact-output-dirs)))

(def (declaration-cache-relative-path (key : :string))
  (string-append "gerbil-parser/compiled-language-declaration-cache/"
                 (sha256-identity-filename key) ".scm"))

(def (read-declaration-cache-receipt (key : :string) (output-dirs : :list))
  (read-cache-receipt
   (declaration-cache-relative-path key) output-dirs
   +language-declaration-cache-schema+ key '(grammar bound parser generator)
   "invalid compiled language declaration cache receipt" (compiler-generator-metadata 'declaration)))

;;; Caches the complete declaration projection, not just the final parser IR.
;;; On a hit expansion receives receipt-bound content-addressed locators and avoids
;;; rebinding, serializing, compressing, or loading large derived datums.
(def (compile-language-declaration-artifacts/output-dirs
      declaration-identity (grammar : :list) (compile-bound : :procedure)
      (compile-parser : :procedure) (output-dirs : :list))
  (let* ((key
          (sha256-text
           (serialize
            (list (compiler-generator-metadata 'declaration)
                  declaration-identity grammar))))
         (receipt (read-declaration-cache-receipt key output-dirs)))
    (if receipt
      (values (cache-receipt-field receipt 'grammar)
              (cache-receipt-field receipt 'bound)
              (cache-receipt-field receipt 'parser)
              'hit)
      (let* ((grammar-locator
              (materialize-compiled-language-artifact/output-dirs
               grammar output-dirs))
             (bound-locator
              (materialize-compiled-language-artifact/output-dirs
               (compile-bound) output-dirs))
             (parser-locator
              (let-values (((_value locator _status)
                            (compile-language-parser-artifact/output-dirs
                             grammar compile-parser output-dirs)))
                locator))
             (cache-receipt
              `((schema . ,+language-declaration-cache-schema+)
                (key . ,key)
                (generator
                 . ,(compiler-generator-metadata 'declaration))
                (grammar . ,grammar-locator)
                (bound . ,bound-locator)
                (parser . ,parser-locator)))
             (serialized (serialize cache-receipt))
             (relative-path (declaration-cache-relative-path key)))
        (for-each
         (lambda (output-dir)
           (let (path (path-expand relative-path output-dir))
             (create-directory* (path-directory path))
             (publish-text-content! path serialized)))
         output-dirs)
        (values grammar-locator bound-locator parser-locator 'miss)))))

(def (compile-language-declaration-artifacts declaration-identity (grammar : :list)
                                             (compile-bound : :procedure) (compile-parser : :procedure))
  (compile-language-declaration-artifacts/output-dirs
   declaration-identity grammar compile-bound compile-parser
   (current-artifact-output-dirs)))

;;; Persisting the compressed payload outside the generated module prevents
;;; Gambit from expanding large immutable IR into per-character C initializers.
(def (materialize-compiled-language-artifact value)
  (materialize-compiled-language-artifact/output-dirs
   value (current-artifact-output-dirs)))

;;; Validate a published ABI projection over already inferred concise syntax.
;;; Unused token kinds require an explicit reservation rather than lexer remaps.
(def (project-language-catalog (inferred-kinds : :list) (inferred-terminals : :list) catalog)
  (def (require condition (message : :string)) (unless condition (error message)))
  (def (unique (rows : :list)) (delete-duplicates/hash rows))
  (if (not catalog)
    (values inferred-kinds inferred-terminals)
    (begin
      (require (and (list? catalog) (memv (length catalog) '(3 4))
                    (every (lambda (row) (and (list? row) (pair? row))) (cdr catalog))
                    (equal? (map car (cdr catalog))
                            (if (= (length catalog) 3) '(syntax-kinds terminals)
                                '(syntax-kinds terminals reserved-token-kinds))))
               "catalog requires syntax-kinds and terminals sections")
      (let ((kinds (cdadr catalog)) (terminals (cdaddr catalog))
            (reserved (if (= (length catalog) 4) (cdr (list-ref catalog 3)) '())))
        (require (every (lambda (row)
                          (and (list? row) (= (length row) 3)
                               (symbol? (car row)) (memq (cadr row) '(node token))
                               (list? (caddr row)) (every symbol? (caddr row))
                               (= (length (caddr row)) (length (unique (caddr row)))))) kinds)
                 "catalog has an invalid syntax-kind row")
        (require (and (pair? kinds) (eq? (cadar kinds) 'node))
                 "catalog must start with a node kind")
        (require (= (length kinds) (length (unique (map car kinds))))
                 "catalog has duplicate syntax kinds")
        (for-each
         (lambda (inferred)
           (let (published (assq (car inferred) kinds))
             (require (and published (eq? (cadr published) (cadr inferred))
                           (every (lambda (field) (memq field (caddr published))) (caddr inferred)))
                      "catalog must retain every inferred kind, category and field"))) inferred-kinds)
        (require (and (every symbol? reserved) (= (length reserved) (length (unique reserved)))
                      (every (lambda (name)
                               (let (row (assq name kinds))
                                 (and row (eq? (cadr row) 'token)
                                      (not (assq name inferred-kinds))))) reserved))
                 "catalog reservations must name unique unused token kinds")
        (require (every (lambda (row)
                          (or (assq (car row) inferred-kinds) (eq? (cadr row) 'node)
                              (memq (car row) reserved))) kinds)
                 "catalog may reserve nodes but cannot invent token kinds")
        (require (every (lambda (row)
                          (and (list? row) (= (length row) 2) (every symbol? row))) terminals)
                 "catalog has an invalid terminal row")
        (require (and (= (length terminals) (length inferred-terminals))
                      (= (length terminals) (length (unique (map car terminals))))
                      (every (lambda (row) (equal? (assq (car row) terminals) row)) inferred-terminals))
                 "catalog must retain the exact inferred terminal mapping")
        (values kinds terminals)))))

;;; This record exists only during expansion. Sections hold syntax lists until
;;; canonical admission; runtime descriptors receive immutable artifacts only.
(defstruct language-declaration
  (syntax prefix identities sections conflict-policy case-insensitive? lineage source-map) final: #t)

;;; One result ties runtime emission to the grammar and all published products.
(defstruct compiled-language-declaration
  (grammar grammar-locator bound-locator parser-locator program-locator) final: #t)

(def (read-language-declaration-syntax stx) => language-declaration
  ;; Admit exactly the six existing low-level clause shapes, then normalize
  ;; defaults once. This avoids recursive macro replay and duplicate assembly.
  (def (reject) (raise-syntax-error #f "invalid language grammar declaration" stx))
  (def forms (and (stx-list? stx) (syntax->list stx)))
  (unless (and forms (>= (length forms) 2) (identifier? (cadr forms))) (reject))
  (def prefix (cadr forms))
  (def clauses (cddr forms))
  (def names
    (map (lambda (row)
           (unless (and (stx-list? row) (stx-pair? row)) (reject))
           (syntax->datum (stx-car row))) clauses))
  (def common '(identity syntax-kinds terminals lexical-rules rules extras keywords parser-entrypoints))
  (unless (and (>= (length names) 10) (equal? (take names 8) common)
               (member (drop names 8)
                 '((recoveries conflicts case-insensitive lineage flow)
                   (recoveries lineage flow)
                   (recoveries conflicts case-insensitive source-ownership lineage flow)
                   (recoveries source-ownership lineage flow)
                   (recoveries conflicts case-insensitive flow) (recoveries flow)))) (reject))
  (def rows (map cons names clauses))
  (def (section (name : :symbol)) (stx-cdr (cdr (assq name rows))))
  (def (scalar (name : :symbol) default)
    (let (entry (assq name rows))
      (if entry
        (let (values (syntax->list (stx-cdr (cdr entry))))
          (unless (= (length values) 1) (reject)) (car values))
        (datum->syntax prefix default))))
  (def identities (syntax->list (section 'identity)))
  (unless (= (length identities) 3) (reject))
  (def lineage
    (if (assq 'lineage rows) (syntax->datum (section 'lineage)) '(canonical-language-compiler)))
  (make-language-declaration
   stx prefix identities
   (map (lambda (name) (cons name (section name)))
        '(syntax-kinds terminals lexical-rules rules extras keywords
          parser-entrypoints recoveries flow))
   (syntax->datum (scalar 'conflicts 'reject))
   (syntax->datum (scalar 'case-insensitive #f))
   lineage (syntax->datum (scalar 'source-ownership '()))))

(def (expand-language-grammar-syntax stx (compile-parser : :procedure) (bind-grammar-ir : :procedure)
                                     assembly-binding descriptor-binding begin-binding define-binding)
  (expand-language-declaration-syntax
   (read-language-declaration-syntax stx) compile-parser bind-grammar-ir
   assembly-binding descriptor-binding begin-binding define-binding))

;;; Admission retains contextual facts together with the exact canonical grammar.
(defstruct admitted-language-declaration (grammar origin lineage source-map) final: #t)
(defstruct language-declaration-bindings (grammar bound parser machine language) final: #t)

(def (derive-language-declaration-bindings (declaration : language-declaration))
  => language-declaration-bindings
  (def prefix (language-declaration-prefix declaration))
  (def (binding (suffix : :string))
    (datum->syntax prefix (string->symbol (string-append (symbol->string (syntax->datum prefix)) suffix))))
  (make-language-declaration-bindings
   (binding "-grammar") (binding "-bound-grammar-ir") (binding "-parser-ir")
   (binding "-parser") (binding (if (every (lambda (value) (syntax->datum value)) (language-declaration-identities declaration)) "-language-grammar" "-syntax"))))

;;; Construction and syntax admission do not publish artifacts.
(def (admit-language-declaration (declaration : language-declaration) grammar-name)
  => admitted-language-declaration
  (def stx (language-declaration-syntax declaration))
  (def lineage (language-declaration-lineage declaration))
  (def (section (name : :symbol)) (cdr (assq name (language-declaration-sections declaration))))
  (def origin
    (let (source (stx-source stx))
      (if source (call-with-output-string (lambda (port) (display source port))) "<unknown>")))
  (def (grammar-expression-datum expression)
    (let* ((datum (syntax->datum expression))
           (head (and (pair? datum)
                      (case (car datum)
                        ((seq) 'sequence)
                        ((prec) 'precedence)
                        (else (car datum)))))
           (canonical (and head (cons head (cdr datum)))))
      (unless (grammar-expression-header? canonical)
        (raise-syntax-error #f "invalid GrammarExpr declaration" expression stx))
      (let (children (cdr (syntax->list expression)))
        (case head
          ((empty literal layout-start layout-next layout-end token reference)
           canonical)
          ((sequence choice)
           (cons head (map grammar-expression-datum children)))
          ((optional repeat repeat1)
           (list head (grammar-expression-datum (car children))))
          ((field alias)
           (list head (cadr canonical)
                 (grammar-expression-datum (cadr children))))
          ((precedence)
           (list head (cadr canonical) (caddr canonical)
                 (grammar-expression-datum (caddr children))))))))
  (def syntax-rows (section 'syntax-kinds))
  (def terminal-rows (section 'terminals))
  (def lexical-rows (section 'lexical-rules))
  (def rule-rows (section 'rules))
  (def extra-names (section 'extras))
  (def keyword-rows (section 'keywords))
  (def entry-rows (section 'parser-entrypoints))
  (def recovery-rows (section 'recoveries))
  (def flow-rows (section 'flow))
  (def conflict-policy (language-declaration-conflict-policy declaration))
  (def case-insensitive? (language-declaration-case-insensitive? declaration))
  (def explicit-source-map (language-declaration-source-map declaration))
  (def (source-location value)
    (let (source (stx-source value))
      (list
       (cons 'path origin)
       (cons 'location
             (if source
               (call-with-output-string
                (lambda (port) (display source port)))
               origin))
       (cons 'generated? #f))))
  (def (section-sources (namespace : :symbol) rows)
    (cons
     namespace
     (stx-map
      (lambda (row)
        (syntax-case row ()
          ((name . _)
           (cons (syntax->datum #'name) (source-location #'name)))
          (_ (raise-syntax-error #f "invalid bound declaration row" row))))
      rows)))
  (def (field-sources rows)
    (cons
     'field
     (with-list-builder (emit)
       (stx-for-each
        (lambda (row)
          (syntax-case row ()
            ((kind _ (field ...))
             (stx-for-each
              (lambda (field)
                (emit (cons (list (syntax->datum #'kind) (syntax->datum field))
                            (source-location field))))
              #'(field ...)))
            (_ (raise-syntax-error #f "invalid bound syntax-kind row" row))))
        rows))))
  (let* ((source-map
          (append
           explicit-source-map
           (list
            (section-sources 'syntax-kind syntax-rows)
            (section-sources 'terminal terminal-rows)
            (section-sources 'lexical-rule lexical-rows)
            (section-sources 'rule rule-rows)
            (field-sources syntax-rows))))
         (grammar
          (list
           (cons 'schema +grammar-ir-schema+)
           (cons 'grammar (syntax->datum grammar-name))
           (cons 'syntax-kinds (syntax->datum syntax-rows))
           (cons 'terminals (syntax->datum terminal-rows))
           (cons 'lexical-rules (syntax->datum lexical-rows))
           (cons 'rules
                 (stx-map
                  (lambda (row)
                    (syntax-case row ()
                      ((name expression)
                       (list (syntax->datum #'name)
                             (grammar-expression-datum #'expression)))
                      (_ (raise-syntax-error #f "invalid grammar rule declaration" row stx))))
                  rule-rows))
           (cons 'extras
                 (map list (syntax->datum extra-names)))
           (cons 'keywords (syntax->datum keyword-rows))
           (cons 'parser-entrypoints (syntax->datum entry-rows))
           (cons 'recoveries (syntax->datum recovery-rows))
           (cons 'conflict-policy conflict-policy)
           (cons 'case-insensitive? case-insensitive?)
           (cons 'flow (syntax->datum flow-rows)))))
    (make-admitted-language-declaration grammar origin lineage source-map)))

;;; The common LR product is admitted during expansion, using the existing
;;; immutable artifact publisher. A cache hit returns its locator without
;;; loading, copying, validating or hashing the backend instruction datum.
(def (compile-lr-program-artifact (parser-locator : :pair) (output-dirs : :list))
  (let* ((schema +lr-program-cache-schema+)
         (key (sha256-text (serialize (list schema parser-locator))))
         (relative-path (string-append "gerbil-parser/compiled-language-program-cache/"
                                       (sha256-identity-filename key) ".scm"))
         (receipt (read-cache-receipt relative-path output-dirs schema key '(program)
                                      "invalid compiled LR program cache receipt")))
    (if receipt
      (cache-receipt-field receipt 'program)
      (let* ((parser-ir (load-compiled-language-artifact/roots
                         +parser-ir-schema+ parser-locator output-dirs))
             (program (compile-lr-contextual-program parser-ir (cadr parser-locator)))
             (locator (materialize-compiled-language-artifact/output-dirs program output-dirs))
             (serialized (serialize `((schema . ,schema) (key . ,key) (program . ,locator)))))
        (for-each (lambda (root)
                    (let (path (path-expand relative-path root))
                      (create-directory* (path-directory path))
                      (publish-text-content! path serialized))) output-dirs)
        locator))))

(def (validate-declaration-parser-admission (grammar : :list) (parser-locator : :pair)
                                            (source-map : :list) (output-dirs : :list))
  ;; A complete declaration cache can skip compiler invocation. Recheck the
  ;; current admission against its canonical nullable facts before publication;
  ;; this needs no lowering, fixed point or LR state reconstruction.
  (let* ((parser (load-compiled-language-artifact/roots
                  +parser-ir-schema+ parser-locator output-dirs))
         (spec (cdr (assq 'lr-spec parser)))
         (nullable (make-table test: eq?)))
    (for-each (lambda (name) (table-set! nullable name #t)) (lr-spec-ref spec 'nullable))
    (parameterize ((current-grammar-source-map source-map))
      (validate-resolved-repetitions (cdr (assq 'rules grammar)) nullable))))

;;; Publication consumes one admitted value; cache and compiler authority stay here.
(def (compile-admitted-language-declaration admitted compile-parser bind-grammar-ir
                                           output-dirs: (output-dirs (current-artifact-output-dirs)))
  (using ((admitted : admitted-language-declaration)
          (compile-parser : :procedure)
          (bind-grammar-ir : :procedure)
          (output-dirs : :list))
    (def grammar (admitted-language-declaration-grammar admitted))
    (def origin (admitted-language-declaration-origin admitted))
    (def lineage (admitted-language-declaration-lineage admitted))
    (def source-map (admitted-language-declaration-source-map admitted))
    (let-values (((grammar-locator bound-locator parser-locator _status)
                  (compile-language-declaration-artifacts/output-dirs
                   (list origin lineage source-map) grammar
                   (lambda () (bind-grammar-ir grammar origin lineage source-map))
                   (lambda () (parameterize ((current-grammar-source-map source-map))
                                (compile-parser grammar))) output-dirs)))
      (validate-declaration-parser-admission grammar parser-locator source-map output-dirs)
      (make-compiled-language-declaration
       grammar grammar-locator bound-locator parser-locator
       (compile-lr-program-artifact parser-locator output-dirs)))))

;;; Emission reads admitted products and hygienic bindings, with no compiler calls.
(def (emit-compiled-language-declaration (declaration : language-declaration)
                                         (compiled : compiled-language-declaration)
                                         (bindings : language-declaration-bindings)
                                         assembly-binding descriptor-binding begin-binding define-binding)
  (def prefix (language-declaration-prefix declaration))
  (def identities (language-declaration-identities declaration))
  (def grammar-binding (language-declaration-bindings-grammar bindings))
  (def bound-binding (language-declaration-bindings-bound bindings))
  (def ir-binding (language-declaration-bindings-parser bindings))
  (def machine-binding (language-declaration-bindings-machine bindings))
  (def language-binding (language-declaration-bindings-language bindings))
  (def admitted-grammar (compiled-language-declaration-grammar compiled))
  (def grammar-encoded (compiled-language-declaration-grammar-locator compiled))
  (def bound-encoded (compiled-language-declaration-bound-locator compiled))
  (def grammar-payload (encode-compiled-language-artifact grammar-encoded))
  (def bound-payload (encode-compiled-language-artifact bound-encoded))
  (def program-encoded (compiled-language-declaration-program-locator compiled))
  (def program-payload (encode-compiled-language-artifact program-encoded))
  ;; Runtime assembly receives sections from the same canonical grammar that
  ;; was bound, compiled and published, rather than replaying author sections.
  (def (emission-section (name : :symbol))
    (let (rows (cdr (assq name admitted-grammar)))
      (cons name (syntax->list
                  (datum->syntax prefix
                   (if (eq? name 'extras) (map car rows) rows))))))
  (datum->syntax prefix
   (list begin-binding
     (list assembly-binding grammar-binding bound-binding ir-binding machine-binding
           grammar-encoded grammar-payload bound-encoded bound-payload program-encoded program-payload
           (emission-section 'syntax-kinds)
           (emission-section 'lexical-rules)
           (emission-section 'rules)
           (emission-section 'extras)
           (emission-section 'parser-entrypoints))
     (list define-binding language-binding
           (append (list descriptor-binding +language-grammar-schema+)
                   identities (list grammar-binding ir-binding machine-binding #f))))))

;;; Native and imported author surfaces share canonical admission and publication.
(def (expand-language-declaration-syntax (declaration : language-declaration)
                                         (compile-parser : :procedure) (bind-grammar-ir : :procedure)
                                         assembly-binding descriptor-binding begin-binding define-binding)
  (def bindings (derive-language-declaration-bindings declaration))
  (def admitted
    (admit-language-declaration declaration (language-declaration-bindings-grammar bindings)))
  (expand-admitted-language-declaration/bindings
   declaration admitted bindings compile-parser bind-grammar-ir
   assembly-binding descriptor-binding begin-binding define-binding))

;;; POO normalization already produced canonical IR and effective context. This
;;; internal entry never reconstructs sections or invokes declaration admission.
(def (expand-admitted-language-declaration-syntax (declaration : language-declaration)
                                                  (admitted : admitted-language-declaration)
                                                  (compile-parser : :procedure) (bind-grammar-ir : :procedure)
                                                  assembly-binding descriptor-binding begin-binding define-binding)
  (expand-admitted-language-declaration/bindings
   declaration admitted (derive-language-declaration-bindings declaration)
   compile-parser bind-grammar-ir
   assembly-binding descriptor-binding begin-binding define-binding))

(def (expand-admitted-language-declaration/bindings (declaration : language-declaration)
                                                   (admitted : admitted-language-declaration)
                                                   (bindings : language-declaration-bindings)
                                                   (compile-parser : :procedure) (bind-grammar-ir : :procedure)
                                                   assembly-binding descriptor-binding begin-binding define-binding)
  (def compiled (compile-admitted-language-declaration admitted compile-parser bind-grammar-ir))
  (emit-compiled-language-declaration
   declaration compiled bindings assembly-binding descriptor-binding begin-binding define-binding))
