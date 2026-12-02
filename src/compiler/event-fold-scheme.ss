;;; -*- Gerbil -*-
;;; Engine-owned native strategy source. No eval or runtime opcode fallback.
(import (only-in ./event-fold-ir event-fold-ir)
        (only-in ./event-fold-call-plan fold-fuse-single-use-calls)
        (only-in ../language/descriptor language-grammar-ir language-grammar-machine)
        (only-in ../runtime/machine parser-machine-grammar-digest)
        (only-in ./event-fold-program snapshot-fold-data)
        (only-in ./event-fold-scheme-context
                 current-fold-scheme-prefix current-fold-scheme-expressions
                 current-fold-scheme-definitions
                 current-fold-scheme-diagnostics fold-scheme-observed
                 current-fold-scheme-tape-kinds current-fold-scheme-effect-only)
        (only-in ./event-fold-scheme-statements
                 fold-scheme-statements fold-scheme-frame-statements fold-scheme-bindings fold-scheme-initial
                 current-fold-scheme-counter fold-scheme-fresh-name))
(export fold-consumer event-fold-scheme-source make-event-fold-consumer)

;; A declared consumer is resolved at generation. Fold effects still lower
;; to direct calls to a single request-local writer.
(defstruct fold-consumer ((module :- :symbol) (names :- :list)) final: #t)

(def (make-event-fold-consumer module make start token finish publish) => fold-consumer
  (def symbols (list make start token finish publish))
  (unless (and (symbol? module) (> (string-length (symbol->string module)) 1)
               (string-prefix? ":" (symbol->string module))
               (andmap symbol? symbols)
               (let distinct ((remaining symbols))
                 (or (null? remaining)
                     (and (not (memq (car remaining) (cdr remaining)))
                          (distinct (cdr remaining))))))
    (error "invalid native Fold consumer binding"))
  (make-fold-consumer module symbols))

(def fold-consumer-imports
  '(make-fold-tape fold-tape-start! fold-tape-token! fold-tape-finish! fold-tape-publish!))

(def (fold-consumer-import consumer)
  (if (eq? consumer 'tape)
    `(only-in :gerbil-parser/src/runtime/fold-tape ,@fold-consumer-imports)
    (let (names (fold-consumer-names consumer))
      `(rename-in (only-in ,(fold-consumer-module consumer) ,@names)
          ,@(map list names fold-consumer-imports)))))

(def (validate-helper-graph (helpers : :list) (line : :list) (finish : :list))
  (def visited (make-table test: eq?))
  (def (visit (name : :symbol) (active : :list))
    (let (helper (assq name helpers))
      (unless helper (error "unknown native fold helper" name))
      (when (memq name active) (error "recursive native fold helper" name))
      (unless (table-ref visited name #f)
        (walk (caddr helper) (cons name active))
        (table-set! visited name #t))))
  (def (walk (forms : :list) (active : :list))
    (for-each
     (lambda (form)
       (case (car form)
         ((call-source-helper)
          (visit (cadr form) active))
         ((if join-once) (walk (caddr form) active) (walk (cadddr form) active))
         ((for-line-bytes) (walk (list-ref form 4) active))
         ((with-source-bounds) (walk (cadddr form) active))))
     forms))
  (walk line '())
  (walk finish '())
  ;; Reject dormant cycles too: generated products must be closed.
  (for-each (lambda (helper) (visit (car helper) '())) helpers))

(def (helper-definition (helper : :list) (names : :list))
  (let* ((initial (cadr helper))
         (bindings (fold-scheme-bindings initial))
         (parameters (if (= (length helper) 4) (cadddr helper) '()))
         (arguments (map (lambda (_) (fold-scheme-fresh-name 'argument)) parameters)))
    `(def (,(cdr (assq (car helper) names)) source-bytes from until events ,@arguments)
       ,(fold-scheme-observed (car helper)
       `(begin (fold-source-frame-boundaries! source-bytes from until)
        (let ((slots ,(fold-scheme-initial initial))
             (start from) (end until))
         ,@(map (lambda (parameter argument)
                  `(vector-set! slots ,(caddr (cdr (assq parameter bindings))) ,argument))
                parameters arguments)
         ,@(fold-scheme-frame-statements (caddr helper) bindings '() names)
         events))))))

(def (event-fold-scheme-source name grammar root initial line finish
                               (helpers '()) (parameters '()) (consumer 'events))
  (unless (or (memq consumer '(events tape)) (fold-consumer? consumer))
    (error "invalid Fold consumer" consumer))
  (parameterize ((current-fold-scheme-counter 0)
                 (current-fold-scheme-prefix name)
                 (current-fold-scheme-expressions (make-table test: equal?))
                 (current-fold-scheme-definitions '())
                 ;; Consumer statements mutate the same request-owned writer.
                 ;; Sharing a statement cannot replace it, so its result
                 ;; need not be assigned back into the caller's event slot.
                 (current-fold-scheme-effect-only
                  (or (current-fold-scheme-effect-only) (not (eq? consumer 'events))))
                 (current-fold-scheme-tape-kinds
                  (and (not (eq? consumer 'events))
                       (let loop ((kinds (cdr (assq 'syntax-kinds (language-grammar-ir grammar))))
                                  (index 0))
                         (if (null? kinds) '()
                           (cons (list (caar kinds) index)
                                 (loop (cdr kinds) (+ index 1))))))))
    (apply fold-scheme-source-owned grammar consumer
           (snapshot-fold-data (list name root initial line finish helpers parameters)))))

(def (fold-scheme-source-owned grammar consumer (name : :symbol) (root : :symbol)
                               (initial : :list) (line : :list) (finish : :list)
                               (helpers : :list) (parameters : :list))
  ;; Snapshot/cycle admission precedes the shared typed lowering. Both products
  ;; use the same grammar-kind checks, state types, helper arity and digest.
  (let* ((ir (event-fold-ir name grammar root initial line finish helpers parameters))
         (digest (hash-get ir "parser_digest"))
         (tape? (current-fold-scheme-tape-kinds))
         (grammar-digest (and tape? (parser-machine-grammar-digest
                                      (language-grammar-machine grammar))))
         (binder (string->symbol (string-append "bind-" (symbol->string name))))
         (bindings (fold-scheme-bindings initial))
         (names (map (lambda (helper) (cons (car helper) (fold-scheme-fresh-name 'helper))) helpers)))
    (validate-helper-graph helpers line finish)
    (call-with-output-string
     (lambda (port)
       (display ";;; Generated by the engine native EventFold compiler.\n" port)
       (let (forms
        `((import (only-in :gerbil-parser/src/runtime/source-lines
                           fold-source-byte-spans fold-source-frame-boundaries! fold-source-input-bytes)
                  ,@(if tape?
                      (list (fold-consumer-import consumer)) '())
                  (only-in :gerbil-parser/src/compiler/event-list-marker
                           event-byte-indent-column scan-event-list-marker-bytes)
                  (only-in :gerbil-parser/src/runtime/event-fold-lines
                           fold-key-byte? fold-byte-prefix? fold-byte-marker-level
                           line-starts-with-ascii-ci? fold-line-prefix-boundary?
                           fold-line-blank? fold-line-has-word-after-prefix?
                           fold-line-has-key-after-prefix? fold-line-name-set-contains?)
                  (only-in :gerbil-parser/src/compiler/event-fold-future
                           ascii-lower-byte current-future-scan-cache fold-future-cache-for
                           fold-future-index-for fold-future-named-index
                           fold-future-named-index-result fold-future-heading-title?
                           fold-future-marker-before-boundary? fold-source-slices-equal?)
                  ,@(if (current-fold-scheme-diagnostics)
                      '((only-in :gerbil-parser/src/runtime/fold-cost call-with-fold-cost fold-cost-count!)) '()))
          ,@(map (lambda (helper) (helper-definition helper names)) helpers)
          (export ,name ,binder)
          (def (,binder expected-digest)
            (unless (equal? expected-digest ,digest)
              (error "native EventFold product identity mismatch"))
            ,(if (current-fold-scheme-diagnostics)
               '(error "diagnostic Fold cannot bind a production performance entry") name))
          (def (,name source (overrides '()))
            (parameterize ((current-future-scan-cache #f))
              (let ((source-bytes ,(fold-scheme-observed 'source-encoding
                                                       '(fold-source-input-bytes source)))
                    (slots ,(fold-scheme-initial initial)))
                (for-each
                 (lambda (override)
                   (unless (and (exact-integer? (cdr override)) (>= (cdr override) 0))
                     (error "invalid native fold parameter override" override))
                   (case (car override)
                     ,@(map
                        (lambda (entry)
                          `((,(car entry))
                            ,(if (and (exact-integer? (cadr entry)) (>= (cadr entry) 0))
                               `(vector-set! slots ,(caddr (cdr (assq (car entry) bindings)))
                                              (cdr override))
                               `(error "native fold parameter is not unsigned" override))))
                        initial)
                     (else (error "undeclared native fold parameter" override))))
                 overrides)
                (let* ((events
                        (fold-source-byte-spans source-bytes
                          ,(if tape?
                             `(fold-tape-start!
                               ,(if (eq? consumer 'tape)
                                  `(make-fold-tape ',(string->utf8
                                                      (string-append "OEV1" grammar-digest)))
                                  `(make-fold-tape source-bytes ,grammar-digest overrides))
                               ,(cadr (assq root tape?)))
                             `(list '(start ,root)))
                          (lambda (start end events)
                            (begin
                              ,@(fold-scheme-frame-statements line bindings '() names)
                              events))))
                       (start 0) (end 0))
                  (begin
                    (void)
                    ,@(fold-scheme-statements finish bindings '() names))
                  ;; Every outer event cell is allocated by this request's
                  ;; root, transitions or closed helpers. No callback can
                  ;; retain that private spine; publication consumes it once.
                  ;; Event payloads (including quoted markers) stay untouched.
                  ,(fold-scheme-observed 'event-publication
                                        (if tape?
                                          '(begin (fold-tape-finish! events)
                                                  (fold-tape-publish! events))
                                          '(reverse! (cons '(finish) events))))))))))
         (for-each
          (lambda (form) (write form port) (newline port))
          (let (complete (cons (car forms)
                            (append (reverse (current-fold-scheme-definitions)) (cdr forms))))
            (if (and tape? (not (current-fold-scheme-diagnostics)))
              (fold-fuse-single-use-calls complete) complete))))))))
