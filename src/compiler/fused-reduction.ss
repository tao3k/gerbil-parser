;;; -*- Gerbil -*-
;;; Descriptor-bound fused reductions; no builtin language imports or dispatch.
(import (only-in ./lr-table validate-lr-tables)
        (only-in :clan/poo/object .o .cc .ref .slot? object?)
        (only-in :clan/poo/type define-type validate)
        (only-in :tao3k/yuanxu/types/contracts yuanxu-predicate-contract)
        (only-in ../language/descriptor language-grammar? language-grammar-ir language-grammar-machine)
        (only-in ../runtime/machine parser-machine-grammar-digest parser-machine-ir)
        (only-in ./build-strategy BuildStrategy. build-strategy-common-shape?
                 make-bound-build-strategy declare-build-strategy-provider)
        (only-in ./lr lr-spec-ref production-table production-id production-lhs
                 production-rhs production-action operand-actions validate-production-semantics
                 compute-nullable base-symbol nonterminal-symbol? nonterminal-name))
(export FusedReductionStrategy. FusedReductionStrategyContract
        make-fused-reduction-strategy fused-production-expression)

(def (strategy-productions candidate)
  (lr-spec-ref (cdr (assq 'lr-spec (language-grammar-ir (.ref candidate 'descriptor)))) 'productions))

(def (strategy-table candidate)
  (production-table (strategy-productions candidate)))

(def (strategy-name? name) => :boolean
  (if (and (symbol? name)
           (not (memq name '(begin import export def quote lambda let let* if case else
                            car cdr cons values error token-start event-program-append
                            make-recognition-fragment recognition-children-field recognition-children-alias
                            event-children-field event-children-alias association-row-index-ref
                            recognition-sequence-for-action recognition-sequence-append recognition-sequence->list
                            recognition-sequence-start)))
           (let (text (symbol->string name))
             (and (> (string-length text) 0) (char-alphabetic? (string-ref text 0))
                  (andmap (lambda (ch) (or (char-alphabetic? ch) (char-numeric? ch) (memq ch '(#\- #\_))))
                          (string->list text)))))
    #t #f))

;;; Admit the entire action algebra before any form is emitted. Both semantic
;;; backends use the same ordered field/alias declarations and production IDs.
(def (strategy-shape? candidate) => :boolean
  (if (with-catch (lambda (_) #f)
        (lambda ()
          (and (build-strategy-common-shape? candidate)
               (eq? (.ref candidate 'provider) +fused-reduction-provider+)
               (andmap (lambda (slot) (.slot? candidate slot)) '(step-name event-name digest-name))
               (let (names (map (lambda (slot) (.ref candidate slot)) '(step-name event-name digest-name)))
                 (and (andmap strategy-name? names)
                      (not (eq? (car names) (cadr names)))
                      (not (eq? (car names) (caddr names)))
                      (not (eq? (cadr names) (caddr names)))))
               (let (productions (validate-production-semantics (strategy-productions candidate)
                      (lr-spec-ref (cdr (assq 'lr-spec (language-grammar-ir (.ref candidate 'descriptor)))) 'declarations)))
                 (let (spec (cdr (assq 'lr-spec (language-grammar-ir (.ref candidate 'descriptor)))))
                   (validate-lr-tables productions (lr-spec-ref spec 'actions) (lr-spec-ref spec 'gotos)))
                 (and (pair? productions)
                      (every (lambda (production)
                               (memq (production-action production) '(pass concat)))
                             productions)
                      #t)))))
    #t #f))

(define-type FusedReductionStrategyContract
  (yuanxu-predicate-contract 'gerbil-parser/fused-reduction-strategy strategy-shape?))

(def (stack-tail-name (prefix : :string) (index : :fixnum))
  (string->symbol (string-append prefix (number->string index))))

(def (nth-tail name (count : :fixnum))
  (let loop ((n count) (value name))
    (if (zero? n) value (loop (fx- n 1) `(cdr ,value)))))

;; Share each stack suffix in generated let* bindings. Repeating an nth-tail
;; expression for every operand makes wide production source quadratic.
(def (stack-value-bindings (count : :fixnum))
  (let loop ((remaining count) (tail 'semantic-values) (bindings '()))
    (if (zero? remaining)
      (values (reverse bindings) tail)
      (let* ((index (fx- remaining 1))
             (operand (stack-tail-name "v" index))
             (next (stack-tail-name "tail" index))
             (bound (cons (list operand `(car ,tail)) bindings)))
        (if (zero? index)
          (values (reverse bound) `(cdr ,tail))
          (loop index next (cons (list next `(cdr ,tail)) bound)))))))

(def (operand-expression value operand offset)
  (foldl
   (lambda (action current)
     (case (car action)
       ((field)
        `(recognition-children-field ',(cadr action)
           (recognition-sequence-for-action ,current) ,offset
           make-recognition-fragment))
       ((alias)
        `(recognition-children-alias ',(cadr action)
           (recognition-sequence-for-action ,current) ,offset))
       (else (error "unsupported fused reduction operand action" action))))
   value (operand-actions operand)))

(def (nullable-operand? operand (nullable : :table)) => :boolean
  (if (let (base (base-symbol operand))
        (and (nonterminal-symbol? base) (table-ref nullable (nonterminal-name base) #f)))
    #t #f))

;;; Share each required suffix bound once. Only aliases of nullable operands
;;; need a later sibling's origin; nonnullable productions emit no extra work.
(def (fused-production-expression production (nullable : :table))
  (unless (memq (production-action production) '(pass concat))
    (error "unsupported fused reduction semantic action" (production-action production)))
  (let* ((rhs (production-rhs production))
         (count (length rhs))
         (operands (list->vector rhs))
         (boundaries (make-vector count #f))
         (bindings '()))
    (def (following-bound (index : :fixnum))
      (if (fx>= index count) 'offset
        (or (vector-ref boundaries index)
            (let* ((following (if (nullable-operand? (vector-ref operands index) nullable)
                               (following-bound (fx+ index 1)) 'offset))
                   (name (stack-tail-name "source-offset" index)))
              (set! bindings
                (cons `(,name (recognition-sequence-start ,(stack-tail-name "v" index) ,following)) bindings))
              (vector-set! boundaries index name)
              name))))
    (let (value
          (let loop ((remaining rhs) (index 0) (combined ''()))
            (if (null? remaining) combined
              (let* ((operand (car remaining))
                     (offset (if (and (nullable-operand? operand nullable)
                                      (any (lambda (action) (eq? (car action) 'alias)) (operand-actions operand)))
                               (following-bound (fx+ index 1)) 'offset))
                     (value (operand-expression (stack-tail-name "v" index) operand offset)))
                (loop (cdr remaining) (fx+ index 1)
                  (if (and (eq? (production-action production) 'pass) (= count 1)) value
                    `(recognition-sequence-append ,combined ,value)))))))
      (if (null? bindings) value `(let* ,(reverse bindings) ,value)))))

(def (step-clause (table : :vector) (nullable : :table) (production-id : :fixnum))
  (let* ((production (vector-ref table production-id))
         (count (length (production-rhs production))))
    (let-values (((bindings remaining-values) (stack-value-bindings count)))
      `((,production-id)
        (let* ((remaining-states ,(nth-tail 'states count))
               ,@bindings
               (remaining-values ,remaining-values)
               (offset (if (pair? rest) (token-start (car rest))
                         input-end-offset))
               (value ,(fused-production-expression production nullable))
               (entry (and (pair? remaining-states)
                           (association-row-index-ref
                            goto-index (car remaining-states)
                            ',(production-lhs production))))
               (target (and entry (cdr entry))))
          (if target
            (values target (cons target remaining-states)
                    (cons value remaining-values))
            (values #f #f #f)))))))

(def (step-definition (table : :vector) (nullable : :table) (name : :symbol))
  `(def (,name production-id states semantic-values rest
                      input-end-offset goto-index)
     (case production-id
       ,@(let loop ((i 0) (acc '()))
           (if (= i (vector-length table)) (reverse acc)
             (loop (fx+ i 1) (cons (step-clause table nullable i) acc))))
       (else (error "unknown generated reduction" production-id)))))
(def (event-step-definition form (step-name : :symbol) (event-name : :symbol))
  (cond
   ((eq? form step-name) event-name)
   ((eq? form 'recognition-sequence-append) 'event-program-append)
   ((eq? form 'recognition-children-field) 'event-children-field)
   ((eq? form 'recognition-children-alias) 'event-children-alias)
   ((not (pair? form)) form)
   ((eq? (car form) 'recognition-sequence-for-action)
    (event-step-definition (cadr form) step-name event-name))
   ((eq? (car form) 'quote) form)
   (else (cons (event-step-definition (car form) step-name event-name)
               (event-step-definition (cdr form) step-name event-name)))))

(def (fused-reduction-module strategy)
  (validate FusedReductionStrategyContract strategy)
  (let-values (((_names nullable) (compute-nullable (strategy-productions strategy))))
    (let* ((table (strategy-table strategy)) (name (.ref strategy 'step-name))
           (event-name (.ref strategy 'event-name)) (digest-name (.ref strategy 'digest-name))
           (step (step-definition table nullable name)))
      `(begin
         (import (only-in :gerbil-parser/src/runtime/event-program event-program-append)
                 (only-in :gerbil-parser/src/runtime/recognition make-recognition-fragment)
                 (only-in :gerbil-parser/src/runtime/reduce recognition-children-field recognition-children-alias)
                 (only-in :gerbil-parser/src/runtime/event-reduce event-children-field event-children-alias)
                 (only-in :gerbil-parser/src/runtime/funcs association-row-index-ref recognition-sequence->list
                          recognition-sequence-for-action recognition-sequence-append recognition-sequence-start)
                 (only-in :gerbil-parser/src/runtime/token token-start))
         (export ,name ,event-name ,digest-name)
         (def ,digest-name ,(.ref strategy 'digest))
         ,step ,(event-step-definition step name event-name)))))

(def (emit-fused-reduction-module strategy port)
  ;; Validate and materialize before writing even the first output byte.
  (let (form (fused-reduction-module strategy))
    (using ((port : :port))
      (display ";;; Generated by the engine FusedReductionStrategy from Parser IR.\n" port)
      (write form port) (newline port))))

(def +fused-reduction-provider+
  (declare-build-strategy-provider 'fused-reductions 'scheme strategy-shape? emit-fused-reduction-module))

(def FusedReductionStrategy.
  (.o (:: self BuildStrategy.)
      provider: +fused-reduction-provider+
      step-name: 'direct-step
      event-name: 'direct-event-step
      digest-name: 'direct-grammar-digest))

(def (make-fused-reduction-strategy descriptor (prototype FusedReductionStrategy.))
  (let (strategy (make-bound-build-strategy descriptor prototype))
    (validate FusedReductionStrategyContract strategy)
    strategy))
