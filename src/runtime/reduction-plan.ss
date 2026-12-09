;;; -*- Gerbil -*-
;;; Prepared semantic kernels; the LR driver owns stacks and branch admission.
;; Semantic dispatch needs generic declarations only. Keep class lifecycle,
;; reflection and aggregate CLOS syntax outside the parser's native closure.
(import (only-in :clan/poo/object .o .ref)
        (only-in :clan/poo/mop .defgeneric .defmethod)
        (only-in :std/vector/vector vector-map/index)
        (only-in ../compiler/lr production-rhs operand-actions)
        (only-in ./recognition make-recognition-fragment)
        (only-in ./reduce make-recognition-field-kernel make-recognition-alias-kernel)
        (only-in ./funcs recognition-sequence-append
                 recognition-sequence-start)
        (only-in ./event-reduce event-children-field event-children-alias)
        (only-in ./event-program event-program-append))
(export lr-operand-semantics prepare-lr-reduction-plans reduce-lr-stack-plan reduce-lr-vector-plan
        reduce-lr-source-plan reduce-lr-event-plan source-operand-offsets
        LRSemanticBackend. RecognitionSemantics. EventSemantics.
        resolve-lr-semantic-backend select-lr-action-factory prepare-lr-operand-semantics
        select-lr-action-factory$clos-generic)

;;; An empty marked operand is anchored at the next semantic input boundary,
;;; or the production's lookahead boundary when no later value has a start.
;;; Forward executors build this suffix index only upon encountering an empty
;;; marked operand; the reverse stack already has the following children.
(def (source-operand-offsets (width :- :fixnum) (items :- :list) (offset :- :fixnum) (start :- :procedure))
  (let (offsets (make-vector width))
    (let fill ((index 0) (rest items))
      (when (fx< index width)
        (vector-set! offsets index (start (car rest) #f))
        (fill (fx+ index 1) (cdr rest))))
    (let resolve ((index (fx- width 1)) (following offset))
      (when (fx>= index 0)
        (let (boundary (or (vector-ref offsets index) following))
          (vector-set! offsets index boundary)
          (resolve (fx- index 1) boundary))))
    offsets))

;;; Canonical operands remain diagnostic data. Preparation stages the finite
;;; backend/action dispatch once; request calls receive their own offset and
;;; fragment constructor. An absent step is the identity operand.
(def (event-field-kernel (name :- :symbol)) => :procedure
  (lambda (value offset _constructor) (event-children-field name value offset)))
(def (event-alias-kernel (name :- :symbol)) => :procedure
  (lambda (value offset _constructor) (event-children-alias name value offset)))

;;; Semantic families are native prototypes. Library extensions inherit and
;;; compose them; Core owns applicability, precedence, method combination and
;;; generic generations. Symbol aliases retain the existing API only.
(def LRSemanticBackend. (.o))
(def RecognitionSemantics. (.o (:: @ LRSemanticBackend.) name: 'recognition))
(def EventSemantics. (.o (:: @ LRSemanticBackend.) name: 'event))
(def semantic-backend-aliases
  (.o recognition: RecognitionSemantics. event: EventSemantics.))
(def (resolve-lr-semantic-backend backend)
  (if (symbol? backend) (.ref semantic-backend-aliases backend) backend))

(.defgeneric select-lr-action-factory (backend kind))
(.defmethod (select-lr-action-factory
              (backend (prototype RecognitionSemantics.)) (kind (eql 'field)))
  make-recognition-field-kernel)
(.defmethod (select-lr-action-factory
              (backend (prototype RecognitionSemantics.)) (kind (eql 'alias)))
  make-recognition-alias-kernel)
(.defmethod (select-lr-action-factory
              (backend (prototype EventSemantics.)) (kind (eql 'field)))
  event-field-kernel)
(.defmethod (select-lr-action-factory
              (backend (prototype EventSemantics.)) (kind (eql 'alias)))
  event-alias-kernel)

(def (prepare-operand-actions (field :- :procedure) (alias :- :procedure) (actions :- :list))
  (and (pair? actions)
       (let* ((action (car actions))
              (first (case (car action)
                       ((field) (field (cadr action)))
                       ((alias) (alias (cadr action)))))
              (remaining (prepare-operand-actions field alias (cdr actions))))
         (if remaining
           (lambda (value offset constructor)
             (remaining (first value offset constructor) offset constructor))
           first))))

(def (prepare-reduction-plan (field :- :procedure) (alias :- :procedure) production)
  (let* ((operands (production-rhs production))
         (plan (make-vector (length operands))))
    (let loop ((operands operands) (index 0))
      (when (pair? operands)
        (vector-set! plan index (prepare-operand-actions field alias (operand-actions (car operands))))
        (loop (cdr operands) (fx+ index 1))))
    plan))

;;; This private native carrier is the result of object-method preparation,
;;; not a second dispatch cache. Its callables belong to one explicit selection.
(defstruct lr-operand-semantics (field alias) final: #t)
(def (prepare-lr-operand-semantics backend) => lr-operand-semantics
  (let (selected (resolve-lr-semantic-backend backend))
    (make-lr-operand-semantics
      (select-lr-action-factory selected 'field)
      (select-lr-action-factory selected 'alias))))
(def (prepare-lr-reduction-plans backend (table :- :vector))
  (let (selected (if (lr-operand-semantics? backend) backend
                    (prepare-lr-operand-semantics backend)))
    (vector-map/index
     (lambda (_index production)
       (prepare-reduction-plan (lr-operand-semantics-field selected)
                               (lr-operand-semantics-alias selected) production)) table)))

;;; The deterministic executor consumes the immutable semantic stack directly.
;;; Each prepared field/alias chain retains declaration order. Prepending each
;;; completed operand restores source order without an intermediate value list.
;;; The canonical projection reducer remains an independent consumer.
(defrule (reduce-lr-cursor-plan actions offset (cursor initial read-value advance))
  (let ((width (vector-length actions)) (cursor initial))
    (case width
      ((0) '())
      ((1)
       (let ((step (vector-ref actions 0)) (input read-value))
         (if step (step input offset make-recognition-fragment) input)))
      (else
       (let loop ((index (fx- width 1)) (cursor cursor) (children '()))
         (if (fx>= index 0)
           (let* ((step (vector-ref actions index)) (input read-value)
                  (value (if step
                           (step input (if (null? input)
                                         (recognition-sequence-start children offset) offset)
                                 make-recognition-fragment)
                           input)))
             (loop (fx- index 1) advance (recognition-sequence-append value children)))
           children))))))
(def (reduce-lr-stack-plan (actions :- :vector) (stack :- :list) (offset :- :fixnum))
  (reduce-lr-cursor-plan actions offset (cursor stack (car cursor) (cdr cursor))))
(def (reduce-lr-vector-plan (actions :- :vector) (storage :- :vector) (top :- :fixnum) (offset :- :fixnum))
  (reduce-lr-cursor-plan actions offset
    (cursor top (vector-ref storage (fx- cursor 1)) (fx- cursor 1))))

;;; GLR retains its source-order association and request-local interner.
;;; Event construction retains its own sequential append discipline. Stage
;;; the join and empty value into the same ordered private traversal.
(defrule (define-source-plan-reducer name empty join empty? start)
  (def (name actions values offset constructor)
    (let (width (vector-length actions))
      (case width
        ((0) empty)
        ((1)
         (let (step (vector-ref actions 0))
           (if step (step (car values) offset constructor) (car values))))
        (else
         (let loop ((index 0) (remaining values) (children empty) (offsets #f))
           (if (fx< index width)
             (let* ((step (vector-ref actions index)) (input (car remaining))
                    (anchored? (and step (empty? input)))
                    (offsets (if anchored? (or offsets (source-operand-offsets width values offset start))
                               offsets)))
               (loop (fx+ index 1) (cdr remaining)
                     (join children (if step
                                      (step input (if anchored? (vector-ref offsets index) offset) constructor)
                                      input)) offsets))
             children)))))))

(define-source-plan-reducer reduce-lr-source-plan '() recognition-sequence-append
  null? recognition-sequence-start)
(defrule (empty-event-input? value) (or (not value) (null? value)))
(define-source-plan-reducer reduce-lr-event-plan #f event-program-append
  empty-event-input? recognition-sequence-start)
