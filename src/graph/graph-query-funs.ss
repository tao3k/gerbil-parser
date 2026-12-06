;;; -*- Gerbil -*-
;;; Pure, language-neutral selection over POO projected graph views.

(import (only-in :clan/poo/object .ref)
        (only-in :clan/poo/type validate List)
        (only-in ./graph-query-types GraphQueryPredicateOf)
        (only-in ./graph-query-objects
                 graph-query-context-view graph-query-context-index
                 graph-query-context-count))
(export graph-query-map graph-query-lineage? graph-query-select)

(def (%lineage-unchecked? by-id parent-of max-steps ancestor descendant)
  (let loop ((id descendant) (remaining max-steps))
    (and (> remaining 0)
         (let (record (hash-get by-id id))
           (and record
                (let (parent (parent-of record))
                  (and parent
                       (or (equal? parent ancestor)
                           (loop parent (- remaining 1))))))))))

(def (%lineage-any-target? by-id parent-of max-steps target-set descendant)
  (let loop ((id descendant) (remaining max-steps))
    (and (> remaining 0)
         (let (record (hash-get by-id id))
           (and record
                (let (parent (parent-of record))
                  (and parent
                       (or (hash-get target-set parent)
                           (loop parent (- remaining 1))))))))))

(def (graph-query-map context kind predicate)
  (let* ((view (graph-query-context-view context))
         (kind (validate (.ref context 'kind-type) kind))
         (predicate (validate (GraphQueryPredicateOf (.ref context 'record-type)) predicate))
         (kind-of (.ref view 'kind-of)))
    (filter
     (lambda (record)
       (and (equal? (kind-of record) kind)
            (predicate record)))
     (.ref view 'records))))

(def (graph-query-lineage? context ancestor descendant) => :boolean
  (let* ((ancestor (validate (.ref context 'id-type) ancestor))
         (descendant (validate (.ref context 'id-type) descendant))
         (view (graph-query-context-view context))
         (by-id (graph-query-context-index context))
         (parent-of (.ref view 'parent-of)))
    (if (%lineage-unchecked? by-id parent-of (graph-query-context-count context) ancestor descendant)
      #t #f)))

(def (graph-query-select context kind scope-id relation targets predicate)
  (unless (memq relation '(any at child-of descendant-of))
    (error "unknown graph relation" relation))
  (unless (list? targets)
    (error "graph query targets must be a list" targets))
  (let* ((kind (validate (.ref context 'kind-type) kind))
         (predicate (validate (GraphQueryPredicateOf (.ref context 'record-type)) predicate))
         (scope-id (validate (.ref context 'id-type) scope-id))
         (targets (validate (List (.ref context 'id-type)) targets))
         (view (graph-query-context-view context))
         (by-id (graph-query-context-index context))
         (max-steps (graph-query-context-count context))
         (id-of (.ref view 'id-of))
         (parent-of (.ref view 'parent-of))
         (kind-of (.ref view 'kind-of))
         (target-set (let ((ht (make-hash-table)))
                       (for-each (lambda (t) (hash-put! ht t #t)) targets)
                       ht)))
    (filter
     (lambda (record)
       (and (equal? (kind-of record) kind)
            (let (id (id-of record))
              (and (or (equal? id scope-id)
                       (%lineage-unchecked? by-id parent-of max-steps scope-id id))
                   (case relation
                     ((any) #t)
                     ((at) (hash-get target-set id))
                     ((child-of) (let (p (parent-of record)) (and p (hash-get target-set p))))
                     ((descendant-of)
                      (%lineage-any-target? by-id parent-of max-steps target-set id)))
                   (predicate record)))))
     (.ref view 'records))))
