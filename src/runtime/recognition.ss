;;; -*- Gerbil -*-
;;; Private recognition values produced by generated parser machines.

(import (only-in ./token make-token token? token-lexeme token-end token-start)
        (only-in ./event-program event-program-value? event-program-value-start event-program-value-end))
(export recognition-node recognition-source prepare-recognition-source recognition-source? recognition-source-text
        recognition-source-offset recognition-source-token recognition-source-node
        relocate-recognition-value
        recognition-relocation? recognition-relocation-value recognition-relocation-delta
        make-recognition-node
        recognition-node?
        recognition-node-kind
        recognition-node-start
        recognition-node-end
        recognition-node-children
        make-recognition-fragment
        recognition-fragment?
        recognition-fragment-start
        recognition-fragment-end
        recognition-fragment-children
        make-recognition-child
        recognition-child?
        recognition-child-field
        recognition-child-field-set!
        recognition-child-value
        recognition-value-start
        recognition-value-end recognition-value-bounds with-recognition-value-bounds)

;;; These engine-owned values have no subclass protocol. Final classes let the
;;; compiler emit checked direct predicates and slot access in hot reducers.
(defstruct recognition-node (kind start end children) transparent: #t final: #t)
(defstruct recognition-fragment (start end children) transparent: #t final: #t)
(defstruct recognition-child (field value) transparent: #t final: #t)


;;; Position views share the semantic subtree. Collapse repeated moves of the
;;; same view so successive edits do not retain a chain of source snapshots.
(defstruct recognition-relocation (value delta) transparent: #t final: #t)
(def (relocate-recognition-value value (delta :- :fixnum) (force? #f))
  (cond
   ((recognition-relocation? value)
    (make-recognition-relocation (recognition-relocation-value value)
                                (+ delta (recognition-relocation-delta value))))
   ((and (zero? delta) (not force?)) value)
   (else (make-recognition-relocation value delta))))

(def (recognition-value-start value)
  (cond
   ((recognition-relocation? value)
    (+ (recognition-relocation-delta value)
       (recognition-value-start (recognition-relocation-value value))))
   ((token? value) (token-start value))
   ((recognition-node? value) (recognition-node-start value))
   ((recognition-fragment? value) (recognition-fragment-start value))
   ((event-program-value? value) (event-program-value-start value))
   (else (error "invalid recognition value" value))))

;;; Constructors need both endpoints. Classify the closed recognition value
;;; once rather than repeating token admission and variant dispatch for each
;;; endpoint. Position views retain their own displacement and source identity.
;;; Constructors need both endpoints. Classify the closed recognition value
;;; once rather than repeating token admission and variant dispatch for each
;;; endpoint. Position views retain their own displacement and source identity.
(defrule (with-recognition-value-bounds value-expr (start end) body ...)
  (let (current value-expr)
    (cond
     ((recognition-relocation? current)
      (let-values (((inner-start inner-end)
                    (recognition-value-bounds (recognition-relocation-value current))))
        (let ((start (+ (recognition-relocation-delta current) inner-start))
              (end (+ (recognition-relocation-delta current) inner-end))) body ...)))
     ((token? current)
      (let ((start (token-start current)) (end (token-end current))) body ...))
     ((recognition-node? current)
      (let ((start (recognition-node-start current)) (end (recognition-node-end current))) body ...))
     ((recognition-fragment? current)
      (let ((start (recognition-fragment-start current)) (end (recognition-fragment-end current))) body ...))
     ((event-program-value? current)
      (let ((start (event-program-value-start current)) (end (event-program-value-end current))) body ...))
     (else (error "invalid recognition value" current)))))

;;; External callers retain the multiple-value protocol. Constructor bodies
;;; expand at this classification boundary and need no transient values object.
(def (recognition-value-bounds value)
  (with-recognition-value-bounds value (start end) (values start end)))

(def (recognition-value-end value)
  (cond
   ((recognition-relocation? value)
    (+ (recognition-relocation-delta value)
       (recognition-value-end (recognition-relocation-value value))))
   ((token? value) (token-end value))
   ((recognition-node? value) (recognition-node-end value))
   ((recognition-fragment? value) (recognition-fragment-end value))
   ((event-program-value? value) (event-program-value-end value))
   (else (error "invalid recognition value" value))))

;;; Source-backed results share one UTF-8 boundary index. Preparing a source is
;;; linear in characters; every node/token endpoint is then a constant-time
;;; lookup, including nonmonotonic recursive publication. Own the text so a
;;; caller cannot invalidate admitted boundaries by mutating the original token.
(defstruct recognition-source (owned-text origin offsets) final: #t)

(def (prepare-recognition-source token)
  (unless (and (token? token) (exact-integer? (token-start token))
               (exact-integer? (token-end token)))
    (error "invalid recognition source token" token))
  (let* ((text (string-copy (token-lexeme token)))
         (length (string-length text)) (origin (token-start token)))
    ;; ASCII uses origin + character and needs no vector. Allocate a boundary
    ;; index only on the first multibyte scalar, then backfill the ASCII prefix.
    (let loop ((at 0) (byte origin) (offsets #f))
      (when offsets (vector-set! offsets at byte))
      (if (= at length)
        (begin
          (unless (= byte (token-end token))
            (error "recognition source byte span disagrees with text" token))
          (make-recognition-source text origin offsets))
        (let* ((code (char->integer (string-ref text at)))
               (index
                (if (or offsets (< code #x80)) offsets
                  (let (index (make-vector (+ length 1)))
                    (let prefix ((before 0))
                      (when (<= before at)
                        (vector-set! index before (+ origin before))
                        (prefix (+ before 1))))
                    index))))
          (unless (and (<= 0 code #x10ffff) (not (<= #xd800 code #xdfff)))
            (error "invalid Unicode scalar in recognition source" at))
          (loop (+ at 1)
                (+ byte (cond ((< code #x80) 1) ((< code #x800) 2)
                              ((< code #x10000) 3) (else 4))) index))))))

(def (recognition-source-text (source :- recognition-source))
  (string-copy (recognition-source-owned-text source)))

(def (recognition-source-offset (source :- recognition-source) character)
  (unless (and (exact-integer? character) (<= 0 character)
               (<= character (string-length (recognition-source-owned-text source))))
    (error "recognition boundary outside admitted source" character))
  (let (index (recognition-source-offsets source))
    (if index (vector-ref index character)
      (+ (recognition-source-origin source) character))))

(def (recognition-source-token (source :- recognition-source) (kind :- :symbol) (start :- :fixnum) (end :- :fixnum))
  (unless (<= start end) (error "reversed recognition token bounds" start end))
  (let ((begin (recognition-source-offset source start))
        (finish (recognition-source-offset source end)))
    (make-token kind (substring (recognition-source-owned-text source) start end) begin finish)))

(def (recognition-source-node (source :- recognition-source) (kind :- :symbol) (start :- :fixnum) (end :- :fixnum) (children :- :list))
  => recognition-node
  (unless (<= start end) (error "reversed recognition node bounds" start end))
  (make-recognition-node kind (recognition-source-offset source start)
                         (recognition-source-offset source end) children))
