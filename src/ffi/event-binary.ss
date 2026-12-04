;;; ParseArtifact binary layout and exact-buffer event publication.
(import (only-in ../runtime/parse-cost with-parser-cost-stage)
        (only-in ./schema +event-abi-version+)
        (only-in :std/vector/u8vector little u8vector-u32-set!)
        (only-in :std/encoding/hex hex-decode)
        (only-in ../runtime/token token-kind token-start token-end)
        (only-in ./language-abi-context language-abi-context
                 language-abi-context-syntax-kind-index
                 language-abi-context-terminal-index language-abi-context-field-index language-abi-context-event-row-writer))
(export +binary-header-size+ +binary-event-size+ copy-digest! write-event! abi-event-payload)

(def +binary-header-size+ 80)
(def +binary-event-size+ 24)

(def +event-tags+
  (hash (start-node 1)
        (finish-node 2)
        (start-field 3)
        (finish-field 4)
        (token 5)))

(def (required-index (table :~ hash-table?) (symbol : :symbol) (domain : :symbol))
  (or (hash-get table symbol)
      (error "ParseArtifact ABI symbol is outside descriptor" domain symbol)))

(def (copy-digest! (payload : :u8vector) (offset : :fixnum) (digest : :string))
  (let (bytes (hex-decode digest 7))
    (unless (= (u8vector-length bytes) 32)
      (error "invalid ParseArtifact digest" digest))
    (subu8vector-move! bytes 0 32 payload offset)))

(def (write-event! (language : language-abi-context) (payload : :u8vector) (row : :fixnum) (event : :vector))
  (let* ((offset (+ +binary-header-size+ (* row +binary-event-size+)))
         (tag (vector-ref event 0))
         (number (required-index +event-tags+ tag 'event-tag))
         (write-row! (language-abi-context-event-row-writer language)))
    (case tag
      ((start-node finish-node)
       (let (position (vector-ref event 3))
         (write-row! payload offset number
           (required-index (language-abi-context-syntax-kind-index language)
                           (vector-ref event 2) 'syntax-kind)
           (vector-ref event 1)
           (if (eq? tag 'start-node) position 0)
           (if (eq? tag 'finish-node) position 0))))
      ((start-field finish-field)
       (let (position (vector-ref event 2))
         (write-row! payload offset number
           (required-index (language-abi-context-field-index language)
                           (vector-ref event 1) 'field)
           0 (if (eq? tag 'start-field) position 0)
           (if (eq? tag 'finish-field) position 0))))
      ((token)
       (write-row! payload offset number
         (required-index (language-abi-context-terminal-index language)
                         (vector-ref event 2) 'token-kind)
         (vector-ref event 1) (vector-ref event 4) (vector-ref event 5))))))

;;; Validate/count without event objects, then publish one exact-sized buffer.
;;; Both passes consume the same immutable recognition/program representation.
;;; The thunk keeps binary allocation/catalog failures outside the parse catch.
(def (abi-event-payload (language : language-abi-context) (grammar-digest : :string) (source-digest : :u8vector) (walk : :procedure)) => :procedure
  (let (count 0)
    (def (count-node _tag _id _kind _position) (set! count (+ count 1)))
    (def (count-field _tag _field _position) (set! count (+ count 1)))
    (def (count-token _id _token) (set! count (+ count 1)))
    (with-parser-cost-stage 'abi-event-validation (walk count-node count-field count-token))
    (lambda ()
      (let ((payload (make-u8vector (+ +binary-header-size+ (* count +binary-event-size+)) 0))
            (row 0) (write-row! (language-abi-context-event-row-writer language)))
        (def (emit-row! tag index id start end)
          (let (offset (+ +binary-header-size+ (* row +binary-event-size+)))
            (write-row! payload offset tag index id start end)
            (set! row (+ row 1))))
        (def (emit-node! tag id kind position)
          (emit-row! (if (eq? tag 'start-node) 1 2)
                     (required-index (language-abi-context-syntax-kind-index language) kind 'syntax-kind)
                     id (if (eq? tag 'start-node) position 0)
                     (if (eq? tag 'finish-node) position 0)))
        (def (emit-field! tag field position)
          (emit-row! (if (eq? tag 'start-field) 3 4)
                     (required-index (language-abi-context-field-index language) field 'field)
                     0 (if (eq? tag 'start-field) position 0)
                     (if (eq? tag 'finish-field) position 0)))
        (def (emit-token! id token)
          (emit-row! 5 (required-index (language-abi-context-terminal-index language)
                                      (token-kind token) 'token-kind)
                     id (token-start token) (token-end token)))
        (with-parser-cost-stage 'abi-event-publication (walk emit-node! emit-field! emit-token!))
        (unless (= row count) (error "ABI event count changed during publication"))
        (subu8vector-move! #u8(71 80 65 49) 0 4 payload 0)
        (u8vector-u32-set! payload 4 +event-abi-version+ little)
        (u8vector-u32-set! payload 12 count little)
        (copy-digest! payload 16 grammar-digest)
        (subu8vector-move! source-digest 0 32 payload 48)
        payload))))

