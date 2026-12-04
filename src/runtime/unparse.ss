;;; -*- Gerbil -*-
;;; SPDX-FileCopyrightText: 2026 tao3k team and Contributors
;;; SPDX-License-Identifier: Apache-2.0 AND LGPL-2.1-or-later
;;;
;;; POO + `:clan/poo/mop` Extensible High-Performance CST Unparser
;;; (`src/runtime/unparse.ss`):
;;;
;;;   Operates directly on `gerbil-parser`'s native CST (`syntax-node`,
;;;   `syntax-field`, `token` from `src/runtime/cst.ss` & `src/runtime/token.ss`)
;;;   and combines full POO/MOP open-world extensibility with O(1) throughput:
;;;     1. `UnparserPolicy.` is a native self-bound POO prototype whose O(1)
;;;        lookup tables (`.indent-cache`, `.hazard-pair-tbl`, `.spaced-ops-tbl`,
;;;        `.kw-space-after-tbl`, `.word-kinds-tbl`, `.skip-extras-tbl`,
;;;        `.block-node-tbl`, `.line-node-tbl`, `.unary-node-tbl`) are memoized
;;;        lazy POO computed slots (inheriting or refining ANY slot via `@`/`=>`
;;;        automatically refreshes its dependent O(1) tables).
;;;     2. 2-char ASCII punctuation hazards pack into one fixnum `(c0 << 8) | c1`
;;;        (ZERO `string-append` allocation in the hot loop) + 32-depth cached
;;;        indent vector (ZERO per-line `make-string` allocation).
;;;     3. Generation-checked O(1) CLOS specialization cache over
;;;        `(.defgeneric emit-cst-node (policy kind node depth out))`:
;;;        default nodes execute with ZERO per-node CLOS frame overhead, while
;;;        any `.defmethod` specialization on `(policy, kind)` is automatically
;;;        observed on generation advance with full `call-next-method` semantics!

(import (only-in :clan/poo/object .def .@ .call)
        (only-in :clan/poo/mop
                 .defgeneric .defmethod .generic-object prototype-instance?
                 clos-generic-binding-current clos-generic-generation
                 clos-generic-methods clos-method-specializers
                 clos-specializer-kind clos-specializer-object)
        (only-in ./artifact
                 parse-artifact-success? parse-artifact-events parse-artifact-ref
                 event-kind token-event-lexeme)
        (only-in ./token
                 make-token token? token-kind token-lexeme token-start token-end)
        (only-in ./cst
                 make-syntax-node syntax-node? syntax-node-kind syntax-node-children
                 make-syntax-field syntax-field? syntax-field-name syntax-field-children
                 parse-artifact->cst))

(export ;; Synthetic CST constructors over native `syntax-node` / `syntax-field` / `token`
        cst-node
        cst-field
        cst-tok
        cst-item?
        cst-node-of?
        cst-field-of?
        cst-find-field
        cst-field-first-lex
        cst-field-first-sym
        cst-token-count
        cst-strip-extras
        cst-structural-equal?
        parse-artifact->source-fast
        ;; POO/MOP UnparserPolicy prototypes & generics
        UnparserPolicy.
        CompactUnparserPolicy.
        CStyleUnparserPolicy.
        unparser-policy-unparse
        unparser-policy-from-artifact
        emit-cst-node
        emit-cst-node$clos-generic
        emit-cst-node-generic
        emit-cst-inline-items
        emit-cst-block-node
        emit-cst-line-node
        emit-cst-item
        cst->string
        unparse-artifact
        verify-cst-roundtrip!)

;;; =========================================================================
;;; 1. Native CST Helpers over `syntax-node` / `syntax-field` / `token`
;;; =========================================================================

(def (cst-node kind children (start 0) (end 0))
  (make-syntax-node kind start end children))

(def (cst-field name children (start 0) (end 0))
  (make-syntax-field name start end children))

(def (cst-tok kind lexeme (start 0) (end 0))
  (make-token kind lexeme start end))

(def (cst-item? x)
  (or (syntax-node? x) (syntax-field? x) (token? x)))

(def (cst-node-of? x kind)
  (and (syntax-node? x) (eq? (syntax-node-kind x) kind)))

(def (cst-field-of? x name)
  (and (syntax-field? x) (eq? (syntax-field-name x) name)))

(def (cst-find-field children name)
  (let lp ((xs children))
    (cond ((null? xs) #f)
          ((cst-field-of? (car xs) name) (car xs))
          (else (lp (cdr xs))))))

(def (cst-field-first-lex fld)
  (and fld
       (pair? (syntax-field-children fld))
       (token? (car (syntax-field-children fld)))
       (token-lexeme (car (syntax-field-children fld)))))

(def (cst-field-first-sym fld)
  (let ((lx (cst-field-first-lex fld)))
    (and lx (string->symbol lx))))

(def (cst-token-count item)
  (cond
    ((token? item) 1)
    ((syntax-field? item)
     (let lp ((xs (syntax-field-children item)) (n 0))
       (if (null? xs) n (lp (cdr xs) (fx+ n (cst-token-count (car xs)))))))
    ((syntax-node? item)
     (let lp ((xs (syntax-node-children item)) (n 0))
       (if (null? xs) n (lp (cdr xs) (fx+ n (cst-token-count (car xs)))))))
    (else 0)))

(def (%as-skip-table skip-extras)
  (cond
    ((hash-table? skip-extras) skip-extras)
    ((null? skip-extras) #f)
    ((pair? skip-extras)
     (let ((ht (make-hash-table-eq)))
       (for-each (lambda (k) (hash-put! ht k #t)) skip-extras)
       ht))
    (else #f)))

;;; Strip trivia tokens from a native `syntax-node` CST in one pass (O(N), O(1) filter).
(def (cst-strip-extras item skip-extras)
  (let ((skip-tbl (%as-skip-table skip-extras)))
    (if (not skip-tbl)
      item
      (letrec ((filter-children
                (lambda (xs)
                  (let lp ((rem xs) (acc '()))
                    (if (null? rem)
                      (reverse acc)
                      (let ((ch (car rem)))
                        (cond
                          ((and (token? ch) (hash-get skip-tbl (token-kind ch)))
                           (lp (cdr rem) acc))
                          ((syntax-node? ch)
                           (lp (cdr rem)
                               (cons (make-syntax-node (syntax-node-kind ch) 0 0
                                                       (filter-children (syntax-node-children ch)))
                                     acc)))
                          ((syntax-field? ch)
                           (lp (cdr rem)
                               (cons (make-syntax-field (syntax-field-name ch) 0 0
                                                        (filter-children (syntax-field-children ch)))
                                     acc)))
                          (else
                           (lp (cdr rem) (cons ch acc))))))))))
        (cond
          ((syntax-node? item)
           (make-syntax-node (syntax-node-kind item) 0 0
                             (filter-children (syntax-node-children item))))
          ((syntax-field? item)
           (make-syntax-field (syntax-field-name item) 0 0
                              (filter-children (syntax-field-children item))))
          (else item))))))

;;; Span-independent structural CST equality (ignores byte offsets `start`/`end`
;;; so whitespace-normalized roundtrips verify exact tree + token isomorphism).
(def (cst-structural-equal? a b)
  (cond
    ((and (token? a) (token? b))
     (and (eq? (token-kind a) (token-kind b))
          (string=? (token-lexeme a) (token-lexeme b))))
    ((and (syntax-node? a) (syntax-node? b))
     (and (eq? (syntax-node-kind a) (syntax-node-kind b))
          (let lp ((xs (syntax-node-children a)) (ys (syntax-node-children b)))
            (cond
              ((and (null? xs) (null? ys)) #t)
              ((or (null? xs) (null? ys)) #f)
              ((cst-structural-equal? (car xs) (car ys)) (lp (cdr xs) (cdr ys)))
              (else #f)))))
    ((and (syntax-field? a) (syntax-field? b))
     (and (eq? (syntax-field-name a) (syntax-field-name b))
          (let lp ((xs (syntax-field-children a)) (ys (syntax-field-children b)))
            (cond
              ((and (null? xs) (null? ys)) #t)
              ((or (null? xs) (null? ys)) #f)
              ((cst-structural-equal? (car xs) (car ys)) (lp (cdr xs) (cdr ys)))
              (else #f)))))
    (else #f)))

;;; Streaming zero-intermediate-list lossless source reconstruction from an
;;; accepted `ParseArtifact v1` (avoids consing reverse-chunk lists).
(def (parse-artifact->source-fast artifact)
  (unless (parse-artifact-success? artifact)
    (error "Cannot reconstruct source from rejected ParseArtifact"
           (parse-artifact-ref artifact 'diagnostics)))
  (let ((out (open-output-string)))
    (for-each
      (lambda (ev)
        (when (eq? (event-kind ev) 'token)
          (write-string (token-event-lexeme ev) out)))
      (parse-artifact-events artifact))
    (get-output-string out)))

;;; =========================================================================
;;; 2. Memoized O(1) Table Builders (Evaluated Once per POO Prototype)
;;; =========================================================================

(def (%list->eq-table xs)
  (let ((ht (make-hash-table-eq)))
    (for-each (lambda (x) (hash-put! ht x #t)) xs)
    ht))

(def (%list->str-table xs)
  (let ((ht (make-hash-table)))
    (for-each (lambda (x) (hash-put! ht x #t)) xs)
    ht))

(def (%build-indent-cache width)
  (let ((v (make-vector 32 "")))
    (let lp ((d 0))
      (when (fx< d 32)
        (vector-set! v d (make-string (fx* d width) #\space))
        (lp (fx+ d 1))))
    v))

(def (%build-hazard-pair-table hazards)
  (let ((pair-tbl (make-hash-table-eq)))
    (for-each
      (lambda (s)
        (when (fx= (string-length s) 2)
          (let ((c0 (char->integer (string-ref s 0)))
                (c1 (char->integer (string-ref s 1))))
            (when (and (fx< c0 256) (fx< c1 256))
              (hash-put! pair-tbl (fx+ (fxarithmetic-shift-left c0 8) c1) #t)))))
      hazards)
    pair-tbl))

(def (%build-hazard-long-table hazards)
  (let ((str-tbl (make-hash-table))
        (any? #f))
    (for-each
      (lambda (s)
        (unless (and (fx= (string-length s) 2)
                     (fx< (char->integer (string-ref s 0)) 256)
                     (fx< (char->integer (string-ref s 1)) 256))
          (set! any? #t)
          (hash-put! str-tbl s #t)))
      hazards)
    (if any? str-tbl #f)))

;;; =========================================================================
;;; 3. Native Self-Bound POO `UnparserPolicy.` Prototype Hierarchy
;;; =========================================================================

(.def (UnparserPolicy. self [])
  policy-id: 'compact
  indent-width: 0
  word-kinds: '(identifier number integer keyword)
  punct-kind: 'punctuation
  spaced-ops: '()
  punct-hazards: '("++" "--" "==" "!=" "<=" ">=" "&&" "||" "<<" ">>")
  kw-space-after: '("return")
  skip-extras: '(whitespace)
  block-nodes: '()
  line-nodes: '()
  unary-nodes: '(UnaryExpr)

  ;; Lazy memoized O(1) lookup tables (automatically follow `@` / `=>` overrides!)
  .indent-cache:       (%build-indent-cache indent-width)
  .word-kinds-tbl:     (%list->eq-table word-kinds)
  .spaced-ops-tbl:     (%list->str-table spaced-ops)
  .hazard-pair-tbl:    (%build-hazard-pair-table punct-hazards)
  .hazard-str-tbl:     (%build-hazard-long-table punct-hazards)
  .kw-space-after-tbl: (%list->str-table kw-space-after)
  .skip-extras-tbl:    (%list->eq-table skip-extras)
  .block-node-tbl:     (%list->eq-table block-nodes)
  .line-node-tbl:      (%list->eq-table line-nodes)
  .unary-node-tbl:     (%list->eq-table unary-nodes)

  ;; Open-recursive prototype methods
  .indent-str: (lambda (depth)
                 (let ((cache (.@ self .indent-cache)))
                   (if (and (fx>= depth 0) (fx< depth 32))
                     (vector-ref cache depth)
                     (make-string (fx* (fxmax 0 depth) (.@ self indent-width)) #\space))))
  .from-artifact: (lambda (artifact)
                    (cst-strip-extras (parse-artifact->cst artifact)
                                      (.@ self .skip-extras-tbl)))
  .unparse: (lambda (node)
              (cst->string node self))
  .unparse-artifact: (lambda (artifact)
                       (cst->string (.call self .from-artifact artifact) self))
  .roundtrip-check: (lambda (parse-fn source-or-cst)
                      (verify-cst-roundtrip! parse-fn source-or-cst self)))

(.def (CompactUnparserPolicy. @ UnparserPolicy.)
  policy-id: 'compact)

(.def (CStyleUnparserPolicy. @ UnparserPolicy.)
  policy-id: 'c-style
  indent-width: 4
  word-kinds: '(identifier number keyword)
  punct-kind: 'punctuation
  spaced-ops: '("=" "+=" "-=" "*=" "/=" "&=" "|=" "<<=" ">>="
                "==" "!=" "<=" ">=" "&&" "||" "?" ":"
                "+" "-" "*" "/" "%" "&" "|" "^" "<<" ">>")
  punct-hazards: '("++" "--" "<<" ">>" "==" "!=" "<=" ">=" "&&" "||"
                   "+=" "-=" "*=" "/=" "&=" "|=" "->" "::" "/*" "//")
  kw-space-after: '("return" "if" "while" "for" "else" "case" "sizeof"
                    "typedef" "struct" "static" "inline" "const" "volatile"
                    "using" "namespace" "kernel" "device" "constant" "threadgroup")
  skip-extras: '(whitespace line-cmt block-cmt)
  block-nodes: '(BlockStmt)
  line-nodes: '(Directive Comment BlankLine UsingDecl StructDecl TypedefStructDecl
                StaticAssertDecl SharedDecl ConstStaticArrayDecl VarDecl
                IfStmt ForStmt WhileStmt ReturnStmt ContinueStmt BreakStmt ExprStmt
                InlineFnDecl KernelDecl)
  unary-nodes: '(UnaryExpr))

;;; =========================================================================
;;; 4. O(1) Token-Boundary Spacing & Streaming CST Emitters
;;; =========================================================================

(def (%punct-hazard-fast? pair-tbl str-tbl pl cl)
  (let ((n0 (string-length pl))
        (n1 (string-length cl)))
    (if (and (fx= n0 1) (fx= n1 1))
      (let ((c0 (char->integer (string-ref pl 0)))
            (c1 (char->integer (string-ref cl 0))))
        (and (fx< c0 256) (fx< c1 256)
             (hash-get pair-tbl (fx+ (fxarithmetic-shift-left c0 8) c1))
             #t))
      (and str-tbl (hash-get str-tbl (string-append pl cl)) #t))))

(def (%need-space? word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl prev prev-unary? cur unary?)
  (if (not prev)
    #f
    (let* ((pk (token-kind prev)) (pl (token-lexeme prev))
           (ck (token-kind cur))  (cl (token-lexeme cur))
           (p-word?  (and (hash-get word-tbl pk) #t))
           (c-word?  (and (hash-get word-tbl ck) #t))
           (p-punct? (eq? pk pkind))
           (c-punct? (eq? ck pkind)))
      (cond
        ((and p-word? c-word?) #t)
        ((and p-word? c-punct? (hash-get kw-tbl pl)
              (let ((c0 (and (fx> (string-length cl) 0) (string-ref cl 0))))
                (and c0 (not (or (char=? c0 #\;) (char=? c0 #\,) (char=? c0 #\)) (char=? c0 #\]))))))
         #t)
        ((and p-punct? (or (string=? pl ",") (string=? pl ";"))) #t)
        ((and p-punct? (string=? pl "}") c-word?) #t)
        ((and p-punct? c-punct? (%punct-hazard-fast? pair-tbl str-tbl pl cl)) #t)
        ((and (not prev-unary?) p-punct? (hash-get sp-tbl pl)) #t)
        ((and (not unary?) c-punct? (hash-get sp-tbl cl)) #t)
        (else #f)))))

(def (%emit-inline-hoisted word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl unary-tbl items out)
  (let ((prev #f)
        (prev-unary? #f))
    (def (tok! t (unary? #f))
      (when (%need-space? word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl prev prev-unary? t unary?)
        (write-char #\space out))
      (write-string (token-lexeme t) out)
      (set! prev t)
      (set! prev-unary? unary?))
    (def (walk x)
      (cond
        ((token? x) (tok! x #f))
        ((syntax-field? x) (for-each walk (syntax-field-children x)))
        ((syntax-node? x)
         (if (hash-get unary-tbl (syntax-node-kind x))
           (for-each
             (lambda (ch)
               (if (and (syntax-field? ch) (eq? (syntax-field-name ch) 'operator))
                 (for-each (lambda (t) (tok! t #t)) (syntax-field-children ch))
                 (walk ch)))
             (syntax-node-children x))
           (for-each walk (syntax-node-children x))))))
    (for-each walk items)))

(def (emit-cst-inline-items policy items out)
  (%emit-inline-hoisted
    (.@ policy .word-kinds-tbl)
    (.@ policy punct-kind)
    (.@ policy .spaced-ops-tbl)
    (.@ policy .hazard-pair-tbl)
    (.@ policy .hazard-str-tbl)
    (.@ policy .kw-space-after-tbl)
    (.@ policy .unary-node-tbl)
    items out))

(def (%indent-fast indent-cache indent-width depth)
  (if (and (fx>= depth 0) (fx< depth 32))
    (vector-ref indent-cache depth)
    (make-string (fx* (fxmax 0 depth) indent-width) #\space)))

;;; =========================================================================
;;; 5. `:clan/poo/mop` Multi-Argument CLOS Dispatch + Generation-Checked Cache
;;; =========================================================================

(.defgeneric (unparser-policy-unparse policy node) slot: .unparse)
(.defgeneric (unparser-policy-from-artifact policy artifact) slot: .from-artifact)

(.defgeneric emit-cst-node (policy kind node depth out))
(def emit-cst-node-generic (.generic-object emit-cst-node))

(.defmethod (emit-cst-node (policy (prototype UnparserPolicy.))
                           (kind (eql 'TranslationUnit))
                           node depth out)
  (for-each (lambda (ch) (emit-cst-item policy ch depth out))
            (syntax-node-children node)))

(.defmethod (emit-cst-node (policy (prototype UnparserPolicy.))
                           kind node depth out)
  (cond
    ((hash-get (.@ policy .block-node-tbl) kind)
     (write-string (.call policy .indent-str depth) out)
     (emit-cst-block-node policy node depth out)
     (write-char #\newline out))
    ((hash-get (.@ policy .line-node-tbl) kind)
     (emit-cst-line-node policy node depth out))
    (else
     (emit-cst-inline-items policy (list node) out))))

;; Baseline generation right after the 2 built-in `UnparserPolicy.` methods register.
(def +emit-cst-node-base-gen+
  (clos-generic-generation (clos-generic-binding-current emit-cst-node$clos-generic)))

;; Generation-invalidated O(1) CLOS specialization summary:
;;   - When `gen == +emit-cst-node-base-gen+`: zero user overrides -> pure O(1) fast path!
;;   - When user `.defmethod`s exist: caches `(eql 'Kind)` table + wildcard flag per generation,
;;     so ONLY specialized `(policy, kind)` pairs pay CLOS dispatch while all other nodes stay O(1)!
(def *clos-cache-gen* -1)
(def *clos-cache-wildcard?* #f)
(def *clos-cache-eql-kinds* #f)

(def (%refresh-clos-dispatch-cache!)
  (let* ((gf  (clos-generic-binding-current emit-cst-node$clos-generic))
         (gen (clos-generic-generation gf)))
    (unless (fx= gen *clos-cache-gen*)
      (if (fx= gen +emit-cst-node-base-gen+)
        (begin
          (set! *clos-cache-wildcard?* #f)
          (set! *clos-cache-eql-kinds* #f)
          (set! *clos-cache-gen* gen))
        (let ((eql-tbl (make-hash-table-eq))
              (wild? #f))
          (for-each
            (lambda (m)
              (let* ((specs (clos-method-specializers m))
                     (p-sp  (car specs))
                     (k-sp  (cadr specs))
                     (p-base? (and (eq? (clos-specializer-kind p-sp) 'prototype)
                                   (eq? (clos-specializer-object p-sp) UnparserPolicy.)))
                     (k-kind (clos-specializer-kind k-sp)))
                (cond
                  ;; Skip our two built-in default methods
                  ((and p-base?
                        (or (eq? k-kind 'any)
                            (and (eq? k-kind 'eql)
                                 (eq? (clos-specializer-object k-sp) 'TranslationUnit))))
                   (void))
                  ((eq? k-kind 'eql)
                   (hash-put! eql-tbl (clos-specializer-object k-sp) #t))
                  (else
                   (set! wild? #t)))))
            (clos-generic-methods gf))
          (set! *clos-cache-wildcard?* wild?)
          (set! *clos-cache-eql-kinds* eql-tbl)
          (set! *clos-cache-gen* gen))))))

(def (%clos-specialized-kind? kind)
  (or *clos-cache-wildcard?*
      (and *clos-cache-eql-kinds* (hash-get *clos-cache-eql-kinds* kind) #t)))

(def (emit-cst-block-node policy nd depth out)
  (let ((inner (fx+ depth 1)))
    (write-string "{\n" out)
    (for-each
      (lambda (ch)
        (unless (and (token? ch)
                     (let ((lx (token-lexeme ch)))
                       (or (string=? lx "{") (string=? lx "}"))))
          (emit-cst-item policy ch inner out)))
      (syntax-node-children nd))
    (write-string (.call policy .indent-str depth) out)
    (write-string "}" out)))

(def (emit-cst-line-node policy nd depth out)
  (let ((k (syntax-node-kind nd))
        (block-tbl (.@ policy .block-node-tbl)))
    (cond
      ((eq? k 'BlankLine)
       (write-char #\newline out))
      ((or (eq? k 'Directive) (eq? k 'Comment))
       (write-string (.call policy .indent-str depth) out)
       (emit-cst-inline-items policy (syntax-node-children nd) out)
       (write-char #\newline out))
      (else
       (write-string (.call policy .indent-str depth) out)
       (let ((buf '()))
         (def (flush-inline! trailing-space?)
           (when (pair? buf)
             (emit-cst-inline-items policy (reverse buf) out)
             (set! buf '())
             (when trailing-space? (write-char #\space out))))
         (def (visit ch)
           (cond
             ((and (syntax-node? ch) (hash-get block-tbl (syntax-node-kind ch)))
              (flush-inline! #t)
              (emit-cst-block-node policy ch depth out))
             ((and (syntax-field? ch)
                   (pair? (syntax-field-children ch))
                   (null? (cdr (syntax-field-children ch)))
                   (syntax-node? (car (syntax-field-children ch)))
                   (hash-get block-tbl (syntax-node-kind (car (syntax-field-children ch)))))
              (flush-inline! #t)
              (emit-cst-block-node policy (car (syntax-field-children ch)) depth out))
             (else
              (set! buf (cons ch buf)))))
         (for-each visit (syntax-node-children nd))
         (flush-inline! #f))
       (write-char #\newline out)))))

(def (emit-cst-item policy item depth out)
  (%refresh-clos-dispatch-cache!)
  ;; Hoist all memoized POO tables ONCE for the entire tree traversal (ZERO per-node POO lookup!)
  (let ((indent-cache (.@ policy .indent-cache))
        (indent-width (.@ policy indent-width))
        (word-tbl     (.@ policy .word-kinds-tbl))
        (pkind        (.@ policy punct-kind))
        (sp-tbl       (.@ policy .spaced-ops-tbl))
        (pair-tbl     (.@ policy .hazard-pair-tbl))
        (str-tbl      (.@ policy .hazard-str-tbl))
        (kw-tbl       (.@ policy .kw-space-after-tbl))
        (block-tbl    (.@ policy .block-node-tbl))
        (line-tbl     (.@ policy .line-node-tbl))
        (unary-tbl    (.@ policy .unary-node-tbl)))
    (def (emit-block! nd d)
      (let ((inner (fx+ d 1)))
        (write-string "{\n" out)
        (for-each
          (lambda (ch)
            (unless (and (token? ch)
                         (let ((lx (token-lexeme ch)))
                           (or (string=? lx "{") (string=? lx "}"))))
              (emit! ch inner)))
          (syntax-node-children nd))
        (write-string (%indent-fast indent-cache indent-width d) out)
        (write-string "}" out)))
    (def (emit-line! nd d)
      (let ((k (syntax-node-kind nd)))
        (cond
          ((eq? k 'BlankLine)
           (write-char #\newline out))
          ((or (eq? k 'Directive) (eq? k 'Comment))
           (write-string (%indent-fast indent-cache indent-width d) out)
           (%emit-inline-hoisted word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl unary-tbl
                                 (syntax-node-children nd) out)
           (write-char #\newline out))
          (else
           (write-string (%indent-fast indent-cache indent-width d) out)
           (let ((buf '()))
             (def (flush-inline! trailing-space?)
               (when (pair? buf)
                 (%emit-inline-hoisted word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl unary-tbl
                                       (reverse buf) out)
                 (set! buf '())
                 (when trailing-space? (write-char #\space out))))
             (def (visit ch)
               (cond
                 ((and (syntax-node? ch) (hash-get block-tbl (syntax-node-kind ch)))
                  (flush-inline! #t)
                  (emit-block! ch d))
                 ((and (syntax-field? ch)
                       (pair? (syntax-field-children ch))
                       (null? (cdr (syntax-field-children ch)))
                       (syntax-node? (car (syntax-field-children ch)))
                       (hash-get block-tbl (syntax-node-kind (car (syntax-field-children ch)))))
                  (flush-inline! #t)
                  (emit-block! (car (syntax-field-children ch)) d))
                 (else
                  (set! buf (cons ch buf)))))
             (for-each visit (syntax-node-children nd))
             (flush-inline! #f))
           (write-char #\newline out)))))
    (def (emit! x d)
      (cond
        ((syntax-node? x)
         (let ((k (syntax-node-kind x)))
           (cond
             ((%clos-specialized-kind? k)
              (emit-cst-node policy k x d out))
             ((eq? k 'TranslationUnit)
              (for-each (lambda (ch) (emit! ch d)) (syntax-node-children x)))
             ((hash-get block-tbl k)
              (write-string (%indent-fast indent-cache indent-width d) out)
              (emit-block! x d)
              (write-char #\newline out))
             ((hash-get line-tbl k)
              (emit-line! x d))
             (else
              (%emit-inline-hoisted word-tbl pkind sp-tbl pair-tbl str-tbl kw-tbl unary-tbl
                                    (list x) out)))))
        ((syntax-field? x)
         (for-each (lambda (ch) (emit! ch d)) (syntax-field-children x)))
        ((token? x)
         (write-string (token-lexeme x) out))))
    (emit! item depth)))

;;; =========================================================================
;;; 6. Public Unparse & Structural Roundtrip Isomorphism Entry Points
;;; =========================================================================

(def (cst->string item (policy CompactUnparserPolicy.))
  (let ((out (open-output-string)))
    (emit-cst-item policy item 0 out)
    (get-output-string out)))

(def (unparse-artifact artifact (policy CompactUnparserPolicy.))
  (.call policy .unparse-artifact artifact))

(def (verify-cst-roundtrip! parse-fn source-or-cst (policy CompactUnparserPolicy.))
  (let* ((skip-tbl (.@ policy .skip-extras-tbl))
         (cst1 (if (syntax-node? source-or-cst)
                 (cst-strip-extras source-or-cst skip-tbl)
                 (cst-strip-extras (parse-artifact->cst (parse-fn source-or-cst)) skip-tbl)))
         (rendered (cst->string cst1 policy))
         (art2     (parse-fn rendered))
         (cst2     (cst-strip-extras (parse-artifact->cst art2) skip-tbl)))
    (unless (cst-structural-equal? cst1 cst2)
      (error "CST roundtrip mismatch"
             (.@ policy policy-id) rendered cst1 cst2))
    rendered))
