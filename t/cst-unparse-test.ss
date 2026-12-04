;;; -*- Gerbil -*-
;;; SPDX-FileCopyrightText: 2026 tao3k team and Contributors
;;; SPDX-License-Identifier: Apache-2.0 AND LGPL-2.1-or-later
;;;
;;; Reverse-Parsing / POO+MOP CST Unparser & Extensibility Test Suite.

(import :gerbil-parser/language-support/testing
        (only-in :clan/poo/object .def .@ .call)
        (only-in :clan/poo/type element?)
        (only-in :clan/poo/mop .defmethod .new/checked prototype-instance?)
        (only-in :gerbil-parser/execution/unparse
                 cst-node cst-field cst-tok
                 syntax-node-children cst-node-of? cst-token-count
                 parse-artifact->source-fast
                 UnparserPolicy. CompactUnparserPolicy. CStyleUnparserPolicy.
                 emit-cst-node emit-cst-node$clos-generic emit-cst-inline-items
                 unparser-policy-unparse unparser-policy-from-artifact
                 cst->string unparse-artifact verify-cst-roundtrip!)
        (only-in :gerbil-parser/language-support/unparse/types
                 UnparserPolicyContract UnparseScopeContract)
        (only-in :gerbil-parser/language-support/unparse/objects
                 UnparserPolicyClass Unparse.)
        (only-in :gerbil-parser/languages/arithmetic/parser parse-arithmetic))

(def (error-raised? thunk)
  (with-catch (lambda (_e) #t) (lambda () (thunk) #f)))

(def (make-c-return-neg1)
  (cst-node 'ReturnStmt
    (list (cst-tok 'identifier "return")
          (cst-field 'value
            (list (cst-node 'UnaryExpr
                    (list (cst-field 'operator (list (cst-tok 'punctuation "-")))
                          (cst-field 'operand  (list (cst-tok 'number "1")))))))
          (cst-tok 'punctuation ";"))))

(def (make-c-return-cast-shift)
  (cst-node 'ReturnStmt
    (list (cst-tok 'identifier "return")
          (cst-field 'value
            (list (cst-node 'BinaryExpr
                    (list (cst-field 'left
                            (list (cst-node 'BinaryExpr
                                    (list (cst-field 'left
                                            (list (cst-tok 'punctuation "(")
                                                  (cst-tok 'identifier "uint64_t")
                                                  (cst-tok 'punctuation ")")
                                                  (cst-tok 'identifier "N")))
                                          (cst-field 'operator (list (cst-tok 'punctuation "*")))
                                          (cst-field 'right
                                            (list (cst-tok 'punctuation "(")
                                                  (cst-tok 'identifier "uint64_t")
                                                  (cst-tok 'punctuation ")")
                                                  (cst-tok 'identifier "K")))))))
                          (cst-field 'operator (list (cst-tok 'punctuation ">>")))
                          (cst-field 'right (list (cst-tok 'number "1u")))))))
          (cst-tok 'punctuation ";"))))

(def (make-c-punct-hazard-expr)
  (cst-node 'ExprStmt
    (list (cst-tok 'identifier "a")
          (cst-tok 'punctuation "+")
          (cst-node 'UnaryExpr
            (list (cst-field 'operator (list (cst-tok 'punctuation "+")))
                  (cst-field 'operand  (list (cst-tok 'identifier "b")))))
          (cst-tok 'punctuation ";"))))

(def (make-c-nested-if)
  (cst-node 'TranslationUnit
    (list (cst-node 'IfStmt
            (list (cst-tok 'identifier "if")
                  (cst-tok 'punctuation "(")
                  (cst-field 'cond (list (cst-tok 'identifier "ok")))
                  (cst-tok 'punctuation ")")
                  (cst-field 'then-body
                    (list (cst-node 'BlockStmt
                            (list (cst-tok 'punctuation "{")
                                  (make-c-return-neg1)
                                  (cst-tok 'punctuation "}"))))))))))

(.def (CustomTwoSpaceC. @ CStyleUnparserPolicy.)
  policy-id: 'custom-2space-c
  indent-width: 2
  kw-space-after: => (lambda (ks) (cons "constexpr" ks)))

(.def (AnnotatedCUnparser. @ CStyleUnparserPolicy.)
  policy-id: 'annotated-c)

(.defmethod (emit-cst-node (policy (prototype AnnotatedCUnparser.))
                           (kind (eql 'PragmaNote))
                           node depth out)
  (write-string (.call policy .indent-str depth) out)
  (write-string "/* note: " out)
  (emit-cst-inline-items policy (syntax-node-children node) out)
  (write-string " */\n" out))

(deflanguage-parser-tests cst-unparse-tests "POO/MOP CST reverse-parsing and UnparserPolicy"
  (engine)

  (property "ParseArtifact v1 replays to native syntax-node CST and roundtrips isomorphically"
    (bindings
      (src "(1+2)*(3+4)")
      (art (parse-arithmetic src))
      (cst (unparser-policy-from-artifact CompactUnparserPolicy. art))
      (fast-src (parse-artifact->source-fast art))
      (rendered (verify-cst-roundtrip! parse-arithmetic src CompactUnparserPolicy.)))
    (equal (cst-node-of? cst 'SourceFile) #t)
    (equal (cst-token-count cst) 11)
    (equal fast-src src)
    (equal rendered src)
    (equal (unparse-artifact art CompactUnparserPolicy.) src))

  (property "C-style POO unparser separates keyword-to-unary, keyword-to-cast, and punct hazards"
    (bindings
      (neg1  (cst->string (make-c-return-neg1) CStyleUnparserPolicy.))
      (cshr  (cst->string (make-c-return-cast-shift) CStyleUnparserPolicy.))
      (haz   (cst->string (make-c-punct-hazard-expr) CStyleUnparserPolicy.))
      (blk   (cst->string (make-c-nested-if) CStyleUnparserPolicy.))
      (blk2  (unparser-policy-unparse CustomTwoSpaceC. (make-c-nested-if))))
    (equal neg1 "return -1;\n")
    (equal cshr "return (uint64_t)N * (uint64_t)K >> 1u;\n")
    (equal haz  "a + +b;\n")
    (equal blk  "if (ok) {\n    return -1;\n}\n")
    (equal blk2 "if (ok) {\n  return -1;\n}\n"))

  (property "POO/MOP UnparserPolicy supports inheritance, CLOS node specialization, and .new/checked"
    (bindings
      (checked (.new/checked UnparserPolicyClass policy-id: 'custom-8 indent-width: 8))
      (note-nd (cst-node 'PragmaNote (list (cst-tok 'identifier "fast"))))
      (custom-out (cst->string note-nd AnnotatedCUnparser.)))
    (equal (prototype-instance? UnparserPolicy. CStyleUnparserPolicy.) #t)
    (equal (prototype-instance? CStyleUnparserPolicy. CustomTwoSpaceC.) #t)
    (equal (element? UnparserPolicyContract checked) #t)
    (equal (element? UnparseScopeContract Unparse.) #t)
    (equal custom-out "/* note: fast */\n")
    (equal (error-raised? (lambda () (.new/checked UnparserPolicyClass indent-width: -1))) #t)
    (equal (error-raised? (lambda () (.new/checked UnparserPolicyClass indent-width: 32))) #t)
    (equal (error-raised? (lambda () (.new/checked UnparserPolicyClass word-kinds: '()))) #t)))
