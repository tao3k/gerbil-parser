;;; -*- Gerbil -*-
;;; SPDX-FileCopyrightText: 2026 tao3k team and Contributors
;;; SPDX-License-Identifier: Apache-2.0 AND LGPL-2.1-or-later
;;;
;;; Strictly Typed Gerbil-POO Contracts for `LanguageSupport.unparse`
;;; (ZERO `Any` types; follows `ObjectContract.` `extra-fields: 'delegate` +
;;; non-empty `constraints:` policy).

(import (only-in :clan/poo/object .cc .o .@ object?)
        (only-in :clan/poo/type define-type Type. Function. Record Symbol String List Object element?)
        (only-in :clan/poo/number Integer)
        :clan/poo/types/object-contract
        (only-in ../../src/runtime/cst syntax-node?))

(export CstNodeType
        UnparserPolicyBoundsConstraint
        UnparserPolicyContract
        UnparserPolicyType
        UnparseScopeContract)

(define-type (CstNodeType @ Type.)
  .element?: syntax-node?)

(define-type (UnparserPolicyBoundsConstraint @ Type.)
  .element?: (lambda (v)
               (and (object? v)
                    (let ((w (.@ v indent-width)))
                      (and (integer? w) (>= w 0) (<= w 16)))
                    (pair? (.@ v word-kinds))
                    (andmap string? (.@ v spaced-ops))
                    (andmap string? (.@ v punct-hazards))
                    (andmap string? (.@ v kw-space-after))
                    (andmap symbol? (.@ v skip-extras))
                    (andmap symbol? (.@ v block-nodes))
                    (andmap symbol? (.@ v line-nodes))
                    (andmap symbol? (.@ v unary-nodes)))))

(def UnparserPolicyContract
  (.cc ObjectContract.
       identity: 'gerbil-parser.unparser-policy
       extra-fields: 'delegate
       constraints: (list UnparserPolicyBoundsConstraint)
       responsibilities:
       (.o policy-id: Symbol
           indent-width: Integer
           word-kinds: (List Symbol)
           punct-kind: Symbol
           spaced-ops: (List String)
           punct-hazards: (List String)
           kw-space-after: (List String)
           skip-extras: (List Symbol)
           block-nodes: (List Symbol)
           line-nodes: (List Symbol)
           unary-nodes: (List Symbol))))

(define-type (UnparserPolicyType @ Type.)
  .element?: (lambda (x) (element? UnparserPolicyContract x)))

(define-type UnparseScopeContract
  (.cc (Record UnparserPolicy.: [UnparserPolicyType]
               CompactUnparserPolicy.: [UnparserPolicyType]
               CStyleUnparserPolicy.: [UnparserPolicyType]
               UnparserPolicyClass: [Object]
               unparser-policy-unparse:
                 [(.cc Function. inputs: [UnparserPolicyType CstNodeType] outputs: [String])]
               emit-cst-node:
                 [(.cc Function. inputs: [UnparserPolicyType Symbol CstNodeType Integer Object] outputs: [Object])])
       identity: 'gerbil-parser.language-support/unparse
       sealed: #t))
