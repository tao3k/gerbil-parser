;;; -*- Gerbil -*-
;;; SPDX-FileCopyrightText: 2026 tao3k team and Contributors
;;; SPDX-License-Identifier: Apache-2.0 AND LGPL-2.1-or-later
;;;
;;; Contract-Admitted POO/MOP Unparser Policy Surface
;;; (`language-support/unparse/objects.ss`):
;;;   Re-exports the canonical POO `UnparserPolicy.` hierarchy and CLOS
;;;   `emit-cst-node` generic from `src/runtime/unparse.ss`, adding
;;;   construction-time `.new/checked` contract enforcement (`UnparserPolicyClass`)
;;;   and the sealed Yuanxu `Unparse.` scope export.

(import (only-in :clan/poo/object .def .cc .get)
        (only-in :clan/poo/type Type. element?)
        (only-in :clan/poo/types/object-contract diagnose)
        (prefix-in
          (only-in ../../src/runtime/unparse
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
          rt.)
        "./types.ss")

(export UnparserPolicy.
        CompactUnparserPolicy.
        CStyleUnparserPolicy.
        UnparserPolicyClass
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
        verify-cst-roundtrip!
        Unparse.)

(def UnparserPolicy. rt.UnparserPolicy.)
(def CompactUnparserPolicy. rt.CompactUnparserPolicy.)
(def CStyleUnparserPolicy. rt.CStyleUnparserPolicy.)
(def unparser-policy-unparse rt.unparser-policy-unparse)
(def unparser-policy-from-artifact rt.unparser-policy-from-artifact)
(def emit-cst-node rt.emit-cst-node)
(def emit-cst-node$clos-generic rt.emit-cst-node$clos-generic)
(def emit-cst-node-generic rt.emit-cst-node-generic)
(def emit-cst-inline-items rt.emit-cst-inline-items)
(def emit-cst-block-node rt.emit-cst-block-node)
(def emit-cst-line-node rt.emit-cst-line-node)
(def emit-cst-item rt.emit-cst-item)
(def cst->string rt.cst->string)
(def unparse-artifact rt.unparse-artifact)
(def verify-cst-roundtrip! rt.verify-cst-roundtrip!)

(def UnparserPolicyClass
  (.cc Type.
       sexp: 'UnparserPolicyClass
       proto: rt.UnparserPolicy.
       .element?: (lambda (x) (element? UnparserPolicyContract x))
       .validate: (lambda (x)
                    (if (element? UnparserPolicyContract x)
                      x
                      (error "UnparserPolicyContract violation"
                             (diagnose UnparserPolicyContract x))))))

(def _policy-class UnparserPolicyClass)

(.def (Unparse. @ (.get UnparseScopeContract proto))
  UnparserPolicy.: rt.UnparserPolicy.
  CompactUnparserPolicy.: rt.CompactUnparserPolicy.
  CStyleUnparserPolicy.: rt.CStyleUnparserPolicy.
  UnparserPolicyClass: _policy-class
  unparser-policy-unparse: rt.unparser-policy-unparse
  emit-cst-node: rt.emit-cst-node)
