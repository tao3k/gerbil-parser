;;; -*- Gerbil -*-
;;; POO authoring objects for contextual method declarations.

(import (only-in :clan/poo/object .o .ref)
        (only-in :clan/poo/mop .defgeneric)
        (only-in :clan/poo/type element? validate)
        (only-in ./contextual-types
                 +contextual-role-kind+ ContextualRoleContract))
(export ContextualRole.
        make-contextual-role contextual-role? contextual-role-ref
        make-contextual-method contextual-method?
        contextual-method-name contextual-method-mode
        contextual-method-position contextual-method-form
        contextual-method-result
        make-contextual-scan-rule contextual-scan-rule?
        contextual-scan-rule-name contextual-scan-rule-mode
        contextual-scan-rule-form contextual-scan-rule-matcher
        contextual-scan-rule-rank contextual-scan-rule-action)

;;; Method payloads are closed IR identities. =any= is resolved only by the
;;; compiler, after it checks the full axis catalogs.
(defstruct contextual-method (name mode position form result) transparent: #t final: #t)
(defstruct contextual-scan-rule (name mode form matcher rank action)
  transparent: #t final: #t)

(def ContextualRoleContract. (.ref ContextualRoleContract 'proto))

(.defgeneric (contextual-role-ref role field) slot: .section)

(def ContextualRole.
  (.o (:: self ContextualRoleContract.)
      (.section (lambda (field) (.ref self field)))))

(def (unique-method-names? methods) => :boolean
  (if (let loop ((rest methods) (seen '()))
        (or (null? rest)
            (and (not (memq (contextual-method-name (car rest)) seen))
                 (loop (cdr rest)
                       (cons (contextual-method-name (car rest)) seen)))))
    #t #f))

(def (contextual-method-valid? method) => :boolean
  (if (and (contextual-method? method)
           (symbol? (contextual-method-name method))
           (symbol? (contextual-method-mode method))
           (symbol? (contextual-method-position method))
           (symbol? (contextual-method-form method))
           (symbol? (contextual-method-result method)))
    #t #f))

(def (make-contextual-role name-value methods-value)
  (unless (and (symbol? name-value) (list? methods-value)
               (andmap contextual-method-valid? methods-value)
               (unique-method-names? methods-value))
    (error "invalid contextual role" name-value methods-value))
  (validate
   ContextualRoleContract
   (.o (:: @ ContextualRole.)
       kind: +contextual-role-kind+
       name: name-value
       methods: methods-value)))

(def (contextual-role? value) => :boolean
  (if (element? ContextualRoleContract value) #t #f))
