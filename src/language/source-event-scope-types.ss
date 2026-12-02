;;; Rule-instance ownership is a POO declaration, not a runtime registry.
(import (only-in :clan/poo/object .ref .slot? object?)
        (only-in :clan/poo/type define-type Type. element?))
(export SourceEventScope source-event-scope?)
(def (scope-shape? value) => :boolean
  (if (and (object? value) (.slot? value 'kind) (.slot? value 'owner)
           (eq? (.ref value 'kind) 'source-event-scope)
           (symbol? (.ref value 'owner)))
    #t #f))
(define-type (SourceEventScope @ Type.) .element?: scope-shape?)
(def (source-event-scope? value) => :boolean (if (element? SourceEventScope value) #t #f))
