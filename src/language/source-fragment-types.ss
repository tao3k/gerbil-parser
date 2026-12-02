;;; -*- Gerbil -*-
;;; POO admission for source-bounded event fragments.

(import (only-in :clan/poo/object .ref .slot? object?)
        (only-in :clan/poo/type define-type Type. element?))
(export SourceDelimitedFragment source-delimited-fragment?
        SourceFirstSplit source-first-split?
        SourceReferenceScan source-reference-scan? SourceReferenceMarkers
        +source-delimited-fragment-kind+ +source-first-split-kind+
        +source-reference-scan-kind+)

(def +source-delimited-fragment-kind+ 'gerbil-parser-source-delimited-fragment)
(def +source-first-split-kind+ 'gerbil-parser-source-first-split)
(def +source-reference-scan-kind+ 'gerbil-parser-source-reference-scan)

(def (source-ascii? value) => :boolean
  (if (and (string? value)
           (> (string-length value) 0)
           (every (lambda (char)
                    (and (<= 1 (char->integer char))
                         (< (char->integer char) 128)))
                  (string->list value)))
    #t #f))

(def (source-delimiter? value) => :boolean
  (if (and (source-ascii? value)
           (<= (string-length value) 2))
    #t #f))

(def (source-delimited-fragment-shape? value) => :boolean
  (if (and (object? value)
           (.slot? value 'kind)
           (.slot? value 'delimiter)
           (.slot? value 'separator-token)
           (.slot? value 'item-helper)
           (.slot? value 'trivia-token)
           (eq? (.ref value 'kind) +source-delimited-fragment-kind+)
           (source-delimiter? (.ref value 'delimiter))
           (symbol? (.ref value 'separator-token))
           (symbol? (.ref value 'item-helper))
           (symbol? (.ref value 'trivia-token)))
    #t #f))

(define-type (SourceDelimitedFragment @ Type.)
  .element?: source-delimited-fragment-shape?)

(def (source-delimited-fragment? value) => :boolean
  (if (element? SourceDelimitedFragment value) #t #f))

(def (source-first-split-shape? value) => :boolean
  (if (and (object? value)
           (.slot? value 'kind)
           (.slot? value 'delimiter)
           (.slot? value 'separator-token)
           (.slot? value 'before-helper)
           (.slot? value 'after-helper)
           (eq? (.ref value 'kind) +source-first-split-kind+)
           (source-delimiter? (.ref value 'delimiter))
           (= (string-length (.ref value 'delimiter)) 1)
           (symbol? (.ref value 'separator-token))
           (symbol? (.ref value 'before-helper))
           (symbol? (.ref value 'after-helper)))
    #t #f))

(define-type (SourceFirstSplit @ Type.)
  .element?: source-first-split-shape?)

(def (source-first-split? value) => :boolean
  (if (element? SourceFirstSplit value) #t #f))

(def (source-reference-markers? markers) => :boolean
  (if (and (pair? markers)
           (list? markers)
           (every (lambda (entry)
                    (and (pair? entry)
                         (char? (car entry))
                         (< (char->integer (car entry)) 128)
                         (symbol? (cdr entry))))
                  markers))
    #t #f))

(define-type (SourceReferenceMarkers @ Type.) .element?: source-reference-markers?)

(def (source-reference-scan-shape? value) => :boolean
  (if (and (object? value)
           (.slot? value 'kind)
           (.slot? value 'markers)
           (.slot? value 'continuation)
           (.slot? value 'call-prefix)
           (.slot? value 'call-token)
           (.slot? value 'reference-node)
           (.slot? value 'text-token)
           (eq? (.ref value 'kind) +source-reference-scan-kind+)
           (source-reference-markers? (.ref value 'markers))
           (source-ascii? (.ref value 'continuation))
           (source-ascii? (.ref value 'call-prefix))
           (char=? (string-ref (.ref value 'call-prefix)
                               (- (string-length (.ref value 'call-prefix)) 1))
                   #\()
           (symbol? (.ref value 'call-token))
           (symbol? (.ref value 'reference-node))
           (symbol? (.ref value 'text-token)))
    #t #f))

(define-type (SourceReferenceScan @ Type.)
  .element?: source-reference-scan-shape?)

(def (source-reference-scan? value) => :boolean
  (if (element? SourceReferenceScan value) #t #f))
