;;; -*- Gerbil -*-
;;; Descriptor-bound syntax and official TLC model-check qualification.
;;; The engine selects no builtin language; the admitted descriptor owns parsing.

(import (only-in :std/misc/ports read-all-as-string)
        (only-in :std/misc/process run-process)
        (only-in :std/string/misc string-trim-eol)
        (only-in ./entry parse-language-source)
        (only-in ./descriptor language-grammar-contract)
        (only-in ../runtime/artifact
                 parse-artifact-roundtrip
                 parse-artifact-success?
                 parse-artifact-valid?)
        (only-in ../runtime/identity sha256-text))

(export tla-plus-model-receipt +tla-plus-model-qualification-schema+
        qualify-language-tlc-model
        tla-plus-model-receipt?
        tla-plus-model-receipt-admitted
        tla-plus-model-receipt-output
        tla-plus-model-receipt->alist)

(def +tla-plus-model-qualification-schema+
  "gerbil-parser.tla-plus-model-qualification.v1")

(defstruct tla-plus-model-receipt
  (schema syntax-contract model source-digest config-digest
   syntax-accepted roundtrip tool tool-path tool-digest tlc-version workers
   exit-status completed states-generated distinct-states states-left
   graph-depth admitted output-digest output)
  transparent: #t final: #t)

(def (read-text (path : :string))
  (call-with-input-file path read-all-as-string))

(def (decimal-prefix (token : :string))
  (let loop ((offset 0))
    (if (and (< offset (string-length token))
             (char-numeric? (string-ref token offset)))
      (loop (+ offset 1))
      (and (> offset 0)
           (string->number (substring token 0 offset))))))

(def (line-with-prefix (lines : :list) (prefix : :string))
  (find (lambda (line) (string-prefix? prefix line)) lines))

(def (final-states-line (lines : :list))
  ;; TLC emits intermediate Progress(...) lines with the same summary phrase.
  ;; Only the final, number-prefixed line describes the completed state space.
  (find (lambda (line)
          (and (decimal-prefix line)
               (string-contains line " states generated, ")))
        (reverse lines)))

(def (parse-tlc-output (output : :string))
  (let* ((lines (string-split output #\newline))
         (version-prefix "TLC2 Version ")
         (version-line (line-with-prefix lines version-prefix))
         (states-line (final-states-line lines))
         (depth-line
          (line-with-prefix lines
                            "The depth of the complete state graph search is "))
         (states (and states-line (string-split states-line #\space)))
         (depth (and depth-line (string-split depth-line #\space))))
    (list
     (cons 'completed
           (and (member "Model checking completed. No error has been found."
                        lines)
                #t))
     (cons 'tlc-version
           (and version-line
                (substring version-line
                           (string-length version-prefix)
                           (string-length version-line))))
     (cons 'states-generated
           (and states (>= (length states) 8)
                (decimal-prefix (list-ref states 0))))
     (cons 'distinct-states
           (and states (>= (length states) 8)
                (decimal-prefix (list-ref states 3))))
     (cons 'states-left
           (and states (>= (length states) 8)
                (decimal-prefix (list-ref states 7))))
     (cons 'graph-depth
           (and depth (decimal-prefix (last depth)))))))

(def (summary-ref (summary : :list) (key : :symbol))
  (let (entry (assq key summary))
    (and entry (cdr entry))))

(def (natural-number? value) => :boolean
  (if (and (exact-integer? value) (>= value 0)) #t #f))

(def (run-command (command : :list) (directory : :string))
  (let (status #f)
    (let (output
          (run-process command
                       directory: directory
                       stderr-redirection: #t
                       check-status:
                       (lambda (exit-status _settings)
                         (set! status exit-status))))
      (values output status))))

(def (call-with-tlc-temporary-directory (procedure : :procedure))
  (let* ((template
          (path-expand "gerbil-parser-tlc.XXXXXX" (getenv "TMPDIR" "/tmp")))
         (directory
          (string-trim-eol (run-process ["mktemp" "-d" template]))))
    (unwind-protect
      (procedure directory)
      (when (file-exists? directory)
        (delete-file-or-directory directory #t)))))

(def (resolve-tool (executable : :string))
  (path-normalize
   (string-trim-eol (run-process ["which" executable]))))

(def (qualification-admitted? (syntax-accepted : :boolean) (roundtrip : :boolean) (exit-status : :fixnum) (summary : :list)) => :boolean
  (if (and syntax-accepted
           roundtrip
           (zero? exit-status)
           (summary-ref summary 'completed)
           (summary-ref summary 'tlc-version)
           (natural-number? (summary-ref summary 'states-generated))
           (natural-number? (summary-ref summary 'distinct-states))
           (equal? (summary-ref summary 'states-left) 0)
           (natural-number? (summary-ref summary 'graph-depth)))
    #t #f))

(def (syntax-rejection-receipt grammar (model : :string) (source : :string) (config-source : :string)
                               (syntax-accepted : :boolean) (roundtrip : :boolean) (tlc : :string) (workers : :fixnum))
  => tla-plus-model-receipt
  (make-tla-plus-model-receipt
   +tla-plus-model-qualification-schema+
   (language-grammar-contract grammar)
   model
   (sha256-text source)
   (sha256-text config-source)
   syntax-accepted
   roundtrip
   tlc
   #f #f #f
   workers
   #f #f #f #f #f #f
   #f
   (sha256-text "")
   ""))

(def (qualify-language-tlc-model grammar spec-path config-path
                                  tlc: (tlc "tlc")
                                  workers: (workers 1))
  (unless (and (exact-integer? workers) (> workers 0))
    (error "TLC workers must be a positive integer" workers))
  (let* ((spec (path-normalize spec-path))
         (config (path-normalize config-path))
         (directory (path-directory spec)))
    (unless (equal? directory (path-directory config))
      (error "TLA+ specification and configuration must share a directory"
             spec config))
    (let* ((source (read-text spec))
           (config-source (read-text config))
           (artifact (parse-language-source grammar source))
           (syntax-accepted
            (and (parse-artifact-success? artifact)
                 (parse-artifact-valid? artifact)))
           (roundtrip
            (and syntax-accepted
                 (equal? source (parse-artifact-roundtrip artifact))))
           (model (path-strip-extension (path-strip-directory spec))))
      (if (not roundtrip)
        (syntax-rejection-receipt
         grammar model source config-source syntax-accepted roundtrip tlc workers)
        (let* ((tool-path (resolve-tool tlc))
               (tool-source (read-text tool-path)))
          (call-with-tlc-temporary-directory
           (lambda (metadir)
             (let-values (((output exit-status)
                           (run-command
                            [tool-path
                             "-config" (path-strip-directory config)
                             "-workers" (number->string workers)
                             "-metadir" metadir
                             model]
                            directory)))
               (let* ((summary (parse-tlc-output output))
                      (admitted
                       (qualification-admitted?
                        syntax-accepted roundtrip exit-status summary)))
                 (make-tla-plus-model-receipt
                  +tla-plus-model-qualification-schema+
                  (language-grammar-contract grammar)
                  model
                  (sha256-text source)
                  (sha256-text config-source)
                  syntax-accepted
                  roundtrip
                  tlc
                  tool-path
                  (sha256-text tool-source)
                  (summary-ref summary 'tlc-version)
                  workers
                  exit-status
                  (summary-ref summary 'completed)
                  (summary-ref summary 'states-generated)
                  (summary-ref summary 'distinct-states)
                  (summary-ref summary 'states-left)
                  (summary-ref summary 'graph-depth)
                  admitted
                  (sha256-text output)
                  output))))))))))

(def (tla-plus-model-receipt->alist (receipt : tla-plus-model-receipt))
  (list
   (cons 'schema (tla-plus-model-receipt-schema receipt))
   (cons 'syntax-contract
         (tla-plus-model-receipt-syntax-contract receipt))
   (cons 'model (tla-plus-model-receipt-model receipt))
   (cons 'source-digest (tla-plus-model-receipt-source-digest receipt))
   (cons 'config-digest (tla-plus-model-receipt-config-digest receipt))
   (cons 'syntax-accepted
         (tla-plus-model-receipt-syntax-accepted receipt))
   (cons 'roundtrip (tla-plus-model-receipt-roundtrip receipt))
   (cons 'tool (tla-plus-model-receipt-tool receipt))
   (cons 'tool-path (tla-plus-model-receipt-tool-path receipt))
   (cons 'tool-digest (tla-plus-model-receipt-tool-digest receipt))
   (cons 'tlc-version (tla-plus-model-receipt-tlc-version receipt))
   (cons 'workers (tla-plus-model-receipt-workers receipt))
   (cons 'exit-status (tla-plus-model-receipt-exit-status receipt))
   (cons 'completed (tla-plus-model-receipt-completed receipt))
   (cons 'states-generated
         (tla-plus-model-receipt-states-generated receipt))
   (cons 'distinct-states
         (tla-plus-model-receipt-distinct-states receipt))
   (cons 'states-left (tla-plus-model-receipt-states-left receipt))
   (cons 'graph-depth (tla-plus-model-receipt-graph-depth receipt))
   (cons 'admitted (tla-plus-model-receipt-admitted receipt))
   (cons 'output-digest
         (tla-plus-model-receipt-output-digest receipt))))

;;; Public language entries declare the descriptor; process handling stays here.
(defrules deflanguage-model-entry (grammar)
 ((_ binding (grammar descriptor))
  (def (binding spec config tlc: (tlc "tlc") workers: (workers 1))
   (qualify-language-tlc-model descriptor spec config tlc: tlc workers: workers))))
(export deflanguage-model-entry)
