;;; -*- Gerbil -*-
;;; Closed tool fixtures and descriptor/native/build admission test execution.
(import (only-in :std/test check check-exception)
        (only-in :std/misc/process run-process)
        (only-in :std/string/misc string-trim-eol)
        (only-in :std/misc/ports read-all-as-string)
        (only-in :clan/poo/object .ref)
        (only-in ../language/entry parse-language-source)
        (only-in ../language/tlc qualify-language-tlc-model tla-plus-model-receipt->alist)
        (only-in :std/vector/u8vector little u8vector-u32-ref))
(export language-model-test-receipt check-language-abi-entry check-language-portable-rejection)

(def (call-with-tool-test-directory (procedure : :procedure))
  (let* ((template (path-expand "gerbil-parser-model-test.XXXXXX" (getenv "TMPDIR" "/tmp")))
         (directory (string-trim-eol (run-process ["mktemp" "-d" template]))))
    ;; This fixture must establish an actual owned directory before preparing
    ;; tool inputs. The native harness reports the assertion, not a timer.
    (unwind-protect
      (begin (check (file-type directory) => 'directory) (procedure directory))
      (when (file-exists? directory) (delete-file-or-directory directory #t)))))

(def (write-test-file (path : :string) (text : :string))
  (call-with-output-file path (lambda (port) (write-string text port))))

;;; Single quote shell data, including embedded quotes. No fixture text is
;;; evaluated as code; stdout and exit status are the entire tool algebra.
(def (shell-quote-data (text : :string))
  (call-with-output-string
   (lambda (port)
     (write-char #\' port)
     (string-for-each (lambda (ch)
                        (if (char=? ch #\') (write-string "'\\''" port) (write-char ch port))) text)
     (write-char #\' port))))

(def (language-model-test-receipt loader (model : :string) (source : :string) (config : :string) (tool : :pair) (workers : :fixnum))
  (call-with-tool-test-directory
   (lambda (directory)
     (let ((spec (path-expand (string-append model ".tla") directory))
           (cfg (path-expand (string-append model ".cfg") directory))
           (executable (path-expand "tool-fixture" directory)))
       (write-test-file spec source)
       (check (call-with-input-file spec read-all-as-string) => source)
       (write-test-file cfg config)
       (check (call-with-input-file cfg read-all-as-string) => config)
       (unless (eq? (car tool) 'unresolved)
         (write-test-file executable
                          (string-append "#!/bin/sh\nprintf '%s' " (shell-quote-data (cadr tool))
                                         "\nexit " (number->string (caddr tool)) "\n"))
         (run-process ["chmod" "+x" executable])
         (check (file-exists? executable) => #t))
       (tla-plus-model-receipt->alist
        (qualify-language-tlc-model (.ref loader 'descriptor) spec cfg
          tlc: (if (eq? (car tool) 'unresolved) "this-tool-must-not-be-resolved" executable)
          workers: workers))))))

(def (test-product-export (module : :string) (name : :string))
  ;; This is a runtime capability, including in a compiled executable. Ask the
  ;; native loader to initialize it, then read its published runtime binding. No import
  ;; form is handed to the host evaluator and no GXI global hooks are needed.
  (load-module module)
  (let (value (eval (string->symbol (string-append module "#" name))))
    (unless (procedure? value) (error "invalid test product export" module name))
    value))

(def (check-language-abi-entry loader (source : :string) (artifact : :list) (accepted? : :boolean))
  (let ((bind-language-abi
          (test-product-export "gerbil-parser/src/ffi/language-artifact-codec" "bind-language-abi"))
        (abi-parse-binary-payload/bytes
          (test-product-export "gerbil-parser/src/ffi/language-artifact-codec" "abi-parse-binary-payload/bytes")))
    (let* ((descriptor (.ref loader 'descriptor)) (native (bind-language-abi descriptor)))
      (check artifact => (parse-language-source descriptor source))
      (check (u8vector-u32-ref (abi-parse-binary-payload/bytes native (string->utf8 source)) 8 little)
             => (if accepted? 0 1)))))

(def (check-language-portable-rejection (module-path : :string) (message : :string))
  (let (rust-runtime-source
          (test-product-export "gerbil-parser/src/ffi/rust-runtime-aot" "rust-runtime-source"))
    (check-exception (rust-runtime-source module-path)
                     (lambda (exception) (equal? (error-message exception) message)))))
