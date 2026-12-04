;;; Thin command behavior over the pure Scheme library; option parsing lives in
;;; main.ss and parser implementation remains in runtime/parser.ss.

(import (only-in ./compiler/parser-ir parser-ir-canonical)
        (only-in ./runtime/artifact parse-artifact-success?)
        (only-in ../languages/arithmetic/parser
                 arithmetic-parser-ir parse-arithmetic))
(export gparse-build
        gparse-inspect
        gparse-check
        gparse-test)

(def (write-line value) => :void
  (write value)
  (newline)
  (void))

(def (gparse-build) => :fixnum
  (write-line arithmetic-parser-ir)
  0)

(def (gparse-inspect) => :fixnum
  (displayln (parser-ir-canonical arithmetic-parser-ir))
  0)

(def (gparse-check (source : :string)) => :fixnum
  (let (artifact (parse-arithmetic source))
    (write-line artifact)
    (if (parse-artifact-success? artifact) 0 1)))

(def (gparse-test) => :fixnum
  (gparse-check "1 + 2 * value"))
