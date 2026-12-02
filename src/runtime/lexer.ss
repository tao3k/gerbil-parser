;;; Thin execution boundary over an AOT-generated lexer machine.

(import (only-in ./machine parser-machine? parser-machine-lex call-with-parser-machine-source))
(export lex-source
        lex-source-from
        scan-source-token)

(def (lex-source (machine :~ parser-machine?) (source :- :string))
  (call-with-parser-machine-source machine source
   (lambda () ((parser-machine-lex machine) source))))

(def (lex-source-from (machine :~ parser-machine?) (source :- :string)
                      (character-offset :- :fixnum) (byte-offset :- :fixnum))
  (call-with-parser-machine-source machine source
   (lambda () ((parser-machine-lex machine) source character-offset byte-offset))))

(def (scan-source-token (machine :~ parser-machine?) (source :- :string)
                        (character-offset :- :fixnum) (byte-offset :- :fixnum) mode)
  ((parser-machine-lex machine)
   source character-offset byte-offset mode))
