;;; -*- Gerbil -*-
;;; Source-backed future-line queries for Scheme event folds.
(import :std/ffi
        (only-in ../runtime/source-lines source-line-end)
        (only-in ./funcs.ss ascii-lower-byte
                 compiler-position-index-add!
                 compiler-position-index-freeze!
                 compiler-position-vector-next
                 compiler-u8vector-prefix?))
(export ascii-lower-byte current-future-scan-cache
        fold-future-cache-for fold-future-index-for
        fold-future-named-index fold-future-named-index-result
        fold-future-heading-title? fold-future-heading-spec?
        fold-future-marker-before-boundary? fold-source-slices-equal?)

;; Cache suffix answers for one parse request; dynamic parameters keep nested
;; and concurrent parses independent.
(def current-future-scan-cache (make-parameter #f))

(def (fold-future-marker-line? (bytes : :u8vector) (start : :fixnum) (end : :fixnum)
                               (prefix : :u8vector) indent?)
  => :boolean
  (if (let* ((begin (if indent?
                      (let skip ((cursor start))
                        (if (and (< cursor end)
                                 (memv (u8vector-ref bytes cursor) '(9 32)))
                          (skip (+ cursor 1)) cursor))
                      start))
             (prefix-end (+ begin (u8vector-length prefix))))
        (and (compiler-u8vector-prefix? bytes begin end prefix #t)
             (let tail ((cursor prefix-end))
               (or (= cursor end)
                   (and (memv (u8vector-ref bytes cursor) '(9 10 13 32))
                        (tail (+ cursor 1)))))))
    #t #f))

(def (fold-source-slices-equal? (bytes : :u8vector) (left-from : :fixnum) (left-until : :fixnum)
                                (right-from : :fixnum) (right-until : :fixnum) ascii-ci?)
  => :boolean
  (if (let (size (u8vector-length bytes))
        (and (<= 0 left-from left-until size)
             (<= 0 right-from right-until size)
             (= (- left-until left-from) (- right-until right-from))
             (let loop ((left left-from) (right right-from))
               (or (= left left-until)
                   (and (let ((a (u8vector-ref bytes left))
                              (b (u8vector-ref bytes right)))
                          (= (if ascii-ci? (ascii-lower-byte a) a)
                             (if ascii-ci? (ascii-lower-byte b) b)))
                        (loop (+ left 1) (+ right 1)))))))
    #t #f))

;; One answer is enough for a query used at only one source position. Delay
;; allocating the existing suffix table until a second distinct start occurs.
;; The uncached first scan is the only extra traversal; promotion retains its
;; initial answer, then the original per-position publication bounds apply.
(defstruct future-memo (from answer positions) final: #t)

(def (fold-future-cache-for query)
  (fold-future-index-for query (lambda () (make-future-memo #f #f #f))))

(def (fold-future-memo-hit memo (position : :fixnum))
  (if (future-memo? memo)
    (let (positions (future-memo-positions memo))
      (if positions (hash-get positions position)
        (and (eqv? position (future-memo-from memo)) (future-memo-answer memo))))
    (hash-get memo position)))

;; A single future query does not need a hash table. Promote the request's
;; index only when another query is inserted.
(defstruct future-query-index (entries) final: #t)

(def (future-query-ref cache query)
  (if (future-query-index? cache)
    (let (entries (future-query-index-entries cache))
      (cond
       ((not entries) #f)
       ((pair? entries) (and (equal? query (car entries)) (cdr entries)))
       (else (hash-get entries query))))
    (hash-get cache query)))

(def (future-query-put! cache query value)
  (if (future-query-index? cache)
    (let (entries (future-query-index-entries cache))
      (cond
       ((not entries) (future-query-index-entries-set! cache (cons query value)))
       ((pair? entries)
        (if (equal? query (car entries))
          (set-cdr! entries value)
          (let (table (make-hash-table))
            (hash-put! table (car entries) (cdr entries))
            (hash-put! table query value)
            (future-query-index-entries-set! cache table))))
       (else (hash-put! entries query value))))
    (hash-put! cache query value)))

(def (fold-future-index-for query (build : :procedure))
  (let (request-index
         (or (current-future-scan-cache)
             (let (created (make-future-query-index #f))
               (current-future-scan-cache created)
               created)))
    (or (future-query-ref request-index query)
        (let (index (build))
          (future-query-put! request-index query index)
          index))))

(def (fold-normalize-marker (bytes : :u8vector) (from : :fixnum) (until : :fixnum) indent? ascii-ci?)
  (let* ((start (if indent?
                  (let skip ((cursor from))
                    (if (and (< cursor until)
                             (memv (u8vector-ref bytes cursor) '(9 32)))
                      (skip (+ cursor 1)) cursor))
                  from))
         (end (let trim ((cursor until))
                (if (and (> cursor start)
                         (memv (u8vector-ref bytes (- cursor 1))
                               '(9 10 13 32)))
                  (trim (- cursor 1)) cursor)))
         (key (subu8vector bytes start end)))
    (when ascii-ci?
      (let loop ((index 0))
        (when (< index (u8vector-length key))
          (u8vector-set! key index
                         (ascii-lower-byte (u8vector-ref key index)))
          (loop (+ index 1)))))
    key))

(def (fold-named-marker-key (bytes : :u8vector) from until (prefix : :string) (suffix : :string) ascii-ci?)
  (and (exact-integer? from) (exact-integer? until)
       (<= 0 from) (< from until) (<= until (u8vector-length bytes))
       (let (key
             (u8vector-append (string->utf8 prefix)
                              (subu8vector bytes from until)
                              (string->utf8 suffix)))
         (fold-normalize-marker key 0 (u8vector-length key) #f ascii-ci?))))

;; The map keys are complete normalized marker lines. This preserves the
;; existing prefix/name/suffix and whitespace rules while indexing candidate
;; names in one source scan, including documents with a different name per opener.
(def (fold-future-named-index (bytes : :u8vector) (target-prefix : :string) parent-prefix
                              stop heading-marker heading-separator
                              indent? stop-at-heading? ascii-ci?
                              parent? stop-ascii-ci?)
  => :vector
  (let ((targets (make-hash-table))
        (parents (if (and parent? (not (eq? ascii-ci? stop-ascii-ci?)))
                   (make-hash-table)
                   #f))
        (target-keys '())
        (parent-keys '())
        (fixed-stops '())
        (headings '())
        (target-prefix-bytes (string->utf8 target-prefix))
        (stop-bytes (and stop (string->utf8 stop)))
        (parent-prefix-bytes (and parent? (string->utf8 parent-prefix))))
    (let scan ((cursor 0))
      (when (< cursor (u8vector-length bytes))
        (let* ((end (source-line-end bytes cursor))
               (begin (if indent?
                        (let skip ((at cursor))
                          (if (and (< at end)
                                   (memv (u8vector-ref bytes at) '(9 32)))
                            (skip (+ at 1)) at))
                        cursor))
               (target-candidate?
                (compiler-u8vector-prefix?
                 bytes begin end target-prefix-bytes ascii-ci?))
               (parent-candidate?
                (and parent?
                     (compiler-u8vector-prefix?
                      bytes begin end parent-prefix-bytes stop-ascii-ci?))))
          (when (or target-candidate? (and (not parents) parent-candidate?))
            (set! target-keys
                  (compiler-position-index-add!
                   targets target-keys
                   (fold-normalize-marker bytes cursor end indent? ascii-ci?)
                   cursor)))
          (when (and parents parent-candidate?)
            (set! parent-keys
                  (compiler-position-index-add!
                   parents parent-keys
                   (fold-normalize-marker bytes cursor end indent?
                                          stop-ascii-ci?)
                   cursor)))
          (when (and stop-bytes
                     (fold-future-marker-line? bytes cursor end stop-bytes indent?))
            (set! fixed-stops (cons cursor fixed-stops)))
          (when (and stop-at-heading?
                     (fold-future-heading? bytes cursor end
                                           heading-marker heading-separator))
            (set! headings (cons cursor headings)))
          (scan end))))
    (compiler-position-index-freeze! targets target-keys)
    (when parents
      (compiler-position-index-freeze! parents parent-keys))
    (vector targets (or parents targets) (list->vector fixed-stops)
            (list->vector headings))))

;; Position vectors are descending because the source scan conses positions.
(def (fold-earlier-position left right)
  (cond
   ((not left) right)
   ((not right) left)
   (else (min left right))))

(def (fold-future-named-index-result (index : :vector) (bytes : :u8vector) (from : :fixnum)
                                     name-from name-until (prefix : :string) (suffix : :string)
                                     ascii-ci? stop-name-from stop-name-until
                                     stop-prefix stop-suffix stop-ascii-ci?)
  => :boolean
  (if (let* ((target-key
              (fold-named-marker-key bytes name-from name-until
                                     prefix suffix ascii-ci?))
             (parent-key
              (and stop-name-from stop-name-until
                   (fold-named-marker-key bytes stop-name-from stop-name-until
                                          stop-prefix stop-suffix stop-ascii-ci?)))
             (target (and target-key
                          (compiler-position-vector-next
                           (hash-get (vector-ref index 0) target-key) from)))
             (parent (and parent-key
                          (compiler-position-vector-next
                           (hash-get (vector-ref index 1) parent-key)
                           from)))
             (boundary
              (fold-earlier-position
               parent
               (fold-earlier-position
                (compiler-position-vector-next (vector-ref index 2) from)
                (compiler-position-vector-next (vector-ref index 3) from)))))
        (and target (or (not boundary) (< target boundary))))
    #t #f))

;; Each searched line receives the suffix result, so later queries start from
;; a known answer instead of scanning the same suffix again.
(def (fold-future-line-search (bytes : :u8vector) (from : :fixnum) memo (classify : :procedure))
  => :boolean
  (if (let* ((size (u8vector-length bytes))
             (single? (future-memo? memo))
             (hit (and (< from size) (fold-future-memo-hit memo from))))
        (cond
         ((>= from size) #f)
         (hit (= hit 1))
         (else
          (let (positions
                (if single?
                  (or (future-memo-positions memo)
                      (and (future-memo-answer memo)
                           (let (positions (make-hash-table))
                             (hash-put! positions (future-memo-from memo) (future-memo-answer memo))
                             (future-memo-positions-set! memo positions)
                             positions)))
                  memo))
            (def (finish (result : :boolean) (visited : :list)) => :boolean
              (let (answer (if result 1 2))
                (if positions
                  (for-each (lambda (position) (hash-put! positions position answer)) visited)
                  (begin
                    (future-memo-from-set! memo from)
                    (future-memo-answer-set! memo answer))))
              result)
            ;; The start was already checked above. Only successor positions need
            ;; a suffix lookup, and the first scan needs no path cells at all.
            (let search ((cursor from) (visited '()))
              (let* ((end (source-line-end bytes cursor))
                     (decision (classify cursor end))
                     (visited (if positions (cons cursor visited) visited)))
                (case decision
                  ((match) (finish #t visited))
                  ((stop) (finish #f visited))
                  (else
                   (if (>= end size) (finish #f visited)
                     (let (cached (and positions (hash-get positions end)))
                       (if cached (finish (= cached 1) visited)
                         (search end visited))))))))))))
    #t #f))

(def (fold-future-heading? (bytes : :u8vector) (start : :fixnum) (end : :fixnum)
                           (marker : :fixnum) (separator : :fixnum))
  => :boolean
  (if (let run ((cursor start))
        (and (< cursor end)
             (if (= (u8vector-ref bytes cursor) marker)
               (run (+ cursor 1))
               (and (> cursor start)
                    (= (u8vector-ref bytes cursor) separator)))))
    #t #f))

(def (fold-heading-title-line? (bytes : :u8vector) (start : :fixnum) (end : :fixnum)
                               (marker : :fixnum) (separator : :fixnum)
                               (min-level : :fixnum) (title-bytes : :u8vector))
  => :boolean
  (if (let (level
            (let count ((cursor start))
              (if (and (< cursor end)
                       (= (u8vector-ref bytes cursor) marker))
                (count (+ cursor 1)) (- cursor start))))
        (and (>= level min-level)
             (< (+ start level) end)
             (= (u8vector-ref bytes (+ start level)) separator)
             (let* ((begin
                     (let skip ((cursor (+ start level 1)))
                       (if (and (< cursor end)
                                (memv (u8vector-ref bytes cursor) '(9 32)))
                         (skip (+ cursor 1)) cursor)))
                    (until
                     (let trim ((cursor end))
                       (if (and (> cursor begin)
                                (memv (u8vector-ref bytes (- cursor 1))
                                      '(9 10 13 32)))
                         (trim (- cursor 1)) cursor))))
               (and (= (- until begin) (u8vector-length title-bytes))
                    (let compare ((cursor begin) (index 0))
                      (or (= index (u8vector-length title-bytes))
                          (and (= (u8vector-ref bytes cursor)
                                  (u8vector-ref title-bytes index))
                               (compare (+ cursor 1) (+ index 1)))))))))
    #t #f))

(def (fold-future-heading-title? (bytes : :u8vector) (from : :fixnum) (marker : :fixnum)
                                 (separator : :fixnum) (min-level : :fixnum) (title : :string)
                                 cache)
  => :boolean
  (let (title-bytes (string->utf8 title))
    (fold-future-line-search
     bytes from cache
     (lambda (start end)
       (if (fold-heading-title-line? bytes start end marker separator
                                     min-level title-bytes)
         'match 'continue)))))

(def (fold-future-heading-spec? expression) => :boolean
  (if (and (= (length expression) 5)
           (string? (cadr expression))
           (string? (caddr expression))
           (not (equal? (cadr expression) (caddr expression)))
           (or (pair? (list-ref expression 3))
               (and (exact-integer? (list-ref expression 3))
                    (> (list-ref expression 3) 0)))
           (string? (list-ref expression 4))
           (> (string-length (list-ref expression 4)) 0)
           (not (ormap (lambda (character)
                         (memv character '(#\newline #\return)))
                       (string->list (list-ref expression 4)))))
    #t #f))

;; source-line-end bounds the borrowed buffer. The grammar supplies the
;; delimiter admitted by fold-marker-byte.
(C-ffi-macrology)
(C-include "<stdint.h>" "<stdbool.h>")
(C-declare #<<end-c
static inline bool fold_key_space(uint8_t byte) {
  return byte == 9 || byte == 10 || byte == 13 || byte == 32;
}
end-c
)
(def-C-lambda fold-future-key-value-line?
  (scheme-object unsigned-int64 unsigned-int64 unsigned-int8) bool
  "const uint8_t *bytes = U8_DATA(___arg1);
   uint64_t cursor = ___arg2, end = ___arg3;
   uint8_t marker = ___arg4;
   while (cursor < end && (bytes[cursor] == 9 || bytes[cursor] == 32)) ++cursor;
   bool found = false;
   if (cursor < end && bytes[cursor++] == marker) {
     uint64_t key_start = cursor;
     for (; cursor < end; ++cursor) {
       uint8_t byte = bytes[cursor];
       if (byte == marker) {
         if (cursor + 1 == end || fold_key_space(bytes[cursor + 1])) {
           found = cursor > key_start;
           break;
         }
       } else if (fold_key_space(byte)) {
         break;
       }
     }
   }
   ___return(found);")

(def (fold-future-marker-before-boundary? (bytes : :u8vector) (from : :fixnum) target stop
                                           heading-marker heading-separator
                                           indent? stop-at-heading? body-key-marker
                                           cache)
  => :boolean
  ;; Encode query markers once, not once per searched source line. Cached
  ;; answers and terminal positions allocate no marker buffers at all.
  (if (cond
       ((>= from (u8vector-length bytes)) #f)
       ((fold-future-memo-hit cache from) => (lambda (answer) (= answer 1)))
       (else
        ;; Generated products pass private constant byte literals; dynamic callers
        ;; retain the checked text route. No request buffer or cache is shared.
        (let ((target-bytes (if (u8vector? target) target (string->utf8 target)))
              (stop-bytes (and stop (if (u8vector? stop) stop (string->utf8 stop)))))
          (fold-future-line-search
           bytes from cache
           (lambda (cursor end)
             (cond
              ((and stop-at-heading?
                    (fold-future-heading? bytes cursor end
                                          heading-marker heading-separator)) 'stop)
              ((and stop-bytes
                    (fold-future-marker-line? bytes cursor end stop-bytes indent?)) 'stop)
              ((fold-future-marker-line? bytes cursor end target-bytes indent?) 'match)
              ((and body-key-marker
                    (not (fold-future-key-value-line? bytes cursor end
                                                      body-key-marker))) 'stop)
              (else 'continue)))))))
    #t #f))
