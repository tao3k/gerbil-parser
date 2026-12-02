;;; A request-local preorder navigation index written by native Fold effects.
(export fold-index-owner make-fold-index fold-index-start! fold-index-token!
        fold-index-finish! fold-index-publish! fold-index-position fold-index-open)

(defconst absent #xffffffff)
(defconst row-width 5)
(defstruct fold-index-owner
  (digest (size :- :fixnum) rows (used :- :fixnum)
   (parent :- :fixnum) (cursor :- :fixnum) sealed? navigation?)
  final: #t)

(def (make-fold-index (bytes :- :u8vector) digest (navigation? #t))
  => fold-index-owner
  (let (size (u8vector-length bytes))
    (unless (fx< size absent) (error "source exceeds u32 Fold index"))
    (make-fold-index-owner digest size (make-u32vector (if navigation? 160 40) 0)
                           0 absent 0 #f navigation?)))

(def (storage-for-row! (owner :- fold-index-owner) (offset :- :fixnum))
  (let (rows (fold-index-owner-rows owner))
    (when (fx> (fx+ offset row-width) (u32vector-length rows))
      (let (grown (make-u32vector (fx* 2 (u32vector-length rows)) 0))
        (u32vector-copy! grown 0 rows 0 offset)
        (fold-index-owner-rows-set! owner grown)
        (set! rows grown)))
    rows))

(def (append-row! (owner :- fold-index-owner) (kind :- :fixnum) (start :- :fixnum) (end :- :fixnum) (subtree-end :- :fixnum))
  (let (id (fold-index-owner-used owner))
    (when (fx>= id (fx- absent 1)) (error "Fold index exceeds u32 ordinals"))
    (def offset (fx* id row-width))
    (def rows (storage-for-row! owner offset))
    (u32vector-set! rows offset kind)
    (##u32vector-set! rows (fx+ offset 1) (fold-index-owner-parent owner))
    (##u32vector-set! rows (fx+ offset 2) start)
    (##u32vector-set! rows (fx+ offset 3) end)
    (##u32vector-set! rows (fx+ offset 4) subtree-end)
    (fold-index-owner-used-set! owner (fx+ id 1))
    id))

(def (fold-index-start! (owner :- fold-index-owner) (kind :- :fixnum)) => fold-index-owner
  (let ((parent (fold-index-owner-parent owner))
        (position (fold-index-owner-cursor owner)))
    (when (or (fold-index-owner-sealed? owner)
              (and (fx= parent absent) (fx> (fold-index-owner-used owner) 0)))
      (error "Fold index accepts one root"))
    (if (fold-index-owner-navigation? owner)
      (fold-index-owner-parent-set! owner (append-row! owner kind position 0 0))
      (let* ((depth (if (fx= parent absent) 0 (fx+ parent 1)))
             (offset (fx* depth row-width))
             (rows (storage-for-row! owner offset)))
        (u32vector-set! rows offset kind)
        (##u32vector-set! rows (fx+ offset 1) parent)
        (##u32vector-set! rows (fx+ offset 2) position)
        (fold-index-owner-parent-set! owner depth)
        (fold-index-owner-used-set! owner 1))))
  owner)

(def (fold-index-token! (owner :- fold-index-owner) (kind :- :fixnum) start end) => fold-index-owner
  (unless (and (fx< (fold-index-owner-parent owner) absent)
               (fixnum? start) (fixnum? end)
               (fx= start (fold-index-owner-cursor owner)) (fx< start end)
               (fx<= end (fold-index-owner-size owner)))
    (error "Fold index token does not cover source" start end))
  (when (fold-index-owner-navigation? owner)
    (append-row! owner kind start end (fx+ (fold-index-owner-used owner) 1)))
  (fold-index-owner-cursor-set! owner end)
  owner)

(def (fold-index-finish! (owner :- fold-index-owner)) => fold-index-owner
  (let* ((id (fold-index-owner-parent owner)) (rows (fold-index-owner-rows owner)))
    (unless (fx< id absent) (error "Fold index finish lacks an owner"))
    (let (offset (fx* id row-width))
      (when (fold-index-owner-navigation? owner)
        (##u32vector-set! rows (fx+ offset 3) (fold-index-owner-cursor owner))
        (##u32vector-set! rows (fx+ offset 4) (fold-index-owner-used owner)))
      (fold-index-owner-parent-set! owner (##u32vector-ref rows (fx+ offset 1)))))
  owner)

(def (fold-index-publish! (owner :- fold-index-owner)) => :vector
  (unless (and (not (fold-index-owner-sealed? owner)) (fx> (fold-index-owner-used owner) 0)
               (fx= (fold-index-owner-parent owner) absent)
               (fx= (fold-index-owner-cursor owner) (fold-index-owner-size owner)))
    (error "incomplete Fold index"))
  (let ((rows (fold-index-owner-rows owner))
        (used (if (fold-index-owner-navigation? owner)
                (fx* row-width (fold-index-owner-used owner)) 0)))
    (fold-index-owner-sealed?-set! owner #t)
    (fold-index-owner-rows-set! owner #f)
    (when (< used (u32vector-length rows)) (u32vector-shrink! rows used))
    (vector (fold-index-owner-digest owner) rows)))

(definline (fold-index-position (owner :- fold-index-owner))
  => :fixnum
  (fold-index-owner-cursor owner))
;; A literal visitor is inlined with the reads. Returning multiple values here
;; would allocate a tuple at every close, even after inlining the procedure.
(definline (fold-index-open (owner :- fold-index-owner) (visit :- :procedure))
  (let* ((id (fold-index-owner-parent owner))
         (rows (fold-index-owner-rows owner))
         (offset (fx* id row-width)))
    (unless (fx< id absent) (error "Fold index has no open node"))
    (visit (##u32vector-ref rows offset) (##u32vector-ref rows (fx+ offset 2)))))
