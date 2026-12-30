;;; -*- Lisp -*-
;;; lisp-vector-store.lisp - a persistent vector store written in Lisp

(in-package "VECTOR-DB")

;;; On disk, a store is a directory with one subdirectory per collection:
;;;
;;;   <store>/store.lock                   exists while some process is writing to the store
;;;   <store>/<collection id>/collection.sexp   (:id ... :name ... :metadata ...)
;;;   <store>/<collection id>/records.log       header, then s-expressions; see below
;;;   <store>/<collection id>/vectors.f32       row after row of little-endian single floats
;;;
;;; records.log starts with a header of fixed size which gives the length of the committed part of
;;; the file. After it come UTF-8 s-expressions:
;;;
;;;   (:dimension 3072)                 once, before the first record
;;;   (:add "id" "document" metadata)   the Nth of these owns row N of vectors.f32
;;;   (:delete "id")
;;;
;;; A writer appends the vectors, then the log entries, and rewrites the header last. A write that
;;; is cut short therefore leaves the old length in place, and the next writer overwrites its
;;; remains. Deleting leaves the row in vectors.f32 unused.
;;;
;;; Any number of processes may use a store at once. Each keeps the ids, documents and metadata in
;;; memory, and before every operation reads whatever others have committed since. The vectors stay
;;; on disk, because at 3072 dimensions a few tens of thousands of them would not fit in SBCL's
;;; default heap along with everything else. A query scans them all, so its result is exact.

(defconstant +vector-log-header-size+ 32
  "The number of octets in the header of records.log.")

(defconstant +vector-log-chunk-octets+ (* 1024 1024)
  "The number of octets of records.log to parse at a time, unless one entry is longer.")

(defconstant +vector-scan-buffer-octets+ (* 1024 1024)
  "The approximate number of octets of vectors.f32 that a scan reads at a time.")

(defparameter *vector-store-lock-timeout* 30
  "Seconds to wait for another process to finish writing to a vector store before giving up.")

(defparameter *vector-store-stale-lock-age* 120
  "Age in seconds at which a store's lock file is taken to be left over from a process that died.
No write holds the lock for anything near this long.")

(defstruct (vector-record (:conc-name vector-record/))
  "One record of a collection. METADATA is an alist from string keys to strings, numbers, T and
:FALSE. ROW is the index of the embedding in vectors.f32."
  (id "" :type string :read-only t)
  (row 0 :type unsigned-byte :read-only t)
  (document nil :type (or null string) :read-only t)
  (metadata nil :type list :read-only t))

(defclass vector-collection ()
  ((id :initarg :id :reader get-id)
   (name :initarg :name :reader get-name)
   (metadata :initarg :metadata :reader get-metadata)
   (directory :initarg :directory :reader get-directory)
   (dimension :initform nil :accessor get-dimension
              :documentation "The length of the embeddings, or NIL before the first record.")
   (rows :initform (make-array 0 :adjustable t :fill-pointer t) :reader get-rows
         :documentation "The record of each row of vectors.f32, or NIL for a deleted one.")
   (index :initform (make-hash-table :test 'equal) :reader get-index
          :documentation "The live records by id.")
   (loaded-octets :initform +vector-log-header-size+ :accessor get-loaded-octets
                  :documentation "How much of records.log the slots above reflect."))
  (:documentation "The in-memory image of one collection of a LISP-VECTOR-STORE."))

(defclass lisp-vector-store (vector-store)
  ((directory :initarg :directory :reader get-directory)
   (collections :initform (make-hash-table :test 'equal) :reader get-collections
                :documentation "The collections seen so far, by id.")
   (mutex :initform (sb-thread:make-mutex :name "lisp-vector-store") :reader get-mutex
          :documentation "Protects the in-memory images."))
  (:documentation "A vector store that lives in the files under DIRECTORY."))

(defun make-lisp-vector-store (directory)
  "Returns a store that keeps its collections under DIRECTORY, which is created when needed."
  (make-instance 'lisp-vector-store :directory (uiop:ensure-directory-pathname directory)))

;;; --- S-expressions on disk ---

(defvar *store-readtable*
  (let ((readtable (copy-readtable nil)))
    #-djos (setf (sb-ext:readtable-base-char-preference readtable) :both)
    readtable)
  "The standard readtable, except that strings of ASCII characters are read as base strings. SBCL
keeps those at one octet per character, and other strings at four.")

(defun call-with-store-syntax (thunk)
  "Calls THUNK with the reader and printer set up for the s-expressions of a store."
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          (*readtable* *store-readtable*)
          ;; Readable printing would write base strings in #. syntax.
          (*print-readably* nil))
      (funcall thunk))))

(defun store-forms->octets (forms)
  "Returns the UTF-8 text of FORMS, one after another."
  (sb-ext:string-to-octets
   (call-with-store-syntax
    (lambda ()
      (with-output-to-string (stream)
        (mapc (lambda (form) (prin1 form stream) (terpri stream)) forms))))
   :external-format :utf-8))

(defun map-store-forms (receiver octets)
  "Calls RECEIVER on each s-expression in OCTETS, in order."
  (with-input-from-string (stream (sb-ext:octets-to-string octets :external-format :utf-8))
    (call-with-store-syntax
     (lambda ()
       (let next ((form (read stream nil stream)))
         (unless (eq form stream)
           (funcall receiver form)
           (next (read stream nil stream))))))))

(defun read-octet-range (path start end)
  "Returns the octets of the file PATH from START to END."
  (let ((octets (make-array (- end start) :element-type '(unsigned-byte 8))))
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (file-position stream start)
      (unless (= (read-sequence octets stream) (length octets))
        (signal-vector-store-error "~A is shorter than its header says." path)))
    octets))

(defun complete-forms-end (octets)
  "Returns the index in OCTETS, the start of what STORE-FORMS->OCTETS makes, after the last complete
s-expression, or 0 when there is none. Each ends with a newline, and the only other newlines are
inside strings. No octet of a multibyte UTF-8 character looks like one of the ASCII delimiters."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (optimize (speed 3)))
  (let ((size (length octets))
        (backslash (char-code #\\))
        (quotation-mark (char-code #\"))
        (newline (char-code #\Newline)))
    (let next ((index 0) (in-string? nil) (end 0))
      (declare (type (unsigned-byte 62) index end))
      (if (>= index size)
          end
          (let ((octet (aref octets index)))
            (cond ((= octet backslash) (next (+ index 2) in-string? end))
                  ((= octet quotation-mark) (next (1+ index) (not in-string?) end))
                  ((and (= octet newline) (not in-string?)) (next (1+ index) nil (1+ index)))
                  (t (next (1+ index) in-string? end))))))))

(defun map-log-chunks (receiver path start end &key (chunk-octets +vector-log-chunk-octets+))
  "Calls RECEIVER on successive chunks of the file PATH from START to END, which delimit complete
s-expressions: on the list of the s-expressions in the chunk and the position where the chunk ends.
A chunk has at most CHUNK-OCTETS octets, or as many as a longer s-expression needs. Decoding a whole
log at once would take several times its size in memory."
  (let next ((position start) (size chunk-octets))
    (when (< position end)
      (let* ((last? (<= (- end position) size))
             (octets (read-octet-range path position (if last? end (+ position size))))
             (used (if last? (length octets) (complete-forms-end octets))))
        (if (zerop used)
            (next position (* 2 size))
            (let ((forms '()))
              (map-store-forms (lambda (form) (push form forms))
                               (if last? octets (subseq octets 0 used)))
              (funcall receiver (nreverse forms) (+ position used))
              (next (+ position used) chunk-octets)))))))

(defun write-octet-ranges! (path ranges)
  "Overwrites parts of the file PATH, creating it if need be. RANGES is a list of lists of a position
and the octets to write there. Each is handed to the operating system before the next is written.
They share one stream because Windows can take several milliseconds to open a file that was just
written to. A stream of DJOS's would read the whole file and store it whole when closed, so there each
is written in place."
  #+djos
  (cl:let ((key (djos-system::file-key (merge-pathnames path))))
    (mapc (lambda (range)
            (destructuring-bind (start octets) range
              (djos-system::file-write-range key start octets)))
          ranges))
  #-djos
  (with-open-file (stream path :direction :io :element-type '(unsigned-byte 8)
                               :if-exists :overwrite :if-does-not-exist :create)
    (mapc (lambda (range)
            (destructuring-bind (start octets) range
              (file-position stream start)
              (write-sequence octets stream)
              (finish-output stream)))
          ranges)))

(defun write-octet-range! (path start octets)
  "Overwrites the file PATH with OCTETS from START on, creating it if need be."
  (write-octet-ranges! path (list (list start octets))))

(defun vector-log-header (committed-octets)
  "Returns the octets of a records.log header giving COMMITTED-OCTETS as the committed length. The
format was the chatbot's first, and its stores are read by the name they were written with."
  (sb-ext:string-to-octets (format nil "chatbot-vectors-1 ~13,'0D~%" committed-octets)
                           :external-format :utf-8))

(defun read-vector-log-length (path)
  "Returns the committed length that the header of the records.log at PATH gives."
  (let ((header (sb-ext:octets-to-string (read-octet-range path 0 +vector-log-header-size+)
                                         :external-format :utf-8)))
    (unless (starts-with-subseq "chatbot-vectors-1 " header)
      (signal-vector-store-error "~A is not a vector store log of a known version." path))
    (parse-integer header :start 18 :end 31)))

(defun collection-file (collection name)
  "Returns the path of the file NAME of COLLECTION."
  (merge-pathnames name (get-directory collection)))

;;; --- The in-memory image ---

(defun add-row! (collection id document metadata)
  "Records that the next row of COLLECTION belongs to a record with ID, DOCUMENT and METADATA."
  (let* ((rows (get-rows collection))
         (record (make-vector-record :id id :row (fill-pointer rows)
                                     :document document :metadata metadata)))
    (vector-push-extend record rows)
    (setf (gethash id (get-index collection)) record)))

(defun delete-row! (collection id)
  "Forgets the record of COLLECTION called ID."
  (let ((record (gethash id (get-index collection))))
    (when record
      (setf (aref (get-rows collection) (vector-record/row record)) nil)
      (remhash id (get-index collection)))))

(defun apply-log-entry! (collection entry)
  "Brings the image of COLLECTION up to date with ENTRY, one s-expression of its log."
  (destructuring-bind (operation . arguments) entry
    (ecase operation
      (:dimension (setf (get-dimension collection) (first arguments)))
      (:add (destructuring-bind (id document metadata) arguments
              (add-row! collection id document metadata)))
      (:delete (delete-row! collection (first arguments))))))

(defun apply-log-entries! (collection entries end)
  "Brings the image of COLLECTION up to date with ENTRIES, the part of its log that ends at END and
starts where the image left off."
  ;; A timeout must not leave some of the entries applied: they would be applied again.
  (sb-sys:without-interrupts
    (mapc (curry #'apply-log-entry! collection) entries)
    (setf (get-loaded-octets collection) end)))

(defun refresh-collection! (collection)
  "Applies what has been committed to the log of COLLECTION since it was last read. Returns
COLLECTION. If that fails midway, the image reflects a shorter part of the log, and the next call
goes on from there."
  (let ((path (collection-file collection "records.log")))
    (map-log-chunks (curry #'apply-log-entries! collection)
                    path
                    (get-loaded-octets collection)
                    (read-vector-log-length path))
    collection))

(defun load-collection! (store definition-path)
  "Returns the image of the collection defined by the file DEFINITION-PATH, making it if STORE has
none yet."
  (let ((id (lastcar (pathname-directory definition-path))))
    (or (gethash id (get-collections store))
        (map-store-forms
         (lambda (definition)
           (setf (gethash id (get-collections store))
                 (make-instance 'vector-collection
                                :id id
                                :name (getf definition :name)
                                :metadata (getf definition :metadata)
                                :directory (uiop:pathname-directory-pathname definition-path))))
         (with-open-file (stream definition-path :element-type '(unsigned-byte 8))
           (read-octet-range definition-path 0 (file-length stream))))
        (gethash id (get-collections store)))))

(defun list-store-collections (store)
  "Returns the images of all the collections of STORE, sorted by name. They may need refreshing."
  (sort (mapcar (curry #'load-collection! store)
                (remove nil (mapcar (lambda (directory)
                                      (probe-file (merge-pathnames "collection.sexp" directory)))
                                    (uiop:subdirectories (get-directory store)))))
        #'string< :key #'get-name))

(defun find-store-collection (store designator)
  "Returns the up-to-date image of the collection whose id or name is DESIGNATOR, or NIL."
  (flet ((designated? (collection)
           (or (string= designator (get-id collection))
               (string= designator (get-name collection)))))
    (let* ((known (find-if #'designated? (hash-table-values (get-collections store))))
           (collection (if (and known (probe-file (collection-file known "collection.sexp")))
                           known
                           (find-if #'designated? (list-store-collections store)))))
      (when (and known (not (eq known collection)))
        ;; Another process deleted it.
        (remhash (get-id known) (get-collections store)))
      (and collection (refresh-collection! collection)))))

(defun require-store-collection (store designator)
  "Like FIND-STORE-COLLECTION, but signals an error when there is no such collection."
  (or (find-store-collection store designator)
      (signal-vector-store-error "There is no collection ~S." designator)))

;;; --- Mutual exclusion ---

(defun lock-file-stale? (path)
  "Returns true when the lock file PATH is so old that its owner must have died."
  (let ((written (ignore-errors (file-write-date path))))
    (and written (> (- (get-universal-time) written) *vector-store-stale-lock-age*))))

(defun try-create-lock-file! (path)
  "Creates the lock file PATH. Returns true on success and NIL when it exists already."
  ;; Windows also refuses, with an error, while a file of that name is being deleted.
  (let ((stream (handler-case (open path :direction :output :if-exists nil
                                         :if-does-not-exist :create)
                  (file-error () nil)
                  (stream-error () nil))))
    (when stream
      (close stream)
      t)))

(defun acquire-lock-file! (path)
  "Creates the lock file PATH, waiting for as long as another process has it."
  (let ((deadline (+ (get-universal-time) *vector-store-lock-timeout*)))
    (let next ()
      (unless (try-create-lock-file! path)
        (when (lock-file-stale? path)
          (funcall *log-function* "Removing a stale vector store lock"
                   `(("path" . ,(namestring path))))
          (ignore-errors (delete-file path)))
        (when (> (get-universal-time) deadline)
          (signal-vector-store-error "Timed out waiting for the lock ~A." path))
        (sleep 0.01)
        (next)))))

(defun release-lock-file! (path)
  "Deletes the lock file PATH. Windows can refuse for a moment while someone else looks at it."
  (let next ((attempts 100))
    (unless (or (ignore-errors (delete-file path))
                (zerop attempts))
      (sleep 0.01)
      (next (1- attempts)))))

(defun call-with-store-read (store thunk)
  "Calls THUNK while no other thread is using the in-memory images of STORE."
  (sb-thread:with-mutex ((get-mutex store))
    (funcall thunk)))

(defun call-with-store-write (store thunk)
  "Calls THUNK while no other thread or process is writing to STORE."
  (call-with-store-read
   store
   (lambda ()
     (let ((lock (merge-pathnames "store.lock" (get-directory store))))
       (ensure-directories-exist lock)
       (acquire-lock-file! lock)
       (unwind-protect (funcall thunk)
         (release-lock-file! lock))))))

;;; --- Embeddings ---

(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype embedding-vector () '(simple-array single-float (*)))

(defun coerce-embedding (embedding)
  "Returns EMBEDDING, any sequence of reals, as a vector of single floats."
  (map 'embedding-vector (rcurry #'coerce 'single-float) embedding))

(defun embeddings->octets (embeddings)
  "Returns the rows of vectors.f32 for EMBEDDINGS, a list of EMBEDDING-VECTORs of equal length."
  (let* ((row-octets (* 4 (length (first embeddings))))
         (octets (make-array (* row-octets (length embeddings)) :element-type '(unsigned-byte 8))))
    (let next ((remaining embeddings) (offset 0))
      (unless (endp remaining)
        (let ((embedding (first remaining)))
          (declare (type embedding-vector embedding))
          (sb-sys:with-pinned-objects (octets)
            (dotimes (index (length embedding))
              (setf (sb-sys:sap-ref-single (sb-sys:vector-sap octets) (+ offset (* 4 index)))
                    (aref embedding index)))))
        (next (rest remaining) (+ offset row-octets))))
    octets))

(defun octets->embedding (octets offset dimension)
  "Returns the embedding of length DIMENSION that starts at OFFSET in OCTETS."
  (let ((embedding (make-array dimension :element-type 'single-float)))
    (sb-sys:with-pinned-objects (octets)
      (dotimes (index dimension embedding)
        (setf (aref embedding index)
              (sb-sys:sap-ref-single (sb-sys:vector-sap octets) (+ offset (* 4 index))))))))

(defun kernel-query (query)
  "Returns the EMBEDDING-VECTOR QUERY in the form in which the row kernels are fastest: on DJOS, whose
vectors of single floats hold pointers, its octets; elsewhere QUERY itself."
  #+djos (embeddings->octets (list query))
  #-djos query)

(defmacro define-row-kernel (name documentation (query-element row-element) term &optional djos-form)
  "Defines NAME as a function of a query embedding, OCTETS and an offset into them, which sums TERM
over the elements of the query and of the row that starts at the offset. TERM may use only -, * and
CL:LET. NAME takes what KERNEL-QUERY returns, and calls one of two functions that it also defines:
NAME/AVX, which takes sixteen elements at a time, where the processor can run it, and otherwise
NAME/SCALAR. Their results differ slightly, because NAME/AVX adds single floats. On DJOS, NAME is
DJOS-FORM instead, which computes the same sum from QUERY, OCTETS, OFFSET and COUNT, the dimension."
  (let ((scalar-name (symbolicate name '/scalar))
        (avx-name (symbolicate name '/avx)))
    (declare (ignorable avx-name djos-form))
    `(progn
       (defun ,scalar-name (query octets offset)
         ,documentation
         (declare (type embedding-vector query)
                  (type octet-vector octets)
                  (type (unsigned-byte 32) offset)
                  (optimize (speed 3) (safety 0) (debug 0)))
         (sb-sys:with-pinned-objects (octets)
           (cl:let ((sap (sb-sys:vector-sap octets))
                    (sum 0d0))
             (declare (type double-float sum))
             (dotimes (index (length query) sum)
               (cl:let ((,query-element (aref query index))
                        (,row-element (sb-sys:sap-ref-single
                                       sap (the (unsigned-byte 32) (+ offset (* 4 index))))))
                 (declare (ignorable ,query-element))
                 (incf sum (coerce (the single-float ,term) 'double-float)))))))
       #+(and x86-64 (not djos))
       (defun ,avx-name (query octets offset)
         ,documentation
         (declare (type embedding-vector query)
                  (type octet-vector octets)
                  (type (unsigned-byte 32) offset)
                  (optimize (speed 3) (safety 0) (debug 0)))
         (sb-sys:with-pinned-objects (query octets)
           (cl:let* ((query-sap (sb-sys:vector-sap query))
                     (row-sap (sb-sys:sap+ (sb-sys:vector-sap octets) offset))
                     (size (length query))
                     (vector-size (logandc2 size 15))
                     (low-sums (sb-simd-avx:f32.8 0))
                     (high-sums (sb-simd-avx:f32.8 0)))
             (declare (type (unsigned-byte 32) size vector-size)
                      (type sb-simd-avx:f32.8 low-sums high-sums))
             (flet ((vector-term (index)
                      ;; F32.8-SAP-REF counts in elements, and SAP-REF-SINGLE in octets.
                      (declare (type (unsigned-byte 32) index))
                      (cl:let ((,query-element (sb-simd-avx:f32.8-sap-ref query-sap index))
                               (,row-element (sb-simd-avx:f32.8-sap-ref row-sap index)))
                        (declare (ignorable ,query-element))
                        ,(sublis '((- . sb-simd-avx:f32.8-) (* . sb-simd-avx:f32.8*)) term)))
                    (scalar-term (index)
                      (declare (type (unsigned-byte 32) index))
                      (cl:let ((,query-element (sb-sys:sap-ref-single query-sap (* 4 index)))
                               (,row-element (sb-sys:sap-ref-single row-sap (* 4 index))))
                        (declare (ignorable ,query-element))
                        ,term)))
               (declare (inline vector-term scalar-term))
               (do ((index 0 (+ index 16)))
                   ((>= index vector-size))
                 (declare (type (unsigned-byte 32) index))
                 (setf low-sums (sb-simd-avx:f32.8+ low-sums (vector-term index))
                       high-sums (sb-simd-avx:f32.8+ high-sums (vector-term (+ index 8)))))
               (cl:let ((sum (coerce (sb-simd-avx:f32.8-horizontal+
                                      (sb-simd-avx:f32.8+ low-sums high-sums))
                                     'double-float)))
                 (declare (type double-float sum))
                 (do ((index vector-size (1+ index)))
                     ((>= index size) sum)
                   (declare (type (unsigned-byte 32) index))
                   (incf sum (coerce (scalar-term index) 'double-float))))))))
       (defun ,name (query octets offset)
         ,documentation
         #+djos (cl:let ((count (floor (length query) 4))) ,djos-form)
         #+(and x86-64 (not djos)) (sb-simd:instruction-set-case
                                     (:avx (,avx-name query octets offset))
                                     (:sse2 (,scalar-name query octets offset)))
         #-(or djos x86-64) (,scalar-name query octets offset)))))

(define-row-kernel row-squared-distance
  "Returns the squared Euclidean distance between QUERY and a row of vectors.f32."
  (left right) (cl:let ((difference (- left right))) (* difference difference))
  #+djos (djos-system::float-octets-squared-distance query 0 octets offset count))

(define-row-kernel row-dot-product
  "Returns the dot product of QUERY and a row of vectors.f32."
  (left right) (* left right)
  #+djos (djos-system::float-octets-dot-product query 0 octets offset count))

(define-row-kernel row-squared-norm
  "Returns the squared Euclidean norm of a row of vectors.f32 as long as QUERY."
  (left right) (* right right)
  #+djos (djos-system::float-octets-dot-product octets offset octets offset count))

(defgeneric space-distance-function (space query)
  (:documentation "Returns a function of OCTETS and an offset that computes the distance, in the
sense of SPACE, between the embedding QUERY and the row that starts at that offset.")
  (:method ((space (eql :l2)) query)
    (curry #'row-squared-distance (kernel-query query)))
  (:method ((space (eql :ip)) query)
    (let ((query (kernel-query query)))
      (lambda (octets offset) (- 1 (row-dot-product query octets offset)))))
  (:method ((space (eql :cosine)) query)
    (let ((query-norm (sqrt (reduce #'+ (map 'vector (lambda (x) (expt (coerce x 'double-float) 2))
                                             query))))
          (query (kernel-query query)))
      (lambda (octets offset)
        (let ((norms (* query-norm (sqrt (row-squared-norm query octets offset)))))
          (if (zerop norms)
              1d0
              (- 1 (/ (row-dot-product query octets offset) norms))))))))

(defun metadata-space (metadata)
  "Returns the distance keyword that the collection METADATA asks for with \"hnsw:space\"."
  (let ((name (or (cdr (assoc "hnsw:space" metadata :test #'string=)) "l2")))
    (or (cdr (assoc name '(("l2" . :l2) ("cosine" . :cosine) ("ip" . :ip)) :test #'equal))
        (signal-vector-store-error "Unknown distance ~S." name))))

(defun map-record-rows (receiver collection records)
  "Calls RECEIVER on each of RECORDS, which must be in order of their rows, with a buffer that holds
the record's row of vectors.f32 and the offset of the row in it. Returns the list of results.
RECEIVER must not keep the buffer. Runs of rows that no record wants are not read."
  (when records
    (let* ((row-octets (* 4 (get-dimension collection)))
           (buffer-rows (max 1 (floor +vector-scan-buffer-octets+ row-octets)))
           (buffer (make-array (* buffer-rows row-octets) :element-type '(unsigned-byte 8))))
      (with-open-file (stream (collection-file collection "vectors.f32")
                              :element-type '(unsigned-byte 8))
        (flet ((read-rows! (first-row row-count)
                 (file-position stream (* first-row row-octets))
                 (unless (= (read-sequence buffer stream :end (* row-count row-octets))
                            (* row-count row-octets))
                   (signal-vector-store-error "The vectors of collection ~S are truncated."
                                              (get-name collection)))))
          (let next ((remaining records) (first-row 0) (end-row 0) (results '()))
            (if (endp remaining)
                (nreverse results)
                (let* ((record (first remaining))
                       (row (vector-record/row record)))
                  (if (< row end-row)
                      (next (rest remaining) first-row end-row
                            (cons (funcall receiver record buffer (* (- row first-row) row-octets))
                                  results))
                      (let ((new-end (min (+ row buffer-rows) (length (get-rows collection)))))
                        (read-rows! row (- new-end row))
                        (next remaining row new-end results)))))))))))

(defun read-record-embeddings (collection records)
  "Returns the embeddings of RECORDS, which may be in any order, as a list parallel to them."
  (let ((embeddings (make-hash-table :test 'eq)))
    (map-record-rows (lambda (record octets offset)
                       (setf (gethash record embeddings)
                             (octets->embedding octets offset (get-dimension collection))))
                     collection
                     (sort (copy-list records) #'< :key #'vector-record/row))
    (mapcar (rcurry #'gethash embeddings) records)))

;;; --- Selecting and presenting records ---

(defun select-records (collection &key ids where where-document)
  "Returns the records of COLLECTION that have one of IDS, if given, and satisfy the filters WHERE
and WHERE-DOCUMENT, in the order in which they were added."
  (let ((metadata? (compile-metadata-filter where))
        (document? (compile-document-filter where-document))
        (candidates (if ids
                        (sort (remove nil (mapcar (rcurry #'gethash (get-index collection))
                                                  (remove-duplicates (coerce ids 'list)
                                                                     :test #'string=)))
                              #'< :key #'vector-record/row)
                        (coerce (remove nil (get-rows collection)) 'list))))
    (remove-if-not (lambda (record)
                     (and (funcall metadata? (vector-record/metadata record))
                          (funcall document? (vector-record/document record))))
                   candidates)))

(defun metadata->response (metadata)
  "Returns the stored METADATA as CL-JSON would have decoded it from a ChromaDB response."
  (mapcar (lambda (entry)
            (destructuring-bind (key . value) entry
              (cons (make-keyword (funcall cl-json:*json-identifier-name-to-lisp* key))
                    (if (eq value :false) *metadata-false-value* value))))
          metadata))

(defun normalize-metadata-value (key value)
  "Returns VALUE, the JSON value of the metadata entry KEY, in its stored form."
  (typecase value
    (string (coerce value '(simple-array character (*))))
    ((or integer float (member t :false)) value)
    (ratio (coerce value 'double-float))
    (t (signal-vector-store-error "The metadata value of ~S must be a scalar, not ~S." key value))))

(defun normalize-metadata (metadata)
  "Returns METADATA, an alist or hash table, in its stored form. Entries whose value is NIL, which
is JSON's null, are dropped."
  (and metadata
       (sort (mapcar (lambda (entry)
                       (destructuring-bind (key . value) entry
                         (cons (coerce key '(simple-array character (*)))
                               (normalize-metadata-value key value))))
                     (remove nil (hash-table-alist (json-encodable-value metadata)) :key #'cdr))
             #'string< :key #'car)))

(defun collection->response (collection)
  "Returns the alist that describes COLLECTION to callers."
  `((:id . ,(get-id collection))
    (:name . ,(get-name collection))
    (:metadata . ,(metadata->response (get-metadata collection)))
    (:dimension . ,(get-dimension collection))))

(defun records->fields (collection records include)
  "Returns the values of the fields :IDS, :DOCUMENTS, :METADATAS and :EMBEDDINGS of RECORDS, each a
list parallel to RECORDS. Fields that INCLUDE, a list of strings, does not name are NIL."
  (flet ((included? (field) (find field include :test #'string=)))
    (values (mapcar #'vector-record/id records)
            (and (included? "documents") (mapcar #'vector-record/document records))
            (and (included? "metadatas")
                 (mapcar (compose #'metadata->response #'vector-record/metadata) records))
            (and (included? "embeddings") (read-record-embeddings collection records)))))

(defstruct (nearest-set (:conc-name nearest-set/))
  "The records nearest to one query among those a scan has offered so far, and perhaps some others:
it is sorted and cut back to LIMIT records only when it has grown to twice that."
  (limit 0 :type (unsigned-byte 32) :read-only t)
  (pairs '() :type list)                ; of a distance and a record, the latest first
  (count 0 :type (unsigned-byte 32))
  ;; The distance that a record must be below to matter, once LIMIT others are known.
  (cutoff nil :type (or null single-float)))

(defun trim-nearest-set! (nearest)
  "Cuts NEAREST back to its limit. Returns its pairs of a distance and a record, nearest first, and
the one offered first when two are equally near."
  (let* ((limit (nearest-set/limit nearest))
         (sorted (stable-sort (reverse (nearest-set/pairs nearest)) #'< :key #'car))
         (full? (>= (nearest-set/count nearest) limit))
         (kept (if full? (subseq sorted 0 limit) sorted)))
    (setf (nearest-set/pairs nearest) (reverse kept))
    (when (and full? kept)
      (setf (nearest-set/count nearest) limit
            (nearest-set/cutoff nearest) (car (lastcar kept))))
    kept))

(defun offer-record! (nearest distance record)
  "Adds RECORD, which is at DISTANCE from the query, to NEAREST, unless enough others are as near."
  (declare (type single-float distance))
  (let ((cutoff (nearest-set/cutoff nearest)))
    (when (or (null cutoff) (< distance cutoff))
      (push (cons distance record) (nearest-set/pairs nearest))
      (when (>= (incf (nearest-set/count nearest)) (max 64 (* 2 (nearest-set/limit nearest))))
        (trim-nearest-set! nearest)))))

(defun nearest-records (collection candidates queries limit)
  "Returns, for each of the embeddings QUERIES, a list of the LIMIT records among CANDIDATES, which
are in order of their rows, that are nearest to it: pairs of a distance and a record, nearest first.
The vectors are read once for all the queries."
  (let* ((space (metadata-space (get-metadata collection)))
         (distances (mapcar (curry #'space-distance-function space) queries))
         (limit (min limit (length candidates)))
         (nearest-sets (mapcar (lambda (query)
                                 (declare (ignore query))
                                 (make-nearest-set :limit limit))
                               queries)))
    (map-record-rows (lambda (record octets offset)
                       (mapc (lambda (distance nearest)
                               (declare (type function distance))
                               (offer-record! nearest
                                              (coerce (funcall distance octets offset) 'single-float)
                                              record))
                             distances nearest-sets))
                     collection candidates)
    (mapcar #'trim-nearest-set! nearest-sets)))

;;; --- Appending ---

(defun commit-to-collection! (collection entries embeddings)
  "Appends the log ENTRIES to COLLECTION, along with EMBEDDINGS, one per :ADD entry among them. The
caller holds the store's write lock and has refreshed COLLECTION."
  (let* ((start (get-loaded-octets collection))
         (octets (store-forms->octets entries))
         (end (+ start (length octets)))
         (written '()))
    ;; The image gets the entries as another process would read them, sharing nothing with the
    ;; caller's. They are read first, so that what cannot be read back is not committed.
    (map-store-forms (lambda (entry) (push entry written)) octets)
    (when embeddings
      (write-octet-range! (collection-file collection "vectors.f32")
                          (* 4 (length (first embeddings)) (length (get-rows collection)))
                          (embeddings->octets embeddings)))
    ;; The header commits the entries, so it comes last.
    (write-octet-ranges! (collection-file collection "records.log")
                         (list (list start octets)
                               (list 0 (vector-log-header end))))
    (apply-log-entries! collection (nreverse written) end)
    collection))

(defun check-embeddings (collection embeddings)
  "Signals an error unless all EMBEDDINGS have the same length, which is COLLECTION's dimension if it
has one."
  (let ((dimension (or (get-dimension collection) (length (first embeddings)))))
    (when (zerop dimension)
      (signal-vector-store-error "An embedding must not be empty."))
    (mapc (lambda (embedding)
            (unless (= (length embedding) dimension)
              (signal-vector-store-error
               "Collection ~S expects embeddings of dimension ~D, not ~D."
               (get-name collection) dimension (length embedding))))
          embeddings)))

(defun random-uuid ()
  "Returns a new version 4 UUID as a string."
  ;; *RANDOM-STATE* starts out the same in every SBCL, so it would repeat ids across processes.
  (let ((bits (random (expt 2 128) (make-random-state t))))
    (setf (ldb (byte 4 76) bits) 4
          (ldb (byte 2 62) bits) 2)
    (string-downcase
     (format nil "~8,'0X-~4,'0X-~4,'0X-~4,'0X-~12,'0X"
             (ldb (byte 32 96) bits) (ldb (byte 16 80) bits) (ldb (byte 16 64) bits)
             (ldb (byte 16 48) bits) (ldb (byte 48 0) bits)))))

(defun create-store-collection! (store name metadata)
  "Writes the files of a new, empty collection of STORE and returns its image. The caller holds the
write lock."
  (metadata-space metadata)
  (let* ((id (random-uuid))
         (directory (merge-pathnames (make-pathname :directory (list :relative id))
                                     (get-directory store)))
         (definition-path (merge-pathnames "collection.sexp" directory)))
    (ensure-directories-exist definition-path)
    (write-octet-range! (merge-pathnames "records.log" directory) 0
                        (vector-log-header +vector-log-header-size+))
    ;; The definition makes the collection visible to other processes, so it comes last and at once.
    (let ((temporary-path (merge-pathnames "collection.tmp" directory)))
      (write-octet-range! temporary-path 0
                          (store-forms->octets
                           (list (list :id id
                                       :name (coerce name '(simple-array character (*)))
                                       :metadata metadata))))
      (rename-file temporary-path definition-path))
    (load-collection! store definition-path)))

;;; --- The protocol ---

(defmethod store-alive? ((store lisp-vector-store) &key)
  (ensure-directories-exist (get-directory store))
  t)

(defmethod store-list-collections ((store lisp-vector-store) &key)
  (call-with-store-read
   store
   (lambda ()
     (mapcar (compose #'collection->response #'refresh-collection!)
             (list-store-collections store)))))

(defmethod store-get-collection ((store lisp-vector-store) name &key)
  (call-with-store-read
   store
   (lambda ()
     (let ((collection (find-store-collection store name)))
       (and collection (collection->response collection))))))

(defmethod store-create-collection ((store lisp-vector-store) name &key metadata get-or-create)
  (check-type name string)
  (call-with-store-write
   store
   (lambda ()
     (let ((existing (find-store-collection store name)))
       (when (and existing (not get-or-create))
         (signal-vector-store-error "Collection ~S already exists." name))
       (collection->response
        (or existing
            (create-store-collection! store name (normalize-metadata metadata))))))))

(defmethod store-delete-collection ((store lisp-vector-store) name &key)
  (call-with-store-write
   store
   (lambda ()
     (let ((collection (find-store-collection store name)))
       (when collection
         (uiop:delete-directory-tree
          (get-directory collection)
          :validate (lambda (directory) (uiop:subpathp directory (get-directory store))))
         (remhash (get-id collection) (get-collections store))
         t)))))

(defmethod store-count ((store lisp-vector-store) collection-id &key)
  (call-with-store-read
   store
   (lambda ()
     (hash-table-count (get-index (require-store-collection store collection-id))))))

(defmethod store-add ((store lisp-vector-store) collection-id ids
                      &key embeddings metadatas documents)
  (let* ((ids (mapcar (rcurry #'coerce '(simple-array character (*))) (coerce ids 'list)))
         (count (length ids))
         (embeddings (mapcar #'coerce-embedding (resolve-record-embeddings embeddings documents)))
         (documents (if documents (coerce documents 'list) (make-list count)))
         (metadatas (if metadatas
                        (map 'list #'normalize-metadata metadatas)
                        (make-list count))))
    (unless (= count (length embeddings) (length documents) (length metadatas))
      (signal-vector-store-error "The ids, embeddings, metadatas and documents differ in number."))
    (call-with-store-write
     store
     (lambda ()
       (let* ((collection (require-store-collection store collection-id))
              (additions (remove-if (lambda (addition)
                                      (gethash (first addition) (get-index collection)))
                                    (remove-duplicates
                                     (mapcar #'list ids embeddings documents metadatas)
                                     :key #'first :test #'string= :from-end t))))
         (when additions
           (let ((new-embeddings (mapcar #'second additions)))
             (check-embeddings collection new-embeddings)
             (commit-to-collection!
              collection
              (append (unless (get-dimension collection)
                        `((:dimension ,(length (first new-embeddings)))))
                      (mapcar (lambda (addition)
                                (destructuring-bind (id embedding document metadata) addition
                                  (declare (ignore embedding))
                                  (list :add id
                                        (and document
                                             (coerce document '(simple-array character (*))))
                                        metadata)))
                              additions))
              new-embeddings)))
         t)))))

(defmethod store-get ((store lisp-vector-store) collection-id
                      &key ids where where-document limit offset
                        (include '("documents" "metadatas")))
  (call-with-store-read
   store
   (lambda ()
     (let* ((collection (require-store-collection store collection-id))
            (matches (select-records collection :ids ids :where where
                                                :where-document where-document))
            (start (min (or offset 0) (length matches)))
            (records (subseq matches start (and limit (min (+ start limit) (length matches))))))
       (cl:multiple-value-bind (ids documents metadatas embeddings)
           (records->fields collection records include)
         `((:ids . ,ids) (:embeddings . ,embeddings) (:documents . ,documents)
           (:metadatas . ,metadatas)))))))

(defmethod store-query ((store lisp-vector-store) collection-id query-embeddings
                        &key (n-results 10) where where-document
                          (include '("documents" "metadatas" "distances")))
  (check-type n-results (integer 1))
  (let ((queries (map 'list #'coerce-embedding query-embeddings)))
    (call-with-store-read
     store
     (lambda ()
       (let* ((collection (require-store-collection store collection-id))
              (candidates (select-records collection :where where :where-document where-document)))
         (when candidates
           (check-embeddings collection queries))
         (let ((results
                 (mapcar (lambda (nearest)
                           (cons (mapcar #'car nearest)
                                 (multiple-value-list
                                  (records->fields collection (mapcar #'cdr nearest) include))))
                         (nearest-records collection candidates queries n-results))))
           (flet ((field (selector name)
                    (and (find name include :test #'string=)
                         (mapcar selector results))))
             `((:ids . ,(mapcar #'second results))
               (:embeddings . ,(field #'fifth "embeddings"))
               (:documents . ,(field #'third "documents"))
               (:metadatas . ,(field #'fourth "metadatas"))
               (:distances . ,(field #'first "distances"))))))))))

(defmethod store-delete ((store lisp-vector-store) collection-id &key ids where where-document)
  (unless (or ids where where-document)
    (signal-vector-store-error "STORE-DELETE needs ids or a filter."))
  (call-with-store-write
   store
   (lambda ()
     (let* ((collection (require-store-collection store collection-id))
            (deleted (mapcar #'vector-record/id
                             (select-records collection :ids ids :where where
                                                        :where-document where-document))))
       (when deleted
         (commit-to-collection! collection (mapcar (curry #'list :delete) deleted) nil))
       deleted))))
