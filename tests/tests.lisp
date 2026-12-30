;;; -*- Lisp -*-
;;; tests.lisp - FiveAM tests for the Lisp vector store and the importer

(in-package "VECTOR-DB")

(fiveam:def-suite vector-db-suite :description "The vector store, its filters and the importer.")

(fiveam:in-suite vector-db-suite)

(defun call-with-test-vector-store (receiver)
  "Calls RECEIVER with a LISP-VECTOR-STORE in a new temporary directory, deleted afterwards."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "vector-db-test-~36R"
                                             (random (expt 36 12) (make-random-state t)))
                                     (uiop:default-temporary-directory)))))
    (unwind-protect (funcall receiver (make-lisp-vector-store directory))
      (ignore-errors
       (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(defmacro with-test-vector-store ((store) &body body)
  "Evaluates BODY with STORE bound to an empty temporary LISP-VECTOR-STORE."
  `(call-with-test-vector-store (lambda (,store) ,@body)))

(defun reopen-vector-store (store)
  "Returns a second store on the directory of STORE, as another process would have."
  (make-lisp-vector-store (get-directory store)))

(defun response-id (collection)
  "Returns the id in the response alist COLLECTION."
  (cdr (assoc :id collection)))

(defun add-test-records (store)
  "Creates the collection \"V_Diary\" in STORE with three records and returns its id."
  (let ((id (response-id (ensure-collection store "V_Diary"))))
    (store-add store id '("a" "b" "c")
               :embeddings '((0.0 0.0) (1.0 0.0) (0.0 3.0))
               :documents (list "Alpha" (format nil "Beta~%\"quoted\" \\ ~C" (code-char #x1F600)) "Gamma")
               :metadatas '(((:entry--number . 1) (:tone . "calm"))
                            ((:entry--number . 2) (:tone . "wry") (:date . 3.9912345678901d9))
                            ((:entry--number . 3) (:flag . :false) (:gone . nil))))
    id))

(fiveam:test test-vector-store-collections
  "Collections are created, found by name and id, listed, and deleted."
  (with-test-vector-store (store)
    (fiveam:is (store-alive? store))
    (fiveam:is (null (store-list-collections store)))
    (fiveam:is (null (store-get-collection store "V_Diary")))
    (let ((created (store-create-collection store "V_Diary" :metadata '((:foo--bar . "x")))))
      (fiveam:is (equal "V_Diary" (cdr (assoc :name created))))
      (fiveam:is (equal '((:foo--bar . "x")) (cdr (assoc :metadata created))))
      (fiveam:is (equal created (store-get-collection store "V_Diary")))
      (fiveam:is (equal created (store-get-collection store (response-id created))))
      (fiveam:is (equal created (store-create-collection store "V_Diary" :get-or-create t)))
      (fiveam:is (equal (list created) (store-list-collections (reopen-vector-store store))))
      (fiveam:is (eq :error (nth-value 1 (store-create-collection store "V_Diary"))))
      (fiveam:is (eq t (store-delete-collection store "V_Diary")))
      (fiveam:is (null (store-delete-collection store "V_Diary")))
      (fiveam:is (null (store-list-collections store))))))

(fiveam:test test-vector-store-records-survive-reopening
  "Ids, documents, metadata and embeddings read back the same through a second store."
  (with-test-vector-store (store)
    (let* ((id (add-test-records store))
           (records (store-get (reopen-vector-store store) id
                               :include '("documents" "metadatas" "embeddings"))))
      (fiveam:is (equal '("a" "b" "c") (cdr (assoc :ids records))))
      (fiveam:is (string= (format nil "Beta~%\"quoted\" \\ ~C" (code-char #x1F600))
                          (second (cdr (assoc :documents records)))))
      (destructuring-bind (first second third) (cdr (assoc :metadatas records))
        (fiveam:is (equal '((:entry--number . 1) (:tone . "calm")) first))
        (fiveam:is (eql 3.9912345678901d9 (cdr (assoc :date second))))
        ;; As CL-JSON decodes them: false is NIL, and ChromaDB does not keep nulls.
        (fiveam:is (equal '((:entry--number . 3) (:flag . nil)) third)))
      (fiveam:is (equalp '(#(0.0 0.0) #(1.0 0.0) #(0.0 3.0)) (cdr (assoc :embeddings records)))))))

(fiveam:test test-vector-store-query-ranks-by-distance
  "A query returns the nearest records first, with one list per query."
  (with-test-vector-store (store)
    (let* ((id (add-test-records store))
           (response (store-query store id '((0.9 0.0) (0.0 2.0)) :n-results 2)))
      (fiveam:is (equal '(("b" "a") ("c" "a")) (cdr (assoc :ids response))))
      (fiveam:is (every (lambda (expected actual) (< (abs (- expected actual)) 1e-6))
                        '(0.01 0.81) (first (cdr (assoc :distances response)))))
      (fiveam:is (equal "Alpha" (second (first (cdr (assoc :documents response))))))
      (fiveam:is (equal '(("c"))
                        (cdr (assoc :ids (store-query store id '((0.9 0.0)) :n-results 5
                                                      :where '((:entry--number . (("$gt" . 2)))))))))
      (fiveam:is (eq :error (nth-value 1 (store-query store id '((1.0 2.0 3.0)))))))))

(fiveam:test test-vector-store-query-batches
  "Several queries at once get what each would get alone, in every space, across buffers and gaps."
  (with-test-vector-store (store)
    (let* ((dimension 1000)
           (names (mapcar #'princ-to-string (iota 600)))
           (include '("documents" "metadatas" "distances" "embeddings"))
           (fields '(:ids :embeddings :documents :metadatas :distances)))
      (flet ((embedding (seed)
               (let ((embedding (make-array dimension :element-type 'single-float)))
                 (dotimes (index dimension embedding)
                   (setf (aref embedding index)
                         (float (- (mod (* (+ seed 3) (+ index 7) (+ index seed)) 101) 50)))))))
        (mapc (lambda (space)
                (let ((id (response-id (store-create-collection
                                        store space :metadata `(("hnsw:space" . ,space)))))
                      (queries (mapcar #'embedding '(1000 2000 5 3000))))
                  (store-add store id names :documents names
                                            :embeddings (mapcar #'embedding (iota 600)))
                  (store-delete store id :ids (subseq names 100 200))
                  (let ((together (store-query store id queries :n-results 7 :include include))
                        (alone (mapcar (lambda (query)
                                         (store-query store id (list query) :n-results 7
                                                                            :include include))
                                       queries)))
                    (fiveam:is (equal '(7 7 7 7) (mapcar #'length (cdr (assoc :ids together)))))
                    (fiveam:is (every (lambda (field)
                                        (equalp (cdr (assoc field together))
                                                (mapcar (lambda (response)
                                                          (first (cdr (assoc field response))))
                                                        alone)))
                                      fields)))))
              '("l2" "cosine" "ip"))))))

(fiveam:test test-vector-store-query-limits
  "Whatever the limit and the order of the rows, a query returns what sorting all of them would, and
of equally near records those added first."
  (with-test-vector-store (store)
    (let ((count 500))
      (mapc (lambda (name position)
              (let* ((id (response-id (ensure-collection store name)))
                     (records (mapcar (lambda (n) (cons (funcall position n) (princ-to-string n)))
                                      (iota count)))
                     (sorted (stable-sort (copy-list records) #'< :key #'car)))
                (store-add store id (mapcar #'cdr records)
                           :embeddings (mapcar (compose #'list #'car) records))
                (fiveam:is
                 (every (lambda (limit)
                          (let ((response (store-query store id '((0.0)) :n-results limit))
                                (expected (subseq sorted 0 (min limit count))))
                            (and (equal (mapcar #'cdr expected)
                                        (first (cdr (assoc :ids response))))
                                 (every (lambda (pair distance) (= (expt (car pair) 2) distance))
                                        expected (first (cdr (assoc :distances response)))))))
                        '(1 2 10 31 32 33 63 64 65 249 250 251 499 500 501 100000)))))
            '("ascending" "descending" "scattered" "tied" "equal")
            (list #'identity
                  (lambda (n) (- count n))
                  (lambda (n) (mod (* n 211) 503))
                  (lambda (n) (mod (* n 7) 5))
                  (constantly 1))))))

(fiveam:test test-vector-store-query-of-empty-collection
  "Querying a collection without records gives no results and no error."
  (with-test-vector-store (store)
    (let ((response (store-query store (response-id (ensure-collection store "V_Memory")) '((1.0)))))
      (fiveam:is (equal '(nil) (cdr (assoc :ids response)))))))

(fiveam:test test-vector-store-distance-spaces
  "The collection metadata selects cosine distance and inner product."
  (with-test-vector-store (store)
    (flet ((distances (space)
             (let ((id (response-id (store-create-collection
                                     store space :metadata `(("hnsw:space" . ,space))))))
               (store-add store id '("same" "right") :embeddings '((2.0 0.0) (0.0 2.0)))
               (first (cdr (assoc :distances (store-query store id '((3.0 0.0)))))))))
      (fiveam:is (equalp '(0.0 1.0) (distances "cosine")))
      (fiveam:is (equalp '(-5.0 1.0) (distances "ip")))
      (fiveam:is (eq :error (nth-value 1 (store-create-collection
                                          store "x" :metadata '(("hnsw:space" . "taxi")))))))))

(fiveam:test test-row-kernels
  "Every version of the distance kernels computes the right sum, whatever the dimension and offset."
  (flet ((test-kernel (term kernel scalar-kernel)
           (fiveam:is
            (every (lambda (dimension)
                     (let* ((query (coerce-embedding (mapcar (lambda (n) (- (mod (* 7 n) 11) 5))
                                                             (iota dimension))))
                            (row (coerce-embedding (mapcar (lambda (n) (- (mod (* 5 n) 13) 6))
                                                           (iota dimension))))
                            ;; The row between two others, which must not be counted.
                            (other (make-array dimension :element-type 'single-float
                                                         :initial-element 1000.0))
                            (octets (embeddings->octets (list other row other)))
                            (expected (fold-left #'+ 0 (map 'list term query row))))
                       ;; All sums are of small integers, and so exact.
                       (= expected
                          (funcall kernel (kernel-query query) octets (* 4 dimension))
                          (funcall scalar-kernel query octets (* 4 dimension)))))
                   (append (iota 70 :start 1) '(768 3072))))))
    (test-kernel (lambda (left right) (expt (- left right) 2))
                 #'row-squared-distance #'row-squared-distance/scalar)
    (test-kernel #'* #'row-dot-product #'row-dot-product/scalar)
    (test-kernel (lambda (left right) (declare (ignore left)) (* right right))
                 #'row-squared-norm #'row-squared-norm/scalar)))

(fiveam:test test-vector-store-add-skips-existing-ids
  "Adding an id again changes nothing, as in ChromaDB."
  (with-test-vector-store (store)
    (let ((id (add-test-records store)))
      (store-add store id '("a" "d" "d") :embeddings '((9.0 9.0) (4.0 4.0) (5.0 5.0))
                                         :documents '("New" "Delta" "Again"))
      (fiveam:is (= 4 (store-count store id)))
      (fiveam:is (equal '("Alpha" "Delta")
                        (cdr (assoc :documents (store-get store id :ids '("d" "a")))))))))

(fiveam:test test-vector-store-rejects-bad-additions
  "A wrong dimension, a length mismatch or a nested metadata value adds nothing."
  (with-test-vector-store (store)
    (let ((id (add-test-records store)))
      (flet ((rejected? (&rest arguments)
               (eq :error (nth-value 1 (apply #'store-add store id arguments)))))
        (fiveam:is (rejected? '("x") :embeddings '((1.0 2.0 3.0))))
        (fiveam:is (rejected? '("x" "y") :embeddings '((1.0 2.0))))
        (fiveam:is (rejected? '("x") :embeddings '((1.0 2.0)) :metadatas '(((:k . #(1 2)))))))
      (fiveam:is (eq :error (nth-value 1 (store-add store "no such" '("x") :embeddings '((1.0))))))
      (fiveam:is (= 3 (store-count store id))))))

(fiveam:test test-vector-store-embeds-documents
  "Documents without embeddings go through *EMBEDDING-FUNCTION*, and are refused and logged without one."
  (with-test-vector-store (store)
    (let ((id (response-id (ensure-collection store "V_Diary")))
          (logged '()))
      (let ((*embedding-function* (lambda (document) (list (length document) 1))))
        (store-add store id '("a") :documents '("Alpha")))
      (fiveam:is (equalp '(#(5.0 1.0))
                         (cdr (assoc :embeddings (store-get store id :include '("embeddings"))))))
      (let ((*embedding-function* nil)
            (*log-function* (lambda (message context) (push (cons message context) logged))))
        (fiveam:is (eq :error (nth-value 1 (store-add store id '("b") :documents '("Beta"))))))
      (fiveam:is (= 1 (store-count store id)))
      (fiveam:is (equal "store-add" (cdr (assoc "operation" (rest (first logged))
                                                :test #'string=)))))))

(fiveam:test test-write-log-entry
  "The default log function writes the message and each detail."
  (fiveam:is (string= (format nil "[VECTOR-DB] Failed~%  operation: add~%  error: disk full~%")
                      (let ((*error-output* (make-string-output-stream)))
                        (write-log-entry "Failed" '(("operation" . "add") ("error" . "disk full")))
                        (get-output-stream-string *error-output*)))))

(fiveam:test test-vector-store-delete-records
  "Deleted records are gone for every store on the directory, and the others keep their embeddings."
  (with-test-vector-store (store)
    (let ((id (add-test-records store))
          (other (reopen-vector-store store)))
      (fiveam:is (= 3 (store-count other id)))
      (fiveam:is (equal '("b") (store-delete store id :where '((:tone . "wry")))))
      (fiveam:is (eq :error (nth-value 1 (store-delete store id))))
      (store-add other id '("b") :embeddings '((7.0 7.0)))
      (fiveam:is (equal '("a" "c" "b") (cdr (assoc :ids (store-get store id)))))
      (fiveam:is (equalp '(#(0.0 3.0) #(7.0 7.0))
                         (cdr (assoc :embeddings (store-get store id :ids '("b" "c")
                                                                     :include '("embeddings")))))))))

(fiveam:test test-vector-store-image-matches-files
  "After every write, the writer's image, that of another open store and a fresh one agree, and
nothing in them is shared with the caller."
  (with-test-vector-store (store)
    (let* ((id (add-test-records store))
           (other (reopen-vector-store store))
           (document (map '(simple-array character (*)) #'identity "Delta")))
      (flet ((contents (store)
               (store-get store id :include '("documents" "metadatas" "embeddings")))
             (loaded-octets (store) (get-loaded-octets (find-store-collection store id))))
        (flet ((agree? ()
                 (let ((fresh (reopen-vector-store store)))
                   (and (equalp (contents store) (contents fresh))
                        (equalp (contents other) (contents fresh))
                        (= (loaded-octets store) (loaded-octets other) (loaded-octets fresh))))))
          (store-add store id '("d") :embeddings '((4.0 4.0)) :documents (list document)
                                     :metadatas '(((:ratio . 1/3) (:none . nil))))
          (setf (char document 0) #\X)
          (fiveam:is (agree?))
          (fiveam:is (equal '("Delta") (cdr (assoc :documents (store-get store id :ids '("d"))))))
          (store-delete other id :ids '("a" "d"))
          (fiveam:is (agree?))
          (store-add store id '("a") :embeddings '((8.0 8.0)))
          (store-add other id '("e") :embeddings '((9.0 9.0)))
          (fiveam:is (agree?))
          (fiveam:is (equal '("b" "c" "a" "e") (cdr (assoc :ids (contents store))))))))))

(fiveam:test test-vector-store-compact-strings
  "ASCII documents are kept as base strings, by the writer and by readers, and others as they are.
Filters, ids and rewriting treat both alike."
  (with-test-vector-store (store)
    (let* ((id (response-id (ensure-collection store "strings")))
           (ascii (format nil "Plain \"text\" \\ with~%~C and ~C" (code-char 0) (code-char 127)))
           (accented (format nil "Plain caf~C ~C" (code-char #xE9) (code-char #x1F600))))
      (store-add store id '("a" "b") :embeddings '((1.0) (2.0)) :documents (list ascii accented)
                                     :metadatas '(((:tone . "calm")) ((:tone . "calm"))))
      (mapc (lambda (store)
              (destructuring-bind (first second) (cdr (assoc :documents (store-get store id)))
                (fiveam:is (typep first 'simple-base-string))
                (fiveam:is (string= ascii first))
                (fiveam:is (string= accented second)))
              (flet ((ids (&rest arguments)
                       (cdr (assoc :ids (apply #'store-get store id arguments)))))
                (fiveam:is (equal '("a" "b") (ids :where '((:tone . "calm")))))
                (fiveam:is (equal '("a" "b") (ids :where-document '(("$regex" . "^Pl.in ")))))
                (fiveam:is (equal '("a") (ids :where-document '(("$contains" . "text")))))
                (fiveam:is (equal '("b") (ids :ids (list (coerce "b" 'simple-base-string)))))))
            (list store (reopen-vector-store store)))
      ;; What a store returned can be stored again.
      (let ((records (store-get store id)))
        (store-delete store id :ids '("a" "b"))
        (store-add store id (cdr (assoc :ids records)) :embeddings '((1.0) (2.0))
                                                       :documents (cdr (assoc :documents records))
                                                       :metadatas (cdr (assoc :metadatas records)))
        (fiveam:is (equalp records (store-get (reopen-vector-store store) id)))))))

(fiveam:test test-vector-store-ignores-uncommitted-tail
  "What a writer left behind when it died before committing is neither read nor in the way."
  (with-test-vector-store (store)
    (let* ((id (add-test-records store))
           (directory (merge-pathnames (format nil "~A/" id) (get-directory store))))
      (mapc (lambda (name)
              (with-open-file (stream (merge-pathnames name directory)
                                      :direction :output :if-exists :append
                                      :element-type '(unsigned-byte 8))
                (write-sequence (make-array 500 :element-type '(unsigned-byte 8)
                                                :initial-element 40)
                                stream)))
            '("records.log" "vectors.f32"))
      (let ((other (reopen-vector-store store)))
        (fiveam:is (= 3 (store-count other id)))
        (store-add other id '("d") :embeddings '((4.0 5.0)) :documents '("Delta")))
      (fiveam:is (equalp '(#(4.0 5.0))
                         (cdr (assoc :embeddings
                                     (store-get (reopen-vector-store store) id
                                                :ids '("d") :include '("embeddings")))))))))

(fiveam:test test-map-log-chunks
  "However small the chunks, a log yields the same entries, and each chunk ends between two."
  (with-test-vector-store (store)
    (let* ((id (add-test-records store))
           (path (merge-pathnames (format nil "~A/records.log" id) (get-directory store)))
           (end (read-vector-log-length path)))
      (flet ((chunks (chunk-octets start)
               (let ((chunks '()))
                 (map-log-chunks (lambda (entries end) (push (cons end entries) chunks))
                                 path start end :chunk-octets chunk-octets)
                 (nreverse chunks))))
        (let ((entries (rest (first (chunks end +vector-log-header-size+)))))
          (fiveam:is (= 4 (length entries)))
          (fiveam:is (every (lambda (chunk-octets)
                              (let ((chunks (chunks chunk-octets +vector-log-header-size+)))
                                (and (equal entries (mapcan (compose #'copy-list #'rest) chunks))
                                     (= end (first (lastcar chunks))))))
                            (iota end :start 1)))
          ;; Reading can resume where any chunk ended.
          (fiveam:is (every (lambda (chunk)
                              (equal (rest (member (lastcar chunk) entries :test #'equal))
                                     (mapcan (compose #'copy-list #'rest) (chunks 1 (first chunk)))))
                            (chunks 1 +vector-log-header-size+))))))))

(fiveam:test test-vector-store-reads-long-logs
  "A log of several chunks, one entry of which is longer than a chunk, reads back the same."
  (with-test-vector-store (store)
    (let* ((id (response-id (ensure-collection store "long")))
           (names (mapcar #'princ-to-string (iota 40)))
           (documents (mapcar (lambda (n)
                                (make-string (if (= n 20) (* 2 +vector-log-chunk-octets+) 60000)
                                             :initial-element (code-char (+ #xE0 n))))
                              (iota 40))))
      (store-add store id names :documents documents
                                :embeddings (mapcar #'list (iota 40)))
      (let ((records (store-get (reopen-vector-store store) id)))
        (fiveam:is (equal names (cdr (assoc :ids records))))
        (fiveam:is (every #'string= documents (cdr (assoc :documents records))))))))

(fiveam:test test-vector-store-scans-across-buffers
  "A scan longer than its buffer, with gaps, finds every row."
  (with-test-vector-store (store)
    (let* ((id (response-id (ensure-collection store "big")))
           (dimension 1000)
           (count 700)
           (names (mapcar #'princ-to-string (iota count))))
      (store-add store id names
                 :embeddings (mapcar (lambda (n) (make-array dimension :initial-element n))
                                     (iota count)))
      (store-delete store id :ids (subseq names 100 600))
      (fiveam:is (equal '(("650" "649" "651"))
                        (cdr (assoc :ids (store-query store id
                                                      (list (make-array dimension
                                                                        :initial-element 649.9))
                                                      :n-results 3)))))
      (fiveam:is (= 200 (length (first (cdr (assoc :ids (store-query
                                                         store id
                                                         (list (make-array dimension
                                                                           :initial-element 0))
                                                         :n-results 1000))))))))))

(fiveam:test test-vector-store-concurrent-writers
  "Threads writing through separate stores on one directory lose nothing."
  (with-test-vector-store (store)
    (let* ((id (response-id (ensure-collection store "shared")))
           (threads (mapcar
                     (lambda (writer)
                       (let ((own-store (reopen-vector-store store)))
                         (sb-thread:make-thread
                          (lambda ()
                            (mapc (lambda (n)
                                    (store-add own-store id (list (format nil "~D-~D" writer n))
                                               :embeddings (list (list writer n))))
                                  (iota 20))))))
                     (iota 4))))
      (mapc #'sb-thread:join-thread threads)
      (let ((records (store-get store id :include '("embeddings"))))
        (fiveam:is (= 80 (length (cdr (assoc :ids records)))))
        (fiveam:is (every (lambda (name embedding)
                            (string= name (format nil "~D-~D" (round (aref embedding 0))
                                                  (round (aref embedding 1)))))
                          (cdr (assoc :ids records))
                          (cdr (assoc :embeddings records))))))))

(fiveam:test test-metadata-filter-language
  "The where filters select what ChromaDB's do."
  (let ((metadata '(("entity" . "V") ("number" . 5) ("flag" . t))))
    (flet ((matches? (where) (and (funcall (compile-metadata-filter where) metadata) t)))
      (fiveam:is (matches? nil))
      (fiveam:is (matches? '((:entity . "V"))))
      (fiveam:is (not (matches? '((:entity . "W")))))
      (fiveam:is (matches? '((:flag . t))))
      (fiveam:is (matches? '((:number . (("$gte" . 5) ("$lt" . 6))))))
      (fiveam:is (not (matches? '((:entity . (("$gt" . 5)))))))
      (fiveam:is (matches? '((:absent . (("$ne" . 1))))))
      (fiveam:is (matches? '((:entity . (("$in" . ("U" "V")))))))
      (fiveam:is (not (matches? '((:entity . (("$nin" . #("U" "V"))))))))
      (fiveam:is (matches? '(("$or" . (((:entity . "W")) ((:number . 5)))))))
      (fiveam:is (not (matches? '(("$and" . (((:entity . "W")) ((:number . 5))))))))
      (fiveam:signals vector-store-error (matches? '((:entity . (("$like" . "V")))))))))

(fiveam:test test-document-filter-language
  "The where-document filters select what ChromaDB's do."
  (flet ((matches? (filter) (and (funcall (compile-document-filter filter) "Common Lisp") t)))
    (fiveam:is (matches? '(("$contains" . "Lisp"))))
    (fiveam:is (matches? '(("$not_contains" . "Python"))))
    (fiveam:is (matches? '(("$regex" . "^C.*p$"))))
    (fiveam:is (not (matches? '(("$and" . ((("$contains" . "Lisp")) (("$contains" . "x"))))))))
    (fiveam:is (not (funcall (compile-document-filter '(("$contains" . "x"))) nil)))))

(fiveam:test test-contains-substring
  "CONTAINS-SUBSTRING? agrees with SEARCH, whatever the types of the strings."
  (let ((texts (append '("" "a" "b" "aab" "aaab" "abab" "abac" "ababac" "abababac" "bbbbbbba")
                       (list (format nil "ab~Cab" (code-char #xE9))
                             (format nil "~Cc" (code-char #x1F600))))))
    (flet ((representations (text)
             (append (list (coerce text '(simple-array character (*)))
                           (make-array (length text) :element-type 'character :adjustable t
                                                     :fill-pointer t :initial-contents text))
                     (and (every (rcurry #'typep 'base-char) text)
                          (list (coerce text 'simple-base-string))))))
      (fiveam:is
       (every (lambda (document)
                (every (lambda (substring)
                         (every (lambda (document)
                                  (every (lambda (substring)
                                           (eq (and (search substring document) t)
                                               (funcall (substring-predicate substring) document)))
                                         (representations substring)))
                                (representations document)))
                       texts))
              texts)))))

(fiveam:test test-regex-predicate
  "Looking for a required string first does not change what a regular expression matches."
  (let ((documents (list "" "abc" "ABC" "xabcx" "ab" "abd" "abbbd" "a c" "a.c" "foobar" "FOObar" "fooBAR"
                         "foo bar" "cd" "abcd" "acd" "foofoo" (format nil "foo~%bar"))))
    (mapc (lambda (entry)
            (destructuring-bind (regex . substring) entry
              (fiveam:is (equal substring (required-substring (cl-ppcre:parse-string regex))) regex)
              (let ((predicate (regex-predicate regex)))
                (fiveam:is (every (lambda (document)
                                    (eq (and (cl-ppcre:scan regex document) t)
                                        (and (funcall predicate document) t)))
                                  documents)
                           regex))))
          '(("abc" . "abc") ("a\\.c" . "a.c") ("ab+d" . "a") ("foo\\s*bar" . "foo")
            ("ab{0}cd" . "cd") ("a(b|c)?d" . "a") ("^foo.bar$" . "foo") ("(?!foo)bar" . "bar")
            ("(?s)foo.bar" . "foo") ("(?x) a b c" . "abc")
            ("(?i)abc" . nil) ("foo(?i)bar" . nil) ("(?i:foo)bar" . nil) ("(a(?i)b)c" . nil)
            ("ab|cd" . nil) ("(foo)\\1" . nil) ("x*" . nil) ("" . nil))))
  (flet ((matches? (filter) (and (funcall (compile-document-filter filter) "Common Lisp") t)))
    (fiveam:is (matches? '(("$not_regex" . "Python"))))
    (fiveam:is (not (matches? '(("$not_regex" . "L.sp")))))
    (fiveam:is (not (matches? '(("$not_contains" . "Lisp")))))
    (fiveam:signals vector-store-error (matches? '(("$contains" . 5))))))

(fiveam:test test-import-vector-store
  "An import copies everything, and repeating it copies only what is new."
  (with-test-vector-store (source)
    (with-test-vector-store (target)
      (let ((id (add-test-records source))
            (stream (make-broadcast-stream)))
        (ensure-collection source "Empty")
        (fiveam:is (= 3 (import-vector-store! source target :batch-size 2 :stream stream)))
        (store-add source id '("d") :embeddings '((4.0 4.0)))
        (fiveam:is (= 1 (import-vector-store! source target :stream stream)))
        (fiveam:is (equal '("Empty" "V_Diary")
                          (mapcar (lambda (collection) (cdr (assoc :name collection)))
                                  (store-list-collections target))))
        (flet ((contents (store)
                 (store-get store "V_Diary" :include '("documents" "metadatas" "embeddings"))))
          (let ((*metadata-false-value* :false))
            (fiveam:is (equalp (contents source) (contents target)))))))))
