;;; -*- Lisp -*-
;;; import.lisp - copies one vector store into another

(in-package "VECTOR-DB")

(define-condition vector-store-import-error (vector-store-error)
  ()
  (:documentation "Signaled when an import cannot go on. What was copied so far stays."))

(defun call-store-or-fail (operation store &rest arguments)
  "Returns the result of the STORE-* function OPERATION on STORE and ARGUMENTS. Signals an error when
it reports a failure through its second value, as the operations do."
  (cl:multiple-value-bind (result failure) (apply operation store arguments)
    (when failure
      (error 'vector-store-import-error
             :message (format nil "~(~A~) failed on ~A: ~(~A~). The log has the details."
                              operation (class-name (class-of store)) failure)))
    result))

(defun response-field (field response)
  "Returns the value of FIELD in a store's RESPONSE as a list."
  (coerce (cdr (assoc field response)) 'list))

(defun collection-record-ids (store collection-id &key (page-size 1000))
  "Returns the ids of all the records of the collection COLLECTION-ID of STORE."
  (let next ((offset 0) (pages '()))
    (let ((page (response-field :ids (call-store-or-fail #'store-get store collection-id
                                                         :limit page-size :offset offset
                                                         :include '("metadatas")))))
      (if (endp page)
          (apply #'append (nreverse pages))
          (next (+ offset (length page)) (cons page pages))))))

(defun missing-record-ids (source source-id target target-id)
  "Returns the ids that the collection SOURCE-ID of SOURCE has and the collection TARGET-ID of TARGET
lacks."
  (let ((present (make-hash-table :test 'equal)))
    (mapc (lambda (id) (setf (gethash id present) t)) (collection-record-ids target target-id))
    (remove-if (rcurry #'gethash present) (collection-record-ids source source-id))))

(defun collection-import-metadata (collection)
  "Returns the metadata to create a copy of COLLECTION, a response alist, with. ChromaDB reports the
distance in the collection's configuration and not always in its metadata."
  (let ((metadata (cdr (assoc :metadata collection)))
        (space (cdr (assoc :space (cdr (assoc :hnsw (cdr (assoc :configuration--json
                                                                collection))))))))
    (if (and space (string/= space "l2"))
        (acons "hnsw:space" space metadata)
        metadata)))

(defun import-records! (source source-id target target-id ids)
  "Copies the records called IDS from a collection of SOURCE to one of TARGET."
  (let* ((records (call-store-or-fail #'store-get source source-id
                                      :ids ids
                                      :include '("documents" "metadatas" "embeddings")))
         (found (response-field :ids records)))
    (unless (= (length found) (length ids))
      (error 'vector-store-import-error
             :message (format nil "Asked for ~D records and got ~D." (length ids) (length found))))
    (call-store-or-fail #'store-add target target-id found
                        :embeddings (response-field :embeddings records)
                        :documents (response-field :documents records)
                        :metadatas (response-field :metadatas records))))

(defun import-collection! (source collection target &key (batch-size 100))
  "Copies the records of COLLECTION, a response alist from SOURCE, that TARGET lacks into its
collection of the same name. Returns the number copied and the number TARGET then has."
  (let* ((source-id (cdr (assoc :id collection)))
         (target-id (cdr (assoc :id (call-store-or-fail
                                     #'store-create-collection target
                                     (cdr (assoc :name collection))
                                     :metadata (collection-import-metadata collection)
                                     :get-or-create t))))
         (missing (missing-record-ids source source-id target target-id)))
    (let next ((remaining missing))
      (unless (endp remaining)
        (let ((size (min batch-size (length remaining))))
          (import-records! source source-id target target-id (subseq remaining 0 size))
          (next (nthcdr size remaining)))))
    (values (length missing)
            (call-store-or-fail #'store-count target target-id))))

(defun import-vector-store! (source target &key (batch-size 100) (stream *standard-output*))
  "Copies every collection of the vector store SOURCE into TARGET, with ids, embeddings, documents
and metadata, reporting on STREAM. Records whose id TARGET already has are left alone, so an import
that was interrupted, or whose source has grown since, can simply be run again. Returns the total
number of records copied."
  (let (;; Timestamps in the metadata need more digits than a single float has.
        (*read-default-float-format* 'double-float)
        ;; Metadata must come out as it went in: false is not null.
        (*metadata-false-value* :false)
        (cl-json:*boolean-handler* (lambda (token) (cond ((string= token "true") t)
                                                          ((string= token "false") :false)))))
    (fold-left
     (lambda (total collection)
       (format stream "~&~A ... " (cdr (assoc :name collection)))
       (finish-output stream)
       (cl:multiple-value-bind (copied present)
           (import-collection! source collection target :batch-size batch-size)
         (format stream "~D copied, ~D in all~%" copied present)
         (finish-output stream)
         (+ total copied)))
     0
     (call-store-or-fail #'store-list-collections source))))
