;;; -*- Lisp -*-
;;; vector-store.lisp - the protocol every vector store implements

(in-package "VECTOR-DB")

;;; A vector store holds named collections of records. A record is an id, an embedding vector, a
;;; document and a flat metadata object. Callers know it only through the STORE-* generic functions
;;; below. LISP-VECTOR-STORE (lisp-vector-store.lisp) implements them; other systems may subclass
;;; VECTOR-STORE too, as "chatbot/chromadb" does for a ChromaDB server.
;;;
;;; Results have the shape of a ChromaDB response decoded by CL-JSON: alists whose keys are
;;; keywords such as :IDS and :DOCUMENTS, with "entry_number" becoming :ENTRY--NUMBER.

(defclass vector-store ()
  ()
  (:documentation "Abstract base class of the vector stores."))

(defun write-log-entry (message context)
  "Writes MESSAGE and the alist CONTEXT to *ERROR-OUTPUT*."
  (format *error-output* "~&[VECTOR-DB] ~A~%~:{  ~A: ~A~%~}" message
          (mapcar (lambda (entry) (list (car entry) (cdr entry))) context))
  (finish-output *error-output*))

(defvar *log-function* #'write-log-entry
  "Called with a message and an alist of details for each warning: a failed operation, or a stale
lock removed.")

(defvar *embedding-function* nil
  "The function from a document, a string, to its embedding that STORE-ADD uses for documents that
come without one. While it is NIL, such documents are an error.")

(define-condition vector-store-error (error)
  ((message :initarg :message :reader vector-store-error-message))
  (:report (lambda (condition stream)
             (write-string (vector-store-error-message condition) stream)))
  (:documentation "Signaled inside a vector store when it cannot carry out a request."))

(defun signal-vector-store-error (control &rest arguments)
  "Signals a VECTOR-STORE-ERROR whose message is CONTROL formatted with ARGUMENTS."
  (error 'vector-store-error :message (apply #'format nil control arguments)))

(defun call-with-vector-store-errors-logged (operation thunk)
  "Returns the values of THUNK. When it signals an error, logs it against OPERATION and returns
(values nil :error), so that a failing store costs its caller the records and nothing more."
  (handler-case (funcall thunk)
    (error (condition)
      (funcall *log-function* "Vector store request failed"
               `(("operation" . ,(string-downcase (symbol-name operation)))
                 ("error" . ,(princ-to-string condition))))
      (values nil :error))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun required-store-parameters (lambda-list)
    "Returns the required parameters of LAMBDA-LIST after the first, which is the store."
    (rest (subseq lambda-list 0 (position '&key lambda-list)))))

(defmacro define-store-operation (name lambda-list documentation)
  "Defines the generic function NAME, one operation of the VECTOR-STORE protocol. Errors are logged
and become (values nil :error); see CALL-WITH-VECTOR-STORE-ERRORS-LOGGED."
  `(defgeneric ,name ,lambda-list
     (:documentation ,documentation)
     (:method :around ((store vector-store) ,@(mapcar (lambda (parameter) (declare (ignore parameter))
                                                        (gensym "ARGUMENT"))
                                                      (required-store-parameters lambda-list))
                       &key &allow-other-keys)
       (call-with-vector-store-errors-logged ',name (lambda () (call-next-method))))))

(define-store-operation store-alive? (store &key)
  "Returns true when STORE can take requests.")

(define-store-operation store-list-collections (store &key)
  "Returns a list of the collections in STORE, each an alist with at least :ID, :NAME, :METADATA and
:DIMENSION.")

(define-store-operation store-get-collection (store name &key)
  "Returns the alist describing the collection called NAME, or NIL when STORE has none.")

(define-store-operation store-create-collection (store name &key metadata get-or-create)
  "Creates the collection NAME with METADATA (an alist or hash table) and returns its alist. When it
exists already, returns the existing one if GET-OR-CREATE is true and fails otherwise. The metadata
entry \"hnsw:space\" selects the distance: \"l2\" (squared Euclidean, the default), \"cosine\" or \"ip\".")

(define-store-operation store-delete-collection (store name &key)
  "Deletes the collection NAME and its records. Returns T, or NIL when there is no such collection.")

(define-store-operation store-count (store collection-id &key)
  "Returns the number of records in the collection COLLECTION-ID.")

(define-store-operation store-add (store collection-id ids &key embeddings metadatas documents)
  "Adds one record per element of IDS, a list of strings, to the collection COLLECTION-ID. EMBEDDINGS,
METADATAS and DOCUMENTS are lists parallel to IDS. Without EMBEDDINGS, each document is embedded with
*EMBEDDING-FUNCTION*. An id the collection already has is skipped, not overwritten.")

(define-store-operation store-get
    (store collection-id &key ids where where-document limit offset include)
  "Returns the records of the collection COLLECTION-ID that have one of IDS and satisfy the metadata
filter WHERE and the document filter WHERE-DOCUMENT; each of the three is optional. INCLUDE lists the
fields wanted besides the ids, by default (\"documents\" \"metadatas\"); \"embeddings\" is the third.")

(define-store-operation store-query
    (store collection-id query-embeddings &key n-results where where-document include)
  "Returns, for each of the QUERY-EMBEDDINGS, the N-RESULTS (default 10) nearest records of the
collection COLLECTION-ID, nearest first, among those satisfying WHERE and WHERE-DOCUMENT. Each field
of the result holds one list per query. INCLUDE defaults to (\"documents\" \"metadatas\" \"distances\").")

(define-store-operation store-delete (store collection-id &key ids where where-document)
  "Deletes the records of the collection COLLECTION-ID that STORE-GET would return for the same
arguments. At least one of IDS, WHERE and WHERE-DOCUMENT is required.")

(defvar *metadata-false-value* nil
  "What stands for JSON's false in the metadata that a store returns. The default, NIL, is CL-JSON's,
which cannot be told from null; whoever writes the metadata back binds this to :FALSE.")

(defun ensure-collection (store name)
  "Returns the alist describing the collection NAME of STORE, creating the collection if need be."
  (or (store-get-collection store name)
      (store-create-collection store name :get-or-create t)))

(defun resolve-record-embeddings (embeddings documents)
  "Returns EMBEDDINGS as a list of vectors, or else an embedding generated for each of DOCUMENTS."
  (cond (embeddings (mapcar (rcurry #'coerce 'vector) embeddings))
        ((null documents) '())
        (*embedding-function* (mapcar *embedding-function* documents))
        (t (signal-vector-store-error
            "Documents without embeddings need an *EMBEDDING-FUNCTION*."))))
