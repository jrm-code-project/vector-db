;;; -*- Lisp -*-

(defpackage "VECTOR-DB"
  (:documentation "A persistent vector database: named collections of embeddings, each with a document and metadata.")
  (:shadowing-import-from "NAMED-LET" "LET")
  (:import-from "FOLD" "FOLD-LEFT")
  (:use "ALEXANDRIA" "CL")
  (:export "VECTOR-STORE"
           "VECTOR-STORE-ERROR"
           "VECTOR-STORE-ERROR-MESSAGE"
           ;; The protocol
           "STORE-ALIVE?"
           "STORE-LIST-COLLECTIONS"
           "STORE-GET-COLLECTION"
           "STORE-CREATE-COLLECTION"
           "STORE-DELETE-COLLECTION"
           "STORE-COUNT"
           "STORE-ADD"
           "STORE-GET"
           "STORE-QUERY"
           "STORE-DELETE"
           "ENSURE-COLLECTION"
           ;; The store in files
           "LISP-VECTOR-STORE"
           "MAKE-LISP-VECTOR-STORE"
           "GET-DIRECTORY"
           ;; Copying between stores
           "IMPORT-VECTOR-STORE!"
           "VECTOR-STORE-IMPORT-ERROR"
           ;; Configuration
           "*EMBEDDING-FUNCTION*"
           "*LOG-FUNCTION*"
           "*METADATA-FALSE-VALUE*"
           "*VECTOR-STORE-LOCK-TIMEOUT*"
           "*VECTOR-STORE-STALE-LOCK-AGE*"))
