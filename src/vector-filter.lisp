;;; -*- Lisp -*-
;;; vector-filter.lisp - metadata and document filters in ChromaDB's filter language

(in-package "VECTOR-DB")

;;; A filter is a JSON-style object (an alist or hash table; see JSON-ENCODABLE-VALUE). It is
;;; compiled once into a predicate, which is then applied to every candidate record.
;;;
;;;   where:           {"entity": "V"}   {"entry_number": {"$gte": 10}}   {"$and": [...]}
;;;   where-document:  {"$contains": "Lisp"}   {"$or": [...]}

(defun filter-entries (filter)
  "Returns FILTER, a JSON-style object, as an alist from string keys to values."
  (let ((object (json-encodable-value filter)))
    (unless (hash-table-p object)
      (signal-vector-store-error "A filter must be an object, not ~S." filter))
    (hash-table-alist object)))

(defun filter-operand-list (operator operand)
  "Returns OPERAND, the JSON array given to OPERATOR, as a list."
  (when (or (stringp operand) (not (typep operand 'sequence)))
    (signal-vector-store-error "~A needs a list, not ~S." operator operand))
  (coerce operand 'list))

(defun every-predicate (predicates)
  "Returns a predicate that is true of what satisfies all of PREDICATES."
  (lambda (candidate)
    (every (lambda (predicate) (funcall predicate candidate)) predicates)))

(defun some-predicate (predicates)
  "Returns a predicate that is true of what satisfies at least one of PREDICATES."
  (lambda (candidate)
    (some (lambda (predicate) (funcall predicate candidate)) predicates)))

(defun metadata-value= (left right)
  "Returns true when the metadata scalars LEFT and RIGHT are equal."
  (cond ((and (numberp left) (numberp right)) (= left right))
        ((and (stringp left) (stringp right)) (string= left right))
        (t (eq left right))))

(defun compile-ordering-operator (compare operand)
  "Returns a predicate on a metadata value that is true when it is a number and COMPARE holds
between it and OPERAND."
  (unless (realp operand)
    (signal-vector-store-error "An ordering filter needs a number, not ~S." operand))
  (lambda (value)
    (and (realp value) (funcall compare value operand))))

(defun compile-metadata-operator (operator operand)
  "Returns the predicate on a metadata value that OPERATOR (such as \"$gte\") and OPERAND denote.
The value is NIL for a record without the key, which therefore satisfies $ne and $nin."
  (flet ((operator? (name) (string= operator name)))
    (cond ((operator? "$eq") (rcurry #'metadata-value= operand))
          ((operator? "$ne") (complement (rcurry #'metadata-value= operand)))
          ((operator? "$gt") (compile-ordering-operator #'> operand))
          ((operator? "$gte") (compile-ordering-operator #'>= operand))
          ((operator? "$lt") (compile-ordering-operator #'< operand))
          ((operator? "$lte") (compile-ordering-operator #'<= operand))
          ((operator? "$in")
           (rcurry #'member (filter-operand-list operator operand) :test #'metadata-value=))
          ((operator? "$nin")
           (complement (rcurry #'member (filter-operand-list operator operand)
                               :test #'metadata-value=)))
          (t (signal-vector-store-error "Unknown metadata filter operator ~S." operator)))))

(defun compile-metadata-condition (key condition)
  "Returns the predicate on a metadata alist for one KEY of a where filter. CONDITION is the value
KEY must equal, or an object of operators."
  (let ((value-predicate
          (if (hash-table-p condition)
              (every-predicate (mapcar (lambda (entry)
                                         (compile-metadata-operator (car entry) (cdr entry)))
                                       (hash-table-alist condition)))
              (compile-metadata-operator "$eq" condition))))
    (lambda (metadata)
      (funcall value-predicate (cdr (assoc key metadata :test #'string=))))))

(defun compile-metadata-filter (where)
  "Returns the predicate on a metadata alist, whose keys are strings, that the filter WHERE denotes.
NIL denotes no restriction."
  (every-predicate
   (and where
        (mapcar (lambda (entry)
                  (destructuring-bind (key . condition) entry
                    (cond ((string= key "$and")
                           (every-predicate (mapcar #'compile-metadata-filter
                                                    (filter-operand-list key condition))))
                          ((string= key "$or")
                           (some-predicate (mapcar #'compile-metadata-filter
                                                   (filter-operand-list key condition))))
                          (t (compile-metadata-condition key condition)))))
                (filter-entries where)))))

(defun compile-document-operator (operator operand)
  "Returns the predicate on a document string that OPERATOR and OPERAND denote."
  (flet ((operator? (name) (string= operator name)))
    (cond ((operator? "$contains") (lambda (document) (search operand document)))
          ((operator? "$not_contains") (lambda (document) (not (search operand document))))
          ((operator? "$regex") (curry #'cl-ppcre:scan (cl-ppcre:create-scanner operand)))
          ((operator? "$not_regex")
           (complement (curry #'cl-ppcre:scan (cl-ppcre:create-scanner operand))))
          ((operator? "$and")
           (every-predicate (mapcar #'compile-document-filter
                                    (filter-operand-list operator operand))))
          ((operator? "$or")
           (some-predicate (mapcar #'compile-document-filter
                                   (filter-operand-list operator operand))))
          (t (signal-vector-store-error "Unknown document filter operator ~S." operator)))))

(defun compile-document-filter (where-document)
  "Returns the predicate on a document, a string or NIL, that the filter WHERE-DOCUMENT denotes. NIL
denotes no restriction."
  (let ((predicate (every-predicate
                    (and where-document
                         (mapcar (lambda (entry)
                                   (compile-document-operator (car entry) (cdr entry)))
                                 (filter-entries where-document))))))
    (lambda (document)
      (funcall predicate (or document "")))))
