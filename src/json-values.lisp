;;; -*- Lisp -*-
;;; json-values.lisp - metadata and filters as JSON values

(in-package "VECTOR-DB")

;;; Callers write objects as alists or hash tables, with keys that are strings or keywords in
;;; CL-JSON's spelling: :ENTRY--NUMBER is "entry_number", and :ENTRY-NUMBER is "entryNumber".

(defun json-key-string (key)
  "Converts a Lisp key to the JSON field name to emit."
  (typecase key
    (string key)
    (symbol
     (let* ((groups (cl-ppcre:split "--" (string-downcase (symbol-name key))))
            (normalized-groups
              (mapcar (lambda (group)
                        (let ((parts (cl-ppcre:split "-" group)))
                          (if (null parts)
                              ""
                              (with-output-to-string (s)
                                (write-string (or (car parts) "") s)
                                (dolist (part (cdr parts))
                                  (when (> (length part) 0)
                                    (write-string (string-capitalize part) s)))))))
                      groups)))
       (format nil "~{~A~^_~}" normalized-groups)))
    (t (princ-to-string key))))

(defun json-object-alist-p (value)
  "Returns true when VALUE is an alist-style JSON object."
  (and (listp value)
       (every (lambda (entry)
                (and (consp entry)
                     (not (consp (car entry)))
                     (or (symbolp (car entry))
                         (stringp (car entry)))))
              value)))

(defun json-encodable-value (value)
  "Converts VALUE into a shape that cl-json will emit with JSON object semantics."
  (cond
    ((null value) nil)
    ((stringp value) value)
    ((vectorp value) (map 'vector #'json-encodable-value value))
    ((hash-table-p value)
     (let ((result (make-hash-table :test 'equal)))
       (maphash (lambda (key nested-value)
                  (setf (gethash (json-key-string key) result)
                        (json-encodable-value nested-value)))
                value)
       result))
    ((json-object-alist-p value)
     (let ((result (make-hash-table :test 'equal)))
       (dolist (entry value result)
         (setf (gethash (json-key-string (car entry)) result)
               (json-encodable-value (cdr entry))))))
    ((listp value)
     (mapcar #'json-encodable-value value))
    (t value)))
