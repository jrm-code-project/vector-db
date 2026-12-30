;;; -*- Lisp -*-

(defsystem "vector-db"
  :description "A persistent vector database in Common Lisp, with ChromaDB's filters and result shapes"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("alexandria" "cl-json" "cl-ppcre" "fold" "named-let" "uiop"
               (:feature (:and :x86-64 (:not :djos)) (:require "sb-simd")))
  :in-order-to ((test-op (test-op "vector-db/tests")))
  :components
  ((:module "src"
    :components
    ((:file "package")
     (:file "json-values"       :depends-on ("package"))
     (:file "vector-store"      :depends-on ("package"))
     (:file "vector-filter"     :depends-on ("package" "json-values" "vector-store"))
     (:file "lisp-vector-store" :depends-on ("package" "json-values" "vector-store" "vector-filter"))
     (:file "import"            :depends-on ("package" "vector-store"))))))

(defsystem "vector-db/tests"
  :description "FiveAM test suite for vector-db"
  :depends-on ("vector-db" "fiveam")
  :components ((:file "tests/tests"))
  :perform (test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call "FIVEAM" "RUN!" (uiop:find-symbol* "VECTOR-DB-SUITE" "VECTOR-DB"))
               (error "vector-db test suite failed."))))
