;;; -*- Lisp -*-
;;; Usage: sbcl --no-userinit --non-interactive --load run-tests.lisp     (exits 0 or 1)

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(push (uiop:pathname-directory-pathname *load-truename*) asdf:*central-registry*)
(ql:quickload "vector-db/tests")
(uiop:quit (if (fiveam:run! (find-symbol "VECTOR-DB-SUITE" "VECTOR-DB")) 0 1))
