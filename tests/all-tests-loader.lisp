;;; all tests loader

;;; in this folder, run with:
;; cd Programming/Lisp/basic-editor/tests/
;; sbcl --load ./all-tests-loader.lisp

(ql:quickload :basic-editor/tests)

(in-package #:basic-editor-test)

(test-all)

(defun in-repl? ()
  (equalp (package-name
           (symbol-package
            (slot-value *standard-output* 'symbol)))
          "SWANK"))

(if (in-repl?)
    (warn "finished running the tests in REPL")
    (progn
      (format t "~&finished running the test in the terminal, quitting~%")
      (sb-ext:quit)))
