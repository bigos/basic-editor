;;; all tests loader

;;; run from tests/ or anywhere else via run-tests.sh:
;; cd Programming/Lisp/basic-editor/tests/
;; sbcl --load ./all-tests-loader.lisp

(ql:quickload :basic-editor/tests)

(in-package #:basic-editor-test)

(defparameter *last-test-result* (run-suite))

(defun in-repl? ()
  (and (find-package :swank)
       (let ((s (find-symbol "*EMACS-CONNECTION*" :swank)))
         (and s (boundp s) (symbol-value s)))))

(if (in-repl?)
    (warn "finished running the tests in REPL")
    (let ((exit-code (if *last-test-result* 0 1)))
      (format t "~&finished running the test in the terminal (exit code ~D), quitting~%"
              exit-code)
      (sb-ext:quit :unix-status exit-code)))
