(ql:quickload :basic-editor/tests)

(in-package #:basic-editor-test)

(defun in-repl? ()
  (and (find-package :swank)
       (let ((s (find-symbol "*EMACS-CONNECTION*" :swank)))
         (and s (boundp s) (symbol-value s)))))

(unless (in-repl?)
  (sb-ext:disable-debugger))

(defparameter *last-test-result*
  (let ((headless-ok (fiveam:run! 'basic-editor-suite))
        (gui-ok (fiveam:run! 'basic-editor-gui-suite)))
    (and headless-ok gui-ok t)))

(if (in-repl?)
    (warn "finished running the tests in REPL")
    (let ((exit-code (if *last-test-result* 0 1)))
      (format t "~&finished running the test in the terminal (exit code ~D), quitting~%"
              exit-code)
      (sb-ext:exit :code exit-code)))
