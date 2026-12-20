(require :asdf)

(sb-ext:disable-debugger)

(format t "~&running basic-editor headless tests~%~%")
(ql:quickload :basic-editor/tests :silent t)

(let ((ok (uiop:symbol-call :basic-editor-test :run-headless-suite)))
  (sb-ext:exit :code (if ok 0 1) :abort t))
