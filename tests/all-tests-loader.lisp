(require :asdf)

(sb-ext:disable-debugger)

(format t "~&running basic-editor GTK4/GUI tests~%~%")
(ql:quickload :basic-editor/tests :silent t)

(let ((ok (uiop:symbol-call :basic-editor-test :run-headless-suite)))
  (finish-output))

(let ((ok (uiop:symbol-call :basic-editor-test :run-gui-suite)))
  (finish-output))
