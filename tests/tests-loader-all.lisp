(require :asdf)

(sb-ext:disable-debugger)

(format t "~&running basic-editor GTK4/GUI tests~%~%")
(ql:quickload :basic-editor/tests :silent t)

(let ((ok1 (uiop:symbol-call :basic-editor-test :run-headless-suite)))
  (finish-output)

  (let ((ok2 (uiop:symbol-call :basic-editor-test :run-gui-suite)))
    (finish-output)

    (sb-ext:exit :code (if (and ok1 ok2) 0 1) :abort t)))
