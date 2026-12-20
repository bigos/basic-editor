(defpackage #:basic-editor-test
  (:use #:cl
        #:basic-editor
        #:fiveam)
  (:local-nicknames (#:be #:basic-editor)
                    (#:sy #:sycamore))
  (:export #:run!
           #:run-suite
           #:run-headless-suite
           #:run-gui-suite
           #:basic-editor-suite
           #:basic-editor-gui-suite))
