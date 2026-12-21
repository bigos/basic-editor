(defsystem "basic-editor"
  :version "0.0.1"
  :author "Jacek Podkanski <https://github.com/bigos>"
  :license "PUBLIC DOMAIN"
  :homepage "https://github.com/bigos/basic-editor"
  :depends-on (#:clops-gui
               #:sycamore
               #:serapeum
               #:cl-glib
               #:cl-cairo2
               #:defclass-std)
  :pathname "src/"
  :serial t
  :components ((:file "packages")
               (:file "specials")
               (:file "classes")
               (:file "host-ops")
               (:file "gtk-adapter")
               (:file "cursor")
               (:file "drawing")
               (:file "file-selectors")
               (:file "events")
               (:file "key-handling")
               (:file "basic-editor"))
  :in-order-to ((test-op (test-op "basic-editor/tests")))
  :description "Basic editor for clops-gui")

(defsystem "basic-editor/tests"
  :description "Tests for basic-editor"
  :depends-on (#:basic-editor #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:module "example_texts"
                 :components
                 ((:static-file "single_line_empty.txt")
                  (:static-file "single_line_long.txt")
                  (:static-file "single_line_one_character_no_newline.txt")
                  (:static-file "single_line_one_character_with_newline.txt")
                  (:static-file "single_line_one_character_two_newlines.txt")
                  (:static-file "single_line.txt")
                  (:static-file "three_lines_long.txt")
                  (:static-file "three_lines_no_last_newline.txt")
                  (:static-file "three_lines.txt")))
               (:file "packages")
               (:file "basic-editor-headless-tests")
               (:file "basic-editor-known-bugs-tests")   ; <- new
               (:file "basic-editor-gui-tests"))
  :perform (test-op (op c)
            (unless (uiop:symbol-call :basic-editor-test '#:run-suite)
              (error "basic-editor tests failed"))))
