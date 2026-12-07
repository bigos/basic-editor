(defpackage #:basic-editor-system
  (:use #:cl #:asdf))

(in-package #:basic-editor-system)

(defsystem "basic-editor"
  :version "0.0.1"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :depends-on (#:clops-gui
               #:sycamore
               #:serapeum
               #:cl-gtk4 #:cl-gdk4 #:cl-glib #:cl-cairo2
               #:defclass-std)
  :pathname "src/"
  :serial t
  :components ((:file "packages")
               (:file "classes")
               (:file "cursor")
               (:file "drawing")
               (:file "file-selectors")
               (:file "events")
               (:file "key-handling")
               (:file "basic-editor"))
  :description "Basic editor for clops-gui")

(defsystem "basic-editor/tests"
  :depends-on ("basic-editor" "fiveam")
  :pathname "tests/"
  :serial t
  :components ((:file "packages")
               (:file "basic-editor-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :fiveam :run-all-tests)))
