(in-package #:basic-editor)

(defparameter *environment* nil
  "Runtime environment: :testing during tests, :development in the GUI, NIL before main runs.")

(defparameter *basic-editor-model* nil
  "The current editor model instance, set by MAIN.")
