;;; Special variables shared across src/ files.
;;; Defined here (and loaded first) so that files compiled before
;;; basic-editor.lisp see them as special, not undefined.

(in-package #:basic-editor)

(defparameter *environment* nil
  "Runtime environment: :testing during tests, :development in the GUI, NIL before main runs.")

(defparameter *basic-editor-model* nil
  "The current editor model instance, set by MAIN.")

(defparameter *boundary-kilobyte* (expt 2 10))
(defparameter *boundary-megabyte* (expt 2 20))
(defparameter *boundary-gigabyte* (expt 2 30))
