(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor-test)

;;; Known-bug tests ============================================================
;;;
;;; Every test in this file FAILS against the current code on purpose. Each one
;;; pins down a bug found while reviewing src/. When a test goes green, the bug
;;; is fixed; the tests can then be moved into the normal headless suite.
;;;
;;; This file relies on helpers from basic-editor-headless-tests.lisp
;;; (with-fresh-editor, with-fixture prepare-text / prepare-text-no-window,
;;; %send-key, %send-return, %send-ctrl, file-*-fname), so it must be loaded
;;; after that file.

(def-suite basic-editor-known-bugs
  :description "Tests that currently fail and describe bugs still to be fixed"
  :in basic-editor-suite)

(in-suite basic-editor-known-bugs)

;;; ---------------------------------------------------------------------------
;;; 1. Wrapped layout (calculate-chars) disagrees with the text structure
;;;    (sample-text-stats) when a line is an exact multiple of the wrap column.

(defun %layout-vs-structure-mismatches (model)
  "Compare the row each character is DRAWN on (calculate-chars) with the row the
model assigns to that position (text-structure, via move-cursor-to-position).
Return a list of plists, one per disagreeing character."
  (let ((layout (be::calculate-chars model 700 400)))
    (loop for ch in (getf layout :chars)
          for pos = (be::pos ch)
          for model-row = (progn (be::move-cursor-to-position model pos)
                                 (be::row (be::cursor model)))
          unless (= (be::row ch) model-row)
            collect (list :pos pos
                          :char (be::bchar ch)
                          :drawn-row (be::row ch)
                          :model-row model-row))))

(test wrapped-layout-rows-match-text-structure-rows
  "In :wrap mode every character is drawn on the same row the text structure
assigns it, including lines whose length is exactly 1x or 2x the wrap column."
  (with-fresh-editor (:width 710 :height 420)
    (dolist (text (list (format nil "abcde~%xyz")              ; line = 1 x wrap
                        (format nil "abcdefghij~%xyz")         ; line = 2 x wrap
                        (format nil "ab~%abcde~%xyz~%")        ; exact line in the middle
                        (format nil "abcdef~%xyz")))           ; control: not a multiple
      (setf (be::text model) (sy:rope text)
            (be::text-wrap model) :wrap
            (be::wrap-at-column model) 5)
      (be::reload-text-structure model)
      (let ((mismatches (%layout-vs-structure-mismatches model)))
        (is (null mismatches)
            "layout and text-structure rows disagree for ~S: ~S"
            text mismatches)))))

;;; ---------------------------------------------------------------------------
;;; 2. Pressing Return at the very end of the buffer leaves the cursor on the
;;;    old row (the text structure has no row for the empty last line).

(test return-at-end-of-buffer-moves-cursor-to-a-new-row
  "Typing a character then Return at the end of the buffer puts the cursor at
the start of a new, empty row (L2:C1), and typing continues on that row."
  (with-fresh-editor (:width 710 :height 420)
    (%send-key experimental-window "a" "a" 38 nil)
    (%send-return experimental-window)
    (is (string= (format nil "a~%") (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))
    (is (search "L2:C1" (be::format-status-line model)))

    (%send-key experimental-window "b" "b" 56 nil)
    (is (string= (format nil "a~%b") (be::%text->string (be::text model))))
    (is (= 1 (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))))

;;; ---------------------------------------------------------------------------
;;; 3. Ctrl-J inserts a newline (which already moves the cursor to the new line)
;;;    and then moves down and home again, skipping a line.

(test ctrl-j-inserts-newline-and-lands-at-start-of-the-new-line
  "Ctrl-J in the middle of a document behaves like Return: the cursor ends at
column 0 of the line created by the split, not one line further down."
  (with-fresh-editor (:width 710 :height 420)
    (be::insert-string-at-cursor model (format nil "abc~%def"))
    (be::move-cursor-to-position model 1)
    (%send-ctrl experimental-window "j" 44)
    (is (string= (format nil "a~%bc~%def") (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

;;; ---------------------------------------------------------------------------
;;; 4. valid-cursor-position rejects the end-of-text position on a last row
;;;    that has no trailing newline, although the cursor can reach it.

(test valid-cursor-position-accepts-end-of-text-without-trailing-newline
  "On a last row without a newline, the column just past the final character is
a valid cursor position (it is where typing appends); one further is not."
  (with-fixture prepare-text-no-window ("abc")
    (is (eq t (be::valid-cursor-position model 0 0)))
    (is (eq t (be::valid-cursor-position model 0 3)))
    (is (null (be::valid-cursor-position model 0 4)))))

(test valid-cursor-position-end-of-text-on-last-of-several-rows
  "Same rule on the last row of a multi-row text whose final row has no newline;
earlier rows keep accepting the column of their newline."
  (with-fixture prepare-text-no-window ((format nil "ab~%cd"))
    (is (eq t (be::valid-cursor-position model 0 2)))   ; on the newline
    (is (eq t (be::valid-cursor-position model 1 2)))   ; end of text
    (is (null (be::valid-cursor-position model 1 3)))))

(test every-position-the-cursor-can-reach-is-valid
  "After End on a one-character file without a newline, the cursor sits at
col 1; valid-cursor-position must agree that this position is valid."
  (with-fixture prepare-text ((file-single-line-one-character-no-newline-fname))
    (%send-key experimental-window "" "End" 115)
    (is (= 1 (be::col (be::cursor model))))
    (is (eq t (be::valid-cursor-position model
                                         (be::row (be::cursor model))
                                         (be::col (be::cursor model)))))))
