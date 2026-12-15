(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor-test)

;(setf 5am:*on-error* :debug)

(defun run-suite ()
  "Run the top-level editor suite."
  (fiveam:run! 'basic-editor-suite))

(defun snapshot (experimental-window &optional log)
  (unless (eq be::*environment* :testing)
    (gui-drawing:simulate-draw-func experimental-window log)))

(defun %file-uri (fname)
  "Format FNAME as a file:// URI string."
  (format nil "file://~A" (namestring fname)))

(defun load-file-and-model (fname)
  (let ((experimental-window (main :testing t))
        (world (boxes:make-node-down 0 0 600 400 "#cccccc88"))
        (model be::*basic-editor-model*))
    (process-event experimental-window :resize '(710 250))
    (be::new-file model)
    (be::open-file (cons :selected (%file-uri fname)))
    (setf (be::world model) world)
    (be::adding-children model)
    (list :model model :experimental-window experimental-window)))

(defun char-kids (model)
  (loop for ch in (be::model-characters model)
        when (typep ch 'be::basic-editor-character)
          collect ch))

(defun %example-text-path (filename)
  "Resolve FILENAME under the example_texts static module of :basic-editor/tests.
   Signals a clear error if the system or static file component cannot be found."
  (let* ((system (asdf:find-system :basic-editor/tests nil))
         (component (and system
                         (asdf:find-component system (list "example_texts" filename)))))
    (unless system
      (error "Cannot find ASDF system :basic-editor/tests"))
    (unless component
      (error "Cannot find static-file component ~S in example_texts of :basic-editor/tests"
             filename))
    (asdf:component-pathname component)))

(defun example-text-content (filename)
  "Read the string contents of static fixture FILENAME under example_texts."
  (alexandria:read-file-into-string (%example-text-path filename)))

(defun file-single-line-fname ()
  (%example-text-path "single_line.txt"))

(defun file-single-line-content ()
  (example-text-content "single_line.txt"))

(defun file-single-line-long-fname ()
  (%example-text-path "single_line_long.txt"))

(defun file-three-lines-fname ()
  (%example-text-path "three_lines.txt"))

(defun file-three-lines-long-fname ()
  (%example-text-path "three_lines_long.txt"))

(defun file-three-lines-no-last-newline-fname ()
  (%example-text-path "three-lines_no_last_newline.txt"))

(defun file-three-lines-content ()
  (example-text-content "three_lines.txt"))

(defun file-single-line-empty-fname ()
  (%example-text-path "single_line_empty.txt"))

(defun file-single-line-empty-content ()
  (example-text-content "single_line_empty.txt"))

(defun file-single-line-one-character-no-newline-fname ()
  (%example-text-path "single_line_one_character_no_newline.txt"))

(defun file-single-line-one-character-no-newline-content ()
  (example-text-content "single_line_one_character_no_newline.txt"))

(defun file-single-line-one-character-with-newline-fname ()
  (%example-text-path "single_line_one_character_with_newline.txt"))

(defun file-single-line-one-character-with-newline-content ()
  (example-text-content "single_line_one_character_with_newline.txt"))

;;; ================= fixtures =================================================
(def-fixture prepare-text (fpath)
  (let* ((d (load-file-and-model fpath))
         (model (getf d :model))
         (experimental-window (getf d :experimental-window))
         (loaded-text (sycamore:rope-string (be::text model))))
    (&body)))

(def-fixture prepare-text-no-window (text)
  (let* ((model (make-instance 'be::basic-editor-model)))
    (setf (be::text model) text)
    (setf (be::world model) (boxes:make-node-down 0 0 600 400 "#cccccc88"))
    (be::reload-text-structure model)
    (&body)))

;;; ============= suites ================================================
(def-suite basic-editor-suite
  :description "Suite to hold other suites and tests")

(def-suite equality
  :description "Suite to test if 2 and 2 is 4"
  :in basic-editor-suite)

(def-suite basic-editor-resizing
  :description "Suite for resizing"
  :in basic-editor-suite)

(def-suite basic-editor-cursor-validation
  :description "Suite for cursor validation"
  :in basic-editor-suite)

(def-suite basic-editor-text
  :description "Suite for text"
  :in basic-editor-suite)

(def-suite basic-editor-text-scrolling
  :description "Suite for text scrolling"
  :in basic-editor-text)

(def-suite basic-editor-text-first-line-left
  :description "Suite for text scrolling of first line"
  :in basic-editor-text)

(def-suite basic-editor-text-last-line-right
  :description "Suite for text scrolling of last line"
  :in basic-editor-text)

(def-suite basic-editor-text-pressing-enter
  :description "Suite for testing Enter"
  :in basic-editor-text)

(def-suite basic-editor-backend
  :description "Suite for GUI backend protocol and adapters"
  :in basic-editor-suite)

(in-suite equality)

(test test-equality
  "test some equalities"
  (is (= 2 2))
  (is (= 4 (* 2 2)))
  (let ((expected 3)
        (got 3))
    (is (= expected got))))

(in-suite basic-editor-resizing)

(test resize-and-calculate-chars-agree-on-wrap-column
      "Resizing computes wrap-at-column from the new window width (not the stale
  previous container width), matching what calculate-chars computes next draw."
      (with-fixture prepare-text ((file-single-line-long-fname))
        ;; For w=710: container-width = (max 20 (- 710 40)) = 670.
        ;; (floor 670 10) = 67; :wrap subtracts 3 => 64.
        (process-event experimental-window :resize '(710 250))
        (let ((after-resize (be::wrap-at-column model)))
          (is (integerp after-resize))
          (is (plusp after-resize))
          (is (= 64 after-resize)))
        ;; Narrow: w=50 => container-width = (max 20 10) = 20;
        ;; (floor 20 10) = 2; :wrap 2-3 = -1; (max 1 -1) = 1.
        (process-event experimental-window :resize '(50 200))
        (is (= 1 (be::wrap-at-column model)))
        ;; calculate-chars with the same 20px container agrees.
        (be::calculate-chars model 20 200)
        (is (= 1 (be::wrap-at-column model)))))

(test first-resizing
  "test resizing"
  (let ((experimental-window (main :testing t)))
    (is (null (be::width experimental-window)))
    (is (null (be::height experimental-window)))
    (process-event experimental-window :resize '(110 120))
    (is (= 110 (be::width experimental-window)))
    (is (= 120 (be::height experimental-window)))
    (process-event experimental-window :resize '(370 750))
    (is (= 370 (be::width experimental-window)))
    (is (= 750 (be::height experimental-window)))
    (process-event experimental-window :resize '(700 500))
    (is (= 700 (be::width experimental-window)))
    (is (= 500 (be::height experimental-window)))))

(in-suite basic-editor-text-scrolling)

(test first-scrolling
  "test scrolling across lines and columns with long lines"
  (let ((experimental-window (main :testing t))
        (model be::*basic-editor-model*)
        (world (boxes:make-node-down 0 0 600 400 "#cccccc88"))
        (fname (file-three-lines-long-fname)))
    (setf (be::world model) world)
    (be::new-file model)
    (be::open-file (cons :selected (%file-uri fname)))
    (be::adding-children model)

    (process-event experimental-window :resize '(710 420))
    (is (= 710 (be::width experimental-window)))
    (is (= 420 (be::height experimental-window)))
    (is (= 0 (be::first-line (be::view-port model))))
    (is (= 0 (be::first-column (be::view-port model))))
    (is (eq 'boxes:node-down (type-of (be::world model))))

    (is (eq #\d (be::bchar (nth 5 (char-kids model)))))
    (is (= 5 (be::col (nth 5 (char-kids model)))))
    (is (= 0 (be::row (nth 5 (char-kids model)))))

    (snapshot experimental-window "resize 710 420")

    (process-event experimental-window :key-pressed '("n" "n" 57 (:ctrl)))
    (is (= 1 (be::first-line (be::view-port model))))
    (is (= 0 (be::first-column (be::view-port model))))
    (is (= 1 (be::row (nth 5 (char-kids model)))))

    (process-event experimental-window :key-pressed '("n" "n" 57 (:ctrl)))
    (is (= 2 (be::first-line (be::view-port model))))
    (is (= 0 (be::first-column (be::view-port model))))
    (is (= 2 (be::row (nth 5 (char-kids model)))))

    (process-event experimental-window :key-pressed '("p" "p" 33 (:ctrl)))
    (is (= 1 (be::first-line (be::view-port model))))
    (is (= 0 (be::first-column (be::view-port model))))
    (is (= 1 (be::row (nth 5 (char-kids model)))))

    (process-event experimental-window :key-pressed '("f" "f" 41 (:ctrl)))
    (is (= 1 (be::first-line (be::view-port model))))
    (is (= 1 (be::first-column (be::view-port model))))
    (is (= 6 (be::col (nth 5 (char-kids model)))))
    (is (= 1 (be::row (nth 5 (char-kids model)))))

    (process-event experimental-window :key-pressed '("f" "f" 41 (:ctrl)))
    (is (= 1 (be::first-line (be::view-port model))))
    (is (= 2 (be::first-column (be::view-port model))))
    (process-event experimental-window :key-pressed '("b" "b" 56 (:ctrl)))
    (is (= 1 (be::first-line (be::view-port model))))
    (is (= 1 (be::first-column (be::view-port model))))

    (process-event experimental-window :key-pressed '("p" "p" 33 (:ctrl)))
    (process-event experimental-window :key-pressed '("b" "b" 56 (:ctrl)))
    (is (= 5 (be::col (nth 5 (char-kids model)))))
    (is (= 0 (be::row (nth 5 (char-kids model)))))))

(test single-line-long-horizontal-scroll
  "long single line scrolls horizontally when moving right with Ctrl+f and back with Ctrl+b"
  (with-fixture prepare-text ((file-single-line-long-fname))
    (process-event experimental-window :resize '(710 250))
    (is (= 0 (be::first-line (be::view-port model))))
    (is (= 0 (be::first-column (be::view-port model))))
    (is (plusp (length loaded-text)))
    (dotimes (_ 30)
      (process-event experimental-window :key-pressed '("f" "f" 41 (:ctrl))))
    (is (plusp (be::first-column (be::view-port model))))
    (process-event experimental-window :key-pressed '("b" "b" 56 (:ctrl)))
    (is (= 0 (be::row (be::cursor model))))))

(in-suite basic-editor-suite)

(test all-example-texts-exist
  "every static-file component in example_texts resolves to an existing file"
  (let* ((system (asdf:find-system :basic-editor/tests))
         (mod (asdf:find-component system "example_texts"))
         (children (asdf:component-children mod)))
    (is (plusp (length children)))
    (dolist (comp children)
      (let ((path (asdf:component-pathname comp)))
        (is (probe-file path))))))

(test test-single-line-fname
  "test single-line.txt file name resolves to an existing file with the right name"
  (let ((path (file-single-line-fname)))
    (is (probe-file path))
    (is (equal "single_line.txt" (file-namestring path)))
    (is (search "example_texts" (namestring path)))))

(test test-single-line-content
  "test single-line.txt file content"
  (is (equal (file-single-line-content)
             (format nil "Ala ma kota.~%"))))

(test test-three-lines-fname
  "test three-lines.txt file name resolves to an existing file with the right name"
  (let ((path (file-three-lines-fname)))
    (is (probe-file path))
    (is (equal "three_lines.txt" (file-namestring path)))
    (is (search "example_texts" (namestring path)))))

(test test-three-lines-content
  "test three-lines.txt file content"
  (is (equal (file-three-lines-content)
             (format nil "I need to make sure~%three lines movements~%works as expected.~%"))))

(test char-children
  "children for the characters"
  (with-fixture prepare-text ((file-three-lines-fname))
    (let ((children (char-kids model)))
      (is (eq 'be::basic-editor-model (type-of model)))
      (is (equal (subseq loaded-text 0 14) "I need to make"))
      (is (= 61 (length children)))
      (is (equal #\d (be::bchar (nth 5 children))))
      (is (equal #\Space (be::bchar (nth 6 children))))
      (is (equal #\t (be::bchar (nth 7 children))))
      (is (equal #\o (be::bchar (nth 8 children)))))))

(in-suite basic-editor-text-first-line-left)

(test single-line-moving-left
  "single line moving left"
  (with-fixture prepare-text ((file-single-line-fname))
    (let ((children (char-kids model)))
      (is (= 13 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal (subseq loaded-text 0 13) (format nil "Ala ma kota.~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 2 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

(test single-line-moving-left2
  "single line jumping to End and Home"
  (with-fixture prepare-text ((file-single-line-fname))
    (let ((children (char-kids model)))
      (is (= 13 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal (subseq loaded-text 0 13) (format nil "Ala ma kota.~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "End" 115 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 12 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Home" 110 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

(test single-line-moving-left3
  "single line moving left with End, Left, Return, and Home"
  (with-fixture prepare-text ((file-single-line-fname))
    (let ((children (char-kids model)))
      (is (= 13 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal loaded-text (format nil "Ala ma kota.~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))
    (is (zerop (be::find-cursor-position model)))

    (process-event experimental-window :key-pressed '("" "End" 115 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 12 (be::col (be::cursor model))))
    (is (= 12 (be::find-cursor-position model)))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 11 (be::col (be::cursor model))))

    (is (equal (sycamore:rope-string (be::text model)) (format nil "Ala ma kota.~%")))
    (loop for x from 1 to 4 do
      (process-event experimental-window :key-pressed '("" "Left" 113 nil)))
    (is (zerop (be::row (be::cursor model))))
    (is (= 7 (be::col (be::cursor model))))
    (is (= 7 (be::find-cursor-position model)))

    (process-event experimental-window :key-pressed '("
" "Return" 36 nil))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))
    (is (equal (sycamore:rope-string (be::text model)) (format nil "Ala ma ~%kota.~%")))
    (is (= 8 (be::find-cursor-position model)))

    (process-event experimental-window :key-pressed '("" "Home" 110 nil))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

(in-suite basic-editor-text-pressing-enter)

(test single-line-moving-left-pressing-enter
  "single line moving left then pressing enter"
  (with-fixture prepare-text ((file-single-line-fname))
    (let ((children (char-kids model)))
      (is (= 13 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal (subseq loaded-text 0 13) (format nil "Ala ma kota.~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 5 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Left" 113 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 4 (be::col (be::cursor model))))
    (is (equal (sycamore:rope-string (be::text model)) (format nil "Ala ma kota.~%")))

    (process-event experimental-window :key-pressed '("
" "Return" 36 nil))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))
    (is (equal (format nil "Ala ~%ma kota.~%")
               (sycamore:rope-string (be::text model))))))

(in-suite basic-editor-text-last-line-right)

(test three-lines-moving-right
  "three lines moving lines"
  (with-fixture prepare-text ((file-three-lines-fname))
    (let ((children (char-kids model)))
      (is (= 61 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal (subseq loaded-text 0 20) (format nil "I need to make sure~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Down" 116 nil))
    (is (= 1 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Down" 116 nil))
    (is (= 2 (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (loop for x from 1 to 16
          do (process-event experimental-window :key-pressed '("" "Right" 114 nil)))
    (is (= 2 (be::row (be::cursor model))))
    (is (= 16 (be::col (be::cursor model))))
    (is (equal loaded-text (format nil "I need to make sure~%three lines movements~%works as expected.~%")))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (= 2 (be::row (be::cursor model))))
    (is (= 17 (be::col (be::cursor model))))
    (is (equal loaded-text (format nil "I need to make sure~%three lines movements~%works as expected.~%")))

    (process-event experimental-window :key-pressed '("" "Right" 114 nil))
    (is (= 2 (be::row (be::cursor model))))
    (is (= 18 (be::col (be::cursor model))))
    (is (equal loaded-text (format nil "I need to make sure~%three lines movements~%works as expected.~%")))))

(test single-line-moving-right
  "single line moving right"
  (with-fixture prepare-text ((file-single-line-fname))
    (let ((children (char-kids model)))
      (is (= 13 (length children))))
    (is (eq 'be::basic-editor-model (type-of model)))
    (is (equal loaded-text (format nil "Ala ma kota.~%")))

    (snapshot experimental-window "loaded")
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (loop for col from 1 to 12 do
      (process-event experimental-window :key-pressed '("" "Right" 114 nil))
      (is (zerop (be::row (be::cursor model))))
      (is (= col (be::col (be::cursor model))))
      (is (equal (sycamore:rope-string (be::text model)) (format nil "Ala ma kota.~%"))))))

(in-suite basic-editor-text)

(test status-line-and-window-title-formatting
  "format-status-line and format-window-title reflect dirty state, file name, and cursor position."
  (main :testing t)
  (let ((model be::*basic-editor-model*))
    ;; Initial clean buffer with no file
    (is (string= " [No Name]  L1:C1  [WRAP]" (be::format-status-line model)))
    (is (string= "[No Name] — Basic-Editor" (be::format-window-title model)))

    ;; After typing a character, status line and window title show dirty indicator
    (be::insert-character-at-cursor model "a" "a")
    (is (search "*" (be::format-status-line model)))
    (is (alexandria:starts-with-subseq "* " (be::format-window-title model)))
    (is (search "L1:C2" (be::format-status-line model)))

    ;; Named file (both file:// URI and plain path) displays basename cleanly
    (setf (be::current-file model) (cons :selected "file:///tmp/example-notes.txt"))
    (is (search "example-notes.txt" (be::format-status-line model)))
    (is (search "* example-notes.txt — Basic-Editor" (be::format-window-title model)))

    ;; Saving or clearing modified-p removes the dirty marker
    (setf (be::modified-p model) nil)
    (is (alexandria:starts-with-subseq " example-notes.txt" (be::format-status-line model)))
    (is (string= "example-notes.txt — Basic-Editor" (be::format-window-title model)))))

(test viewport-scroll-bounds-and-cursor-tracking
  "%max-scroll-column handles empty buffers safely and %ensure-cursor-row-visible tracks cursor rows."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*)
         (vp (be::view-port model)))
    (is (= 0 (be::%max-scroll-column model)))

    ;; Populate multiple lines and simulate a 3-row visible page (first-line=0, find-page-rows => 3)
    (be::insert-string-at-cursor model
                                  (format nil "line0~%line1~%line2~%line3~%line4~%line5"))
    (setf (be::first-line vp) 0)
    (setf (be::seen-chars model)
          (list (make-instance 'be::basic-editor-character :row 0 :col 0)
                (make-instance 'be::basic-editor-character :row 3 :col 0)))
    (is (= 3 (be::find-page-rows model)))
    (is (plusp (be::%max-scroll-column model)))

    ;; Alt-End moves cursor to last row (5); viewport scrolls so row 5 fits within 3-row page
    (process-event experimental-window :key-pressed (list "End" "End" 65367 '(:ALT)))
    (is (= 5 (be::row (be::cursor model))))
    (is (= 2 (be::first-line vp)))
    (is (<= 5 (+ (be::first-line vp) (be::find-page-rows model))))

    ;; Alt-Home moves cursor back to row 0; viewport scrolls up to row 0
    (process-event experimental-window :key-pressed (list "Home" "Home" 65360 '(:ALT)))
    (is (= 0 (be::row (be::cursor model))))
    (is (= 0 (be::first-line vp)))))

(in-suite basic-editor-text)

(test selection-replacement-undoes-in-single-step
  "Replacing a selected range with a character or string pushes one undo snapshot and restores in one undo."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*))
    ;; Start with "hello world", select "world" (positions 6..11), replace with "lisp"
    (be::insert-string-at-cursor model "hello world")
    (setf (be::selection-anchor model) 6)
    (be::move-cursor-to-position model 11)
    (be::insert-string-at-cursor model "lisp")
    (is (string= "hello lisp" (be::%text->string (be::text model))))
    (is (= 10 (be::text-position (be::cursor model))))

    ;; Single Ctrl-z restores "hello world" and cursor position 11
    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "hello world" (be::%text->string (be::text model))))
    (is (= 11 (be::text-position (be::cursor model))))

    ;; Select "hello" (positions 0..5) and replace with a single character "X"
    (setf (be::selection-anchor model) 0)
    (be::move-cursor-to-position model 5)
    (process-event experimental-window :key-pressed (list "X" "X" 88 nil))
    (is (string= "X world" (be::%text->string (be::text model))))
    (is (= 1 (be::text-position (be::cursor model))))

    ;; Single Ctrl-z restores "hello world" and cursor position 5
    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "hello world" (be::%text->string (be::text model))))
    (is (= 5 (be::text-position (be::cursor model))))))

(test dirty-state-safeguards-guard-new-open-and-quit
  "Modified buffers prompt before discarding changes on new-file, open-file, and quit."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*)
         (tmp-path (format nil "/tmp/basic-editor-guard-test-~A.txt"
                           (get-universal-time)))
         (be::*confirm-discard-modified-fn*
           (lambda (prompt)
             (declare (ignore prompt))
             nil)))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file "disk-content"
                                              tmp-path
                                              :if-exists :supersede
                                              :if-does-not-exist :create)

           ;; Clean buffer allows new-file and quit without prompting
           (is-true (be::new-file model))
           (is-true (be::request-quit model))

           ;; Dirty buffer blocks new-file, open-file, and quit when confirmation returns NIL
           (process-event experimental-window :key-pressed (list "m" "m" 109 nil))
           (is-true (be::modified-p model))

           (is-false (be::new-file model))
           (is (string= "m" (be::%text->string (be::text model))))
           (is-true (be::modified-p model))

           (is-false (be::open-file (cons :selected tmp-path)))
           (is (string= "m" (be::%text->string (be::text model))))
           (is-true (be::modified-p model))

           (is-false (be::request-quit model))
           (is-false (process-event experimental-window
                                    :key-pressed
                                    (list "q" "q" 113 '(:CTRL))))
           (is-true (be::modified-p model))

           ;; Confirmation returning T allows open-file, new-file, and quit
           (let ((be::*confirm-discard-modified-fn*
                   (lambda (prompt)
                     (declare (ignore prompt))
                     t)))
             (is-true (be::open-file (cons :selected tmp-path)))
             (is (string= "disk-content" (be::%text->string (be::text model))))
             (is-false (be::modified-p model))

             (process-event experimental-window :key-pressed (list "n" "n" 110 nil))
             (is-true (be::modified-p model))
             (is-true (be::new-file model))
             (is (string= "" (be::%text->string (be::text model))))
             (is-false (be::modified-p model))

             (process-event experimental-window :key-pressed (list "k" "k" 107 nil))
             (is-true (be::modified-p model))
             (is-true (be::request-quit model))))
      (when (probe-file tmp-path)
        (delete-file tmp-path)))))

(test undo-and-redo-restore-text-cursor-and-stacks
  "Ctrl-z undoes edits and deletions, Ctrl-Shift-z / Ctrl-y redoes them, and new edits clear redo-stack."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*))
    (process-event experimental-window :key-pressed (list "a" "a" 97 nil))
    (process-event experimental-window :key-pressed (list "b" "b" 98 nil))
    (process-event experimental-window :key-pressed (list "c" "c" 99 nil))
    (is (string= "abc" (be::%text->string (be::text model))))
    (is (= 3 (be::text-position (be::cursor model))))

    ;; Undo "c", then "b"
    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "ab" (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))
    (is-true (be::redo-stack model))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "a" (be::%text->string (be::text model))))
    (is (= 1 (be::text-position (be::cursor model))))

    ;; Redo via Ctrl-Shift-z and Ctrl-y
    (process-event experimental-window :key-pressed (list "Z" "z" 122 '(:CTRL :SHIFT)))
    (is (string= "ab" (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "y" "y" 121 '(:CTRL)))
    (is (string= "abc" (be::%text->string (be::text model))))
    (is (= 3 (be::text-position (be::cursor model))))

    ;; New edit after undo clears redo-stack
    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is-true (be::redo-stack model))
    (process-event experimental-window :key-pressed (list "x" "x" 120 nil))
    (is (string= "abx" (be::%text->string (be::text model))))
    (is (null (be::redo-stack model)))

    ;; new-file clears both undo-stack and redo-stack
    (be::new-file model)
    (is (null (be::undo-stack model)))
    (is (null (be::redo-stack model)))))

(test open-file-clears-undo-and-redo-stacks
  "Opening a file clears any prior undo and redo history."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*)
         (tmp-path (format nil "/tmp/basic-editor-undo-open-~A.txt"
                           (get-universal-time))))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file "loaded"
                                              tmp-path
                                              :if-exists :supersede
                                              :if-does-not-exist :create)
           (process-event experimental-window :key-pressed (list "q" "q" 113 nil))
           (process-event experimental-window :key-pressed (list "w" "w" 119 nil))
           (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
           (is-true (be::undo-stack model))
           (is-true (be::redo-stack model))

           (be::open-file (cons :selected tmp-path))
           (is (string= "loaded" (be::%text->string (be::text model))))
           (is (null (be::undo-stack model)))
           (is (null (be::redo-stack model))))
      (when (probe-file tmp-path)
        (delete-file tmp-path)))))

(test modified-p-tracks-edits-and-resets-on-save-open-new
  "modified-p starts NIL, becomes T on buffer edits, and clears on save, open, and new-file."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*)
         (tmp-path (format nil "/tmp/basic-editor-save-test-~A.txt"
                           (get-universal-time))))
    (unwind-protect
         (progn
           (is-false (be::modified-p model))

           ;; Typing sets modified-p
           (process-event experimental-window :key-pressed (list "a" "a" 97 nil))
           (is-true (be::modified-p model))

           ;; Saving to a file clears modified-p and records current-file
           (be::save-file (cons :selected tmp-path))
           (is-false (be::modified-p model))
           (is (equal (cons :selected (format nil "file://~A" tmp-path))
                      (be::current-file model)))

           ;; Direct save via Ctrl-s writes updated buffer without prompting and clears modified-p
           (process-event experimental-window :key-pressed (list "b" "b" 98 nil))
           (is-true (be::modified-p model))
           (process-event experimental-window :key-pressed (list "s" "s" 115 '(:CTRL)))
           (is-false (be::modified-p model))
           (is (string= "ab" (alexandria:read-file-into-string tmp-path)))

           ;; Deletion sets modified-p, and open-file resets it
           (process-event experimental-window :key-pressed (list "" "BackSpace" 65288 nil))
           (is-true (be::modified-p model))
           (be::open-file (cons :selected tmp-path))
           (is-false (be::modified-p model))
           (is (string= "ab" (be::%text->string (be::text model))))

           ;; new-file clears modified-p and current-file
           (be::insert-string-at-cursor model "xyz")
           (is-true (be::modified-p model))
           (be::new-file model)
           (is-false (be::modified-p model))
           (is (null (be::current-file model))))
      (when (probe-file tmp-path)
        (delete-file tmp-path)))))

(test status-line-reflects-modified-p
  "Status line appends * only when modified-p is non-nil."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*))
    (setf (be::world model) (boxes:make-node-down 0 0 600 400 "#cccccc88"))
    (be::adding-children model)
    (let ((clean-status (be::text (second (boxes:children (be::world model))))))
      (is (not (alexandria:ends-with-subseq " *" clean-status))))

    (process-event experimental-window :key-pressed (list "x" "x" 120 nil))
    (setf (boxes:children (be::world model)) nil)
    (be::adding-children model)
    (let ((dirty-status (be::text (second (boxes:children (be::world model))))))
      (is (alexandria:ends-with-subseq " *" dirty-status)))))

(test single-line-empty
  "one character file with empty content"
  (with-fixture prepare-text ((file-single-line-empty-fname))
    (is (equal loaded-text ""))

    (process-event experimental-window :key-pressed '("" "End" 115 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Home" 110 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("a" "a" 38 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("l" "l" 46 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 2 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("a" "a" 38 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 3 (be::col (be::cursor model))))

    (loop for k in '((" " "space" 65 nil)
                     ("m" "m" 58 nil)
                     ("a" "a" 38 nil)
                     (" " "space" 65 nil)
                     ("k" "k" 45 nil)
                     ("o" "o" 32 nil)
                     ("t" "t" 28 nil)
                     ("a" "a" 38 nil)
                     ("." "period" 60 nil))
          do (process-event experimental-window :key-pressed k))

    (is (zerop (be::row (be::cursor model))))
    (is (= 12 (be::col (be::cursor model))))))

(test single-line-one-character-no-newline
  "one character file without NEWLINE"
  (with-fixture prepare-text ((file-single-line-one-character-no-newline-fname))
    (is (equal loaded-text "a"))

    (process-event experimental-window :key-pressed '("" "End" 115 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Home" 110 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

(test single-line-one-character-with-newline
  "one character file with NEWLINE"
  (with-fixture prepare-text ((file-single-line-one-character-with-newline-fname))
    (is (equal loaded-text (format nil "b~%")))

    (process-event experimental-window :key-pressed '("" "End" 115 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (= 1 (be::col (be::cursor model))))

    (process-event experimental-window :key-pressed '("" "Home" 110 nil))
    (is (zerop (be::row (be::cursor model))))
    (is (zerop (be::col (be::cursor model))))))

(test three-lines-no-last-newline-navigation
      "three-line file without a trailing newline supports Down, End, and Home"
      (with-fixture prepare-text ((file-three-lines-no-last-newline-fname))
        (is (not (char= #\Newline (char loaded-text (1- (length loaded-text))))))
        (is (zerop (be::row (be::cursor model))))
        (is (zerop (be::col (be::cursor model))))
        (process-event experimental-window :key-pressed '("" "Down" 116 nil))
        (process-event experimental-window :key-pressed '("" "Down" 116 nil))
        (is (= 2 (be::row (be::cursor model))))
        (process-event experimental-window :key-pressed '("" "End" 115 nil))
        (is (= 17 (be::col (be::cursor model))))
        (process-event experimental-window :key-pressed '("" "Home" 110 nil))
        (is (zerop (be::col (be::cursor model))))))

(test text-remains-a-rope-across-edits-and-deletes
      "text stays a sycamore rope across new-file, insert, BackSpace, and Delete."
      (with-fixture prepare-text ((file-single-line-fname))
        (is (sycamore:ropep (be::text model)))
        (process-event experimental-window :key-pressed '("!" "exclam" 10 nil))
        (is (sycamore:ropep (be::text model)))
        (process-event experimental-window :key-pressed '("" "BackSpace" 22 nil))
        (is (sycamore:ropep (be::text model)))
        (process-event experimental-window :key-pressed '("" "Delete" 119 nil))
        (is (sycamore:ropep (be::text model)))
        (be::new-file model)
        (is (sycamore:ropep (be::text model)))
        (process-event experimental-window :key-pressed '("" "BackSpace" 22 nil))
        (process-event experimental-window :key-pressed '("" "Delete" 119 nil))
        (is (sycamore:ropep (be::text model)))))

(in-suite basic-editor-cursor-validation)

(test single-line-one-character-with-newline-validation
  "one character with NEWLINE"
  (with-fixture prepare-text-no-window ((format nil "A~%"))
    (is (equal (be::text model) (format nil "A~%")))

    (is (eq t (be::valid-cursor-position model 0 0)))
    (is (null (be::valid-cursor-position model -1 -1)))
    (is (null (be::valid-cursor-position model 0 -1)))
    (is (null (be::valid-cursor-position model -1 0)))
    (is (eq t (be::valid-cursor-position model 0 1)))
    (is (null (be::valid-cursor-position model 1000 0)))
    (is (null (be::valid-cursor-position model 0 1000)))
    (is (null (be::valid-cursor-position model 0 2)))
    (is (null (be::valid-cursor-position model 1 0)))))

(test valid-cursor-position-checks-target-row-length-and-types
  "valid-cursor-position checks column against target row and rejects non-integers."
  (with-fixture prepare-text-no-window ((format nil "abcdef~%xy~%"))
    (be::move-cursor-to model 0 5)
    (is (eq t (be::valid-cursor-position model 1 2)))
    (is (null (be::valid-cursor-position model 1 3)))
    (is (null (be::valid-cursor-position model 0.5 0)))
    (is (null (be::valid-cursor-position model 0 0.5)))))

(in-suite basic-editor-text-scrolling)

(test scroll-clamping-does-not-go-negative
  "Ctrl-p, Ctrl-b, and Page_Up clamp first-line and first-column at 0."
  (with-fixture prepare-text ((file-single-line-fname))
    (process-event experimental-window :key-pressed '("p" "p" 33 (:ctrl)))
    (is (= 0 (be::first-line (be::view-port model))))
    (process-event experimental-window :key-pressed '("b" "b" 56 (:ctrl)))
    (is (= 0 (be::first-column (be::view-port model))))
    (process-event experimental-window :key-pressed '("" "Page_Up" 112 nil))
    (is (= 0 (be::first-line (be::view-port model))))))

(test scroll-clamping-does-not-exceed-upper-bounds
  "Ctrl-n, Page_Down, and Ctrl-f clamp first-line and first-column at upper bounds."
  (with-fixture prepare-text ((file-three-lines-fname))
    (let ((max-row (be::row (be::last-row (be::text-structure model)))))
      (dotimes (_ (+ max-row 5))
        (process-event experimental-window :key-pressed '("n" "n" 49 (:ctrl))))
      (is (<= (be::first-line (be::view-port model)) max-row))
      (process-event experimental-window :key-pressed '("" "Page_Down" 117 nil))
      (is (<= (be::first-line (be::view-port model)) max-row)))
    (let* ((max-col (be::max-column (be::view-port model)))
           (text-max-col (max 0 (1- (length (be::%text->string (be::text model)))))))
      (dotimes (_ (+ max-col 10))
        (process-event experimental-window :key-pressed '("f" "f" 41 (:ctrl))))
      (is (<= (be::first-column (be::view-port model)) text-max-col)))))

(in-suite basic-editor-backend)

(test headless-backend-clipboard-and-redraw-log
  "HEADLESS-BACKEND stores clipboard text and logs redraw requests without GTK."
  (let* ((be (make-instance 'be:headless-backend))
         (be:*editor-backend* be)
         (read-back nil))
    (is (string= "hello" (be::copy-text-to-clipboard "hello")))
    (be::paste-from-clipboard (make-instance 'be::basic-editor-model))
    (be:backend-read-clipboard be (lambda (txt) (setf read-back txt)))
    (is (string= "hello" read-back))
    (be:backend-request-redraw be :win-1 :full-p t :log "full")
    (be:backend-request-redraw be :win-1 :full-p nil :damage-rects '((:x 1 :y 2 :w 3 :h 4)))
    (is (= 2 (length (be::redraw-log be))))
    (is-true (be:backend-confirm-discard be "Discard?"))
    (is (null (be:backend-quit be)))))

(test custom-backend-start-and-discard-hook
  "CUSTOM-BACKEND initializes model/backend and delegates discard confirmation."
  (let ((prompt-seen nil))
    (let ((be::*confirm-discard-modified-fn*
            (lambda (prompt)
              (setf prompt-seen prompt)
              nil)))
      (multiple-value-bind (model backend)
          (be:start-custom-editor :window :custom-win)
        (is (typep model 'be::basic-editor-model))
        (is (typep backend 'be:custom-backend))
        (is (eq model be::*basic-editor-model*))
        (is (eq backend be:*editor-backend*))
        (is (eq :custom-win (be::window backend)))
        (is-false (be:backend-confirm-discard backend "Discard changes?"))
        (is (string= "Discard changes?" prompt-seen))))))

(test clops-gui-backend-testing-mode-safeguards
  "CLOPS-GUI-BACKEND in testing mode respects *confirm-discard-modified-fn* and avoids GTK calls."
  (let* ((win (main :testing t))
         (model be::*basic-editor-model*)
         (backend be:*editor-backend*)
         (be::*confirm-discard-modified-fn*
           (lambda (prompt)
             (declare (ignore prompt))
             nil)))
    (is (typep backend 'be:clops-gui-backend))
    (is (eq win (be::window backend)))
    (process-event win :key-pressed (list "x" "x" 120 nil))
    (is-true (be::modified-p model))
    (is-false (be::new-file model))
    (is-false (be::request-quit model))
    (is (null (be::backend-request-redraw backend win :full-p t)))
    (is (null (be::backend-request-redraw backend win
                                         :full-p nil
                                         :damage-rects '((:x 0 :y 0 :w 20 :h 20)))))
    (is (null (be::backend-focus-editor backend win)))
    (is (null (be::backend-quit backend)))))

(test process-event-routes-motion-damage-rects-through-backend
  "Motion events send partial damage rects through *editor-backend*."
  (let* ((win (main :testing t))
         (model be::*basic-editor-model*)
         (hbe (make-instance 'be:headless-backend))
         (be:*editor-backend* hbe))
    (setf (be::mouse-position model) '(10 . 20))
    (process-event win :motion '(30 40))
    (is (= 1 (length (be::redraw-log hbe))))
    (let* ((entry (first (be::redraw-log hbe)))
           (rects (getf entry :damage-rects)))
      (is (null (getf entry :full-p)))
      (is (= 2 (length rects)))
      (is (every (lambda (r)
                   (and (getf r :x) (getf r :y) (getf r :w) (getf r :h)))
                 rects)))))

(test process-event-routes-target-damage-rects-on-click
  "Clicking a character box routes target damage rects through *editor-backend*."
  (with-fixture prepare-text ((file-single-line-fname))
    (let* ((hbe (make-instance 'be:headless-backend))
           (be:*editor-backend* hbe)
           (first-char (first (char-kids model)))
           (boxes:*model* (make-instance 'boxes:model :mouse-position '(26 . 346))))
      (is-true first-char)
      (setf (boxes:parent first-char) nil
            (boxes:coordinates-relative first-char)
            (boxes:make-coordinates-relative 24 344)
            (boxes:width first-char) 10
            (boxes:height first-char) 18)
      (setf (be::mouse-position model) '(26 . 346))
      (process-event experimental-window :pressed '(1 26 346))
      (is (= 1 (length (be::redraw-log hbe))))
      (let* ((entry (first (be::redraw-log hbe)))
             (rects (getf entry :damage-rects)))
        (is (null (getf entry :full-p)))
        (is (>= (length rects) 1))
        (is (every (lambda (r)
                     (and (numberp (getf r :x))
                          (numberp (getf r :y))
                          (numberp (getf r :w))
                          (numberp (getf r :h))
                          (plusp (getf r :w))
                          (plusp (getf r :h))))
                   rects))))))
;;; tests pass
