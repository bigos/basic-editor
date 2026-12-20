(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor-test)

;(setf 5am:*on-error* :debug)

(defun run-suite ()
  "Run the top-level editor suite."
  (fiveam:run! 'basic-editor-suite))

(defun run-headless-suite ()
  "Run the headless editor test suite without GTK/Cairo rendering."
  (fiveam:run! 'basic-editor-suite))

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

(defparameter *example-text-fixtures*
  '("single_line_empty.txt"
    "single_line_one_character_no_newline.txt"
    "single_line_one_character_with_newline.txt"
    "single_line_one_character_two_newlines.txt"
    "single_line.txt"
    "single_line_long.txt"
    "three_lines.txt"
    "three_lines_no_last_newline.txt"
    "three_lines_long.txt"))

(defun slurp-raw-bytes (pathname)
  "Read exact octets for round-trip comparisons without newline translation."
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defmacro do-fixtures ((path-var name-var) &body body)
  "Iterate over all declared example_texts fixtures."
  `(dolist (,name-var *example-text-fixtures*)
     (let ((,path-var (%example-text-path ,name-var)))
       (is (probe-file ,path-var) "Missing fixture ~A" ,name-var)
       ,@body)))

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
  (%example-text-path "three_lines_no_last_newline.txt"))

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

(defun file-single-line-one-character-two-newlines-fname ()
  (%example-text-path "single_line_one_character_two_newlines.txt"))

(defun file-single-line-one-character-two-newlines-content ()
  (example-text-content "single_line_one_character_two_newlines.txt"))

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

(defmacro with-fresh-editor ((&key (width 710) (height 420)) &body body)
  "Run BODY with isolated GUI/editor globals and a fresh simulated editor window."
  (let ((win-sym (gensym "WIN")))
    `(let ((gui-app:*lisp-app* nil)
           (gui-app:*client* nil)
           (gui-drawing:*last-damage-rects* nil)
           (be::*basic-editor-model* nil)
           (be::*environment* nil))
       (let ((,win-sym (main :testing t)))
         (process-event ,win-sym :resize (list ,width ,height))
         (let ((experimental-window ,win-sym)
               (model be::*basic-editor-model*))
           (declare (ignorable experimental-window model))
           ,@body)))))

(defmacro with-temp-text-file ((path-var initial-content) &body body)
  "Create a unique temporary file under UIOP's temp dir, bind PATH-VAR to its
namestring, and delete it on exit."
  `(uiop:with-temporary-file (:pathname ,path-var
                              :prefix "basic-editor-test-"
                              :suffix ".txt"
                              :keep nil)
     (alexandria:write-string-into-file ,initial-content
                                        ,path-var
                                        :if-exists :supersede
                                        :if-does-not-exist :create)
     (let ((,path-var (uiop:native-namestring ,path-var)))
       ,@body)))

;;; ============= suites ================================================
(def-suite basic-editor-suite
  :description "Suite to hold other suites and tests")

(def-suite headless-fixtures
  :description "Fixture-driven headless round-trip and line-structure tests"
  :in basic-editor-suite)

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

(in-suite headless-fixtures)

(test fixtures-round-trip-raw
  "Every fixture loads and saves back without losing trailing newlines or EOF state."
  (do-fixtures (path name)
    (with-fresh-editor (:width 710 :height 250)
      (let ((expected (slurp-raw-bytes path)))
        (is-true (be::open-file (cons :selected (uiop:native-namestring path))))
        (uiop:with-temporary-file (:pathname tmp-path
                                    :prefix "basic-editor-rt-"
                                    :suffix ".txt"
                                    :keep nil)
          (be::save-file (cons :selected (uiop:native-namestring tmp-path)))
          (is (equalp expected (slurp-raw-bytes tmp-path))
              "Round-trip mismatch for ~A" name))))))

(test fixtures-line-counts-and-eof
  "Check line-structure and EOF expectations for the edge-case fixtures."
  (flet ((read-fixture-text (name)
           (with-fresh-editor (:width 710 :height 250)
             (is-true (be::open-file (cons :selected (uiop:native-namestring
                                                      (%example-text-path name)))))
             (be::%text->string (be::text model)))))
    (let ((empty-text (read-fixture-text "single_line_empty.txt"))
          (one-char-text (read-fixture-text "single_line_one_character_no_newline.txt"))
          (one-nl-text (read-fixture-text "single_line_one_character_with_newline.txt"))
          (two-nl-text (read-fixture-text "single_line_one_character_two_newlines.txt"))
          (three-text (read-fixture-text "three_lines.txt"))
          (three-no-nl-text (read-fixture-text "three_lines_no_last_newline.txt")))
      (is (string= "" empty-text))
      (is (string= "a" one-char-text))
      (is (search "b" one-nl-text))
      (is (search "a" two-nl-text))
      (is (= 4 (length (uiop:split-string three-text :separator '(#\Newline)))))
      (is (char= #\Newline (char three-text (1- (length three-text)))))
      (is (char= #\A (char three-no-nl-text (1- (length three-no-nl-text))))))))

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
        (process-event experimental-window :resize '(710 250))
        (let ((after-resize (be::wrap-at-column model)))
          (is (integerp after-resize))
          (is (plusp after-resize))
          (is (= 64 after-resize)))
        (process-event experimental-window :resize '(50 200))
        (is (= 1 (be::wrap-at-column model)))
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
    (is (string= " [No Name]  L1:C1  [WRAP]" (be::format-status-line model)))
    (is (string= "[No Name] — Basic-Editor" (be::format-window-title model)))

    (be::insert-character-at-cursor model "a" "a")
    (is (search "*" (be::format-status-line model)))
    (is (alexandria:starts-with-subseq "* " (be::format-window-title model)))
    (is (search "L1:C2" (be::format-status-line model)))

    (setf (be::current-file model) (cons :selected "file:///tmp/example-notes.txt"))
    (is (search "example-notes.txt" (be::format-status-line model)))
    (is (search "* example-notes.txt — Basic-Editor" (be::format-window-title model)))

    (setf (be::modified-p model) nil)
    (is (alexandria:starts-with-subseq " example-notes.txt" (be::format-status-line model)))
    (is (string= "example-notes.txt — Basic-Editor" (be::format-window-title model)))))

(test viewport-scroll-bounds-and-cursor-tracking
  "%max-scroll-column handles empty buffers safely and %ensure-cursor-row-visible tracks cursor rows."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*)
         (vp (be::view-port model)))
    (is (= 0 (be::%max-scroll-column model)))

    (be::insert-string-at-cursor model
                                  (format nil "line0~%line1~%line2~%line3~%line4~%line5"))
    (setf (be::first-line vp) 0)
    (setf (be::seen-chars model)
          (list (make-instance 'be::basic-editor-character :row 0 :col 0)
                (make-instance 'be::basic-editor-character :row 3 :col 0)))
    (is (= 3 (be::find-page-rows model)))
    (is (plusp (be::%max-scroll-column model)))

    (process-event experimental-window :key-pressed (list "End" "End" 65367 '(:ALT)))
    (is (= 5 (be::row (be::cursor model))))
    (is (= 2 (be::first-line vp)))
    (is (<= 5 (+ (be::first-line vp) (be::find-page-rows model))))

    (process-event experimental-window :key-pressed (list "Home" "Home" 65360 '(:ALT)))
    (is (= 0 (be::row (be::cursor model))))
    (is (= 0 (be::first-line vp)))))

(test selection-replacement-undoes-in-single-step
  "Replacing a selected range with a character or string pushes one undo snapshot and restores in one undo."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*))
    (be::insert-string-at-cursor model "hello world")
    (setf (be::selection-anchor model) 6)
    (be::move-cursor-to-position model 11)
    (be::insert-string-at-cursor model "lisp")
    (is (string= "hello lisp" (be::%text->string (be::text model))))
    (is (= 10 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "hello world" (be::%text->string (be::text model))))
    (is (= 11 (be::text-position (be::cursor model))))

    (setf (be::selection-anchor model) 0)
    (be::move-cursor-to-position model 5)
    (process-event experimental-window :key-pressed (list "X" "X" 88 nil))
    (is (string= "X world" (be::%text->string (be::text model))))
    (is (= 1 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "hello world" (be::%text->string (be::text model))))
    (is (= 5 (be::text-position (be::cursor model))))))

(test dirty-state-safeguards-guard-new-open-and-quit
  "Modified buffers prompt before discarding changes on new-file, open-file, and quit."
  (with-fresh-editor (:width 710 :height 250)
    (with-temp-text-file (tmp-path "disk-content")
      (let ((be::*confirm-discard-modified-fn*
              (lambda (prompt)
                (declare (ignore prompt))
                nil)))
        (is-true (be::new-file model))
        (is-true (be::request-quit model))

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
          (is-true (be::request-quit model)))))))

(test undo-and-redo-restore-text-cursor-and-stacks
  "Ctrl-z undoes edits and deletions, Ctrl-Shift-z / Ctrl-y redoes them, and new edits clear redo-stack."
  (let* ((experimental-window (main :testing t))
         (model be::*basic-editor-model*))
    (process-event experimental-window :key-pressed (list "a" "a" 97 nil))
    (process-event experimental-window :key-pressed (list "b" "b" 98 nil))
    (process-event experimental-window :key-pressed (list "c" "c" 99 nil))
    (is (string= "abc" (be::%text->string (be::text model))))
    (is (= 3 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "ab" (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))
    (is-true (be::redo-stack model))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is (string= "a" (be::%text->string (be::text model))))
    (is (= 1 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "Z" "z" 122 '(:CTRL :SHIFT)))
    (is (string= "ab" (be::%text->string (be::text model))))
    (is (= 2 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "y" "y" 121 '(:CTRL)))
    (is (string= "abc" (be::%text->string (be::text model))))
    (is (= 3 (be::text-position (be::cursor model))))

    (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
    (is-true (be::redo-stack model))
    (process-event experimental-window :key-pressed (list "x" "x" 120 nil))
    (is (string= "abx" (be::%text->string (be::text model))))
    (is (null (be::redo-stack model)))

    (be::new-file model)
    (is (null (be::undo-stack model)))
    (is (null (be::redo-stack model)))))

(test open-file-clears-undo-and-redo-stacks
  "Opening a file clears any prior undo and redo history."
  (with-fresh-editor (:width 710 :height 250)
    (with-temp-text-file (tmp-path "loaded")
      (process-event experimental-window :key-pressed (list "q" "q" 113 nil))
      (process-event experimental-window :key-pressed (list "w" "w" 119 nil))
      (process-event experimental-window :key-pressed (list "z" "z" 122 '(:CTRL)))
      (is-true (be::undo-stack model))
      (is-true (be::redo-stack model))

      (be::open-file (cons :selected tmp-path))
      (is (string= "loaded" (be::%text->string (be::text model))))
      (is (null (be::undo-stack model)))
      (is (null (be::redo-stack model))))))

(test modified-p-tracks-edits-and-resets-on-save-open-new
  "modified-p starts NIL, becomes T on buffer edits, and clears on save, open, and new-file."
  (with-fresh-editor (:width 710 :height 250)
    (with-temp-text-file (tmp-path "")
      (is-false (be::modified-p model))

      (process-event experimental-window :key-pressed (list "a" "a" 97 nil))
      (is-true (be::modified-p model))

      (be::save-file (cons :selected tmp-path))
      (is-false (be::modified-p model))
      (is (equal (cons :selected (format nil "file://~A" tmp-path))
                 (be::current-file model)))

      (process-event experimental-window :key-pressed (list "b" "b" 98 nil))
      (is-true (be::modified-p model))
      (process-event experimental-window :key-pressed (list "s" "s" 115 '(:CTRL)))
      (is-false (be::modified-p model))
      (is (string= "ab" (alexandria:read-file-into-string tmp-path)))

      (process-event experimental-window :key-pressed (list "" "BackSpace" 65288 nil))
      (is-true (be::modified-p model))
      (be::open-file (cons :selected tmp-path))
      (is-false (be::modified-p model))
      (is (string= "ab" (be::%text->string (be::text model))))

      (be::insert-string-at-cursor model "xyz")
      (is-true (be::modified-p model))
      (be::new-file model)
      (is-false (be::modified-p model))
      (is (null (be::current-file model))))))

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

(test menu-simple-actions-and-damage-queueing
  "Menu actions update model/selection and queue damage rects on the window (headless copy/cut/new)."
  (with-fresh-editor ()
    (be::insert-string-at-cursor model "hello")
    (be::select-all model)

    (process-event experimental-window :menu-simple '("copy"))
    (is (string= "hello" (be::%text->string (be::text model))))
    (process-event experimental-window :menu-simple '("cut"))
    (is (string= "" (be::%text->string (be::text model))))
    (is-true (gui-window:has-pending-damage-p experimental-window))
    (gui-window:clear-damage experimental-window)

    (be::new-file model :force t)
    (process-event experimental-window :menu-simple '("new"))
    (is (string= "" (be::%text->string (be::text model))))
    (is-true (gui-window:has-pending-damage-p experimental-window))))

(test motion-and-press-queue-damage-rects
  "Pointer motion and button press queue non-empty pending damage rects."
  (with-fresh-editor ()
    (be::insert-string-at-cursor model "abc")
    (gui-window:clear-damage experimental-window)

    (process-event experimental-window :motion-enter '(20 60))
    (is-true (gui-window:has-pending-damage-p experimental-window))

    (gui-window:clear-damage experimental-window)
    (process-event experimental-window :motion '(35 65))
    (is-true (gui-window:has-pending-damage-p experimental-window))

    (gui-window:clear-damage experimental-window)
    (process-event experimental-window :pressed '(1 25 60))
    (is-true (gui-window:has-pending-damage-p experimental-window))))

(test shift-and-alt-shift-selection-navigation
      "Shift+Right/End extend selection-anchor; Alt+Shift+Home jumps to document start,
collapsing the selection when the anchor is already at position 0."
      (with-fresh-editor ()
        (be::insert-string-at-cursor model (format nil "first~%second"))
        (be::move-cursor-to-position model 0)

        (process-event experimental-window :key-pressed '("" "Right" 114 (:shift)))
        (process-event experimental-window :key-pressed '("" "Right" 114 (:shift)))
        (is (equal '(0 . 2) (be::selection-range model)))

        (process-event experimental-window :key-pressed '("" "End" 115 (:shift)))
        (is (equal '(0 . 5) (be::selection-range model)))

        ;; Alt+Shift+Home moves the cursor to position 0. The anchor is already 0,
        ;; so the selection collapses: selection-range returns NIL for an empty range.
        (process-event experimental-window :key-pressed '("" "Home" 110 (:alt :shift)))
        (is (null (be::selection-range model)))))

(test backspace-and-delete-selection-and-boundaries
  "BackSpace and Delete handle active selections, empty buffers, and mid-line edits."
  (with-fresh-editor ()
    (process-event experimental-window :key-pressed '("" "BackSpace" 22 nil))
    (process-event experimental-window :key-pressed '("" "Delete" 119 nil))
    (is (string= "" (be::%text->string (be::text model))))

    (be::insert-string-at-cursor model "abcdef")
    (setf (be::selection-anchor model) 1)
    (be::move-cursor-to-position model 4)
    (process-event experimental-window :key-pressed '("" "BackSpace" 22 nil))
    (is (string= "aef" (be::%text->string (be::text model))))
    (is (= 1 (be::text-position (be::cursor model))))

    (be::select-all model)
    (process-event experimental-window :key-pressed '("" "Delete" 119 nil))
    (is (string= "" (be::%text->string (be::text model))))))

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
        (is (plusp (length loaded-text)))
        ;; editing the file to have no newline can be problematic, so it ends
        ;; with A because it was easy to replace Newline with A
        (is (char= #\A (char loaded-text            (1- (length loaded-text)))))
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
