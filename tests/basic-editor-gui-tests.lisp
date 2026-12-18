(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor-test)

(defun run-gui-suite ()
  "Run the GTK4/GUI test suite."
  (fiveam:run! 'basic-editor-gui-suite))

;;; ============= suites ================================================
(def-suite basic-editor-gui-suite
  :description "Suite to hold GUI and simulated-window tests for basic-editor")

(def-suite equality-for-gui
  :description "Suite to test if 2 and 2 is 4"
  :in basic-editor-gui-suite)

(in-suite equality-for-gui)

(test test-equality-for-gui
  "test some equalities"
  (is (= 2 2))
  (is (= 4 (* 2 2)))
  (let ((expected 3)
        (got 3))
    (is (= expected got))))

(in-suite basic-editor-gui-suite)

(defun %gui-live-tests-enabled-p ()
  "Return non-nil when live GTK tests are explicitly requested or a display is present."
  (or (uiop:getenv "RUN_GUI_TESTS")
      (uiop:getenv "DISPLAY")
      (uiop:getenv "WAYLAND_DISPLAY")))

(test simulated-gui-window-and-events
  "Simulated window creation, resize, motion, and title updates work without a live display."
  (let ((win (main :testing t)))
    (is-true win)
    (process-event win :resize '(640 480))
    (is (= 640 (be::width win)))
    (is (= 480 (be::height win)))
    (process-event win :motion-enter '(10 10))
    (process-event win :motion '(25 30))
    (be::insert-character-at-cursor be::*basic-editor-model* "x" "x")
    (is (alexandria:starts-with-subseq "* " (be::format-window-title be::*basic-editor-model*)))))

(test menu-bar-and-about-dialog-spec
      "Menu bar builds without error and about-dialog returns expected metadata."
      (let* ((win (main :testing t))
             (about (be::about-dialog))
             (gtk-app (gtk4:make-application
                       :application-id "org.bigos.basic-editor.test-menu"
                       :flags gio:+application-flags-flags-none+))
             (real-app (gui-app:make-lisp-app gtk-app)))
        (unwind-protect
             (progn
               (is-true (be:menu-bar gtk-app win))
               (is (listp about))
               (is (string= "Basic Editor" (getf about :program-name))))
          (gobj:object-unref gtk-app))))

(test live-gtk-window-smoke
  "Smoke-tests live GTK initialization and teardown; fails without a display or RUN_GUI_TESTS."
  (if (%gui-live-tests-enabled-p)
      (let ((win nil))
        (unwind-protect
             (progn
               (setf win (main :testing nil :background t))
               (is-true win))
          (when win
            (be::request-quit be::*basic-editor-model* :force t))))
      (fail "Live GTK test requires RUN_GUI_TESTS, DISPLAY, or WAYLAND_DISPLAY.")))
