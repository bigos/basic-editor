(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor-test)


;;; ============= suites ================================================
(def-suite basic-editor-gui-suite
  :description "Suite to hold other suites and tests")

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
