(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; ========================== CLOPS-GUI Backend =============================

(defclass/std clops-gui-backend (editor-backend)
  ((window :std nil)))

(defun %clops-gui-testing-p (backend)
  (or (eq *environment* :testing)
      (null (and backend (window backend)))))

(defmethod backend-set-clipboard ((backend clops-gui-backend) text)
  (unless (%clops-gui-testing-p backend)
    (gui-window-gtk:clipboard-set-text text))
  text)

(defmethod backend-read-clipboard ((backend clops-gui-backend) on-text)
  (if (%clops-gui-testing-p backend)
      (when on-text
        (funcall on-text ""))
      (gui-window-gtk:clipboard-read-text on-text)))

(defmethod backend-present-open-dialog ((backend clops-gui-backend) &key title initial-folder)
  (declare (ignore title initial-folder))
  (unless (%clops-gui-testing-p backend)
    (file-open-selector))
  nil)

(defmethod backend-present-save-dialog ((backend clops-gui-backend) &key title initial-folder initial-file)
  (declare (ignore title initial-folder initial-file))
  (unless (%clops-gui-testing-p backend)
    (file-save-selector))
  nil)

(defmethod backend-present-about-dialog ((backend clops-gui-backend) info-plist)
  (unless (%clops-gui-testing-p backend)
    (let ((win (or (window backend) *basic-editor-window*)))
      (when win
        (apply #'gui-window:show-about-dialog win info-plist))))
  nil)

(defmethod backend-confirm-discard ((backend clops-gui-backend) prompt)
  (declare (ignore backend))
  (funcall *confirm-discard-modified-fn* prompt))

(defmethod backend-request-redraw ((backend clops-gui-backend) window &key full-p damage-rects log)
  (declare (ignore log))
  (let ((target-win (or window (and backend (window backend)))))
    (unless (or (eq *environment* :testing) (null target-win))
      (cond
        (full-p
         (gui-window:request-redraw target-win))
        (damage-rects
         (if (and (consp damage-rects) (consp (first damage-rects)))
             (dolist (rect damage-rects)
               (when rect
                 (gui-window:note-damage target-win rect)))
             (gui-window:note-damage target-win damage-rects)))
        (t
         (gui-window:request-redraw target-win)))))
  nil)

(defmethod backend-focus-editor ((backend clops-gui-backend) window)
  (let ((target-win (or window (and backend (window backend)))))
    (unless (or (eq *environment* :testing) (null target-win))
      (gui-window:focus-editor-area target-win)))
  nil)

(defmethod backend-quit ((backend clops-gui-backend))
  (unless (%clops-gui-testing-p backend)
    (let ((win (window backend)))
      (when win
        (gui-window:close-window win))))
  nil)

(defun start-clops-gui-editor (&key (testing nil) (background t))
  (setf *environment* (if testing :testing nil))
  (let* ((model (make-instance 'basic-editor-model))
         (backend (make-instance 'clops-gui-backend :model model))
         (experimental-window (make-instance 'basic-editor-window
                                             :testing testing
                                             :background background)))
    (setf (window backend) experimental-window
          *basic-editor-model* model
          *basic-editor-window* experimental-window
          *editor-backend* backend)
    (set-up experimental-window)
    (when (and (not testing) (not background))
      (setf gui-app:*lisp-app*
            (make-instance 'gui-app:lisp-app :window experimental-window))
      (gui-app:start-app gui-app:*lisp-app*))
    experimental-window))
