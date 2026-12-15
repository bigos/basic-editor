(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

(defparameter *basic-editor-window* nil
  "The active editor window instance.")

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
    (gui-window-gtk:present-about-dialog info-plist))
  nil)

(defmethod backend-confirm-discard ((backend clops-gui-backend) prompt)
  (declare (ignore backend))
  (funcall *confirm-discard-modified-fn* prompt))

(defmethod backend-request-redraw ((backend clops-gui-backend) window &key full-p damage-rects log)
  (let ((target-win (or window (and backend (window backend)))))
    (unless (or (eq *environment* :testing) (null target-win))
      (cond
        (full-p
         (gui-window:redraw-canvas target-win log))
        (damage-rects
         (if (and (consp damage-rects) (consp (first damage-rects)))
             (dolist (rect damage-rects)
               (when rect
                 (gui-window:note-damage target-win rect)))
             (gui-window:note-damage target-win damage-rects))
         (gui-window:flush-damage target-win log))
        (t
         (gui-window:redraw-canvas target-win log)))))
  nil)

(defmethod backend-focus-editor ((backend clops-gui-backend) window)
  (let ((target-win (or window (and backend (window backend)))))
    (unless (or (eq *environment* :testing) (null target-win))
      (gui-window:steal-focus target-win)))
  nil)

(defmethod backend-quit ((backend clops-gui-backend))
  (unless (%clops-gui-testing-p backend)
    (gui-window-gtk:close-all-windows-and-quit))
  nil)

(defun start-clops-gui-editor (&key (testing nil) (background t))
  (setf *environment* (if testing :testing :development))
  (let* ((model (make-instance 'basic-editor-model))
         (backend (make-instance 'clops-gui-backend :model model))
         (experimental-window (make-instance 'basic-editor-window)))
    (setf (window backend) experimental-window
          *basic-editor-model* model
          *basic-editor-window* experimental-window
          *editor-backend* backend)
    (setf gui-app:*client*
          (make-instance 'gui-app:client
                         :process-event (lambda (win ev &rest args)
                                          (apply #'process-event win ev (list args)))
                         :draw #'draw-window
                         :menu-bar #'menu-bar
                         :open-file #'open-file
                         :cancel-open #'cancel-open-file
                         :save-file #'save-file
                         :cancel-save #'cancel-save-file))
    (if testing
        (let ((app (gui-app:make-lisp-app nil)))
          (setf gui-app:*lisp-app* app)
          (gui-window-gtk:window-creation-from-simulation :test-window experimental-window))
        (if background
            (gui-window-gtk:window-main-async experimental-window)
            (gui-window-gtk:window-main experimental-window)))
    experimental-window))
