(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; ========================== Custom Backend Template =========================

(defclass/std custom-backend (editor-backend)
  ((window :std nil)
   (clipboard-buffer :std "")))

(defmethod backend-set-clipboard ((backend custom-backend) text)
  (setf (clipboard-buffer backend) text)
  text)

(defmethod backend-read-clipboard ((backend custom-backend) on-text)
  (when on-text
    (funcall on-text (clipboard-buffer backend))))

(defmethod backend-present-open-dialog ((backend custom-backend) &key title initial-folder)
  (declare (ignore title initial-folder))
  ;; Call (open-file (cons :selected path)) or (cancel-open-file :cancelled)
  nil)

(defmethod backend-present-save-dialog ((backend custom-backend) &key title initial-folder initial-file)
  (declare (ignore title initial-folder initial-file))
  ;; Call (save-file (cons :selected path)) or (cancel-save-file :cancelled)
  nil)

(defmethod backend-present-about-dialog ((backend custom-backend) info-plist)
  (declare (ignore info-plist))
  nil)

(defmethod backend-confirm-discard ((backend custom-backend) prompt)
  (funcall *confirm-discard-modified-fn* prompt))

(defmethod backend-request-redraw ((backend custom-backend) window &key full-p damage-rects log)
  (declare (ignore window full-p damage-rects log))
  ;; Trigger canvas repaint in the custom toolkit
  nil)

(defmethod backend-focus-editor ((backend custom-backend) window)
  (declare (ignore window))
  ;; Focus the editor widget in the custom toolkit
  nil)

(defmethod backend-quit ((backend custom-backend))
  ;; Close window(s) and stop the custom toolkit event loop
  nil)

(defun start-custom-editor (&key (window nil))
  (let* ((model (make-instance 'basic-editor-model))
         (backend (make-instance 'custom-backend
                                 :model model
                                 :window window)))
    (setf *basic-editor-model* model
          *editor-backend* backend)
    (values model backend)))
