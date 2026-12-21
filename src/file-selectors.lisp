(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; file selectors -------------------------------------------------------------

(defun %uri-or-path->filepath (uri-or-path)
  (when uri-or-path
    (check-type uri-or-path string)
    (let ((prefix "file://"))
      (if (alexandria:starts-with-subseq prefix uri-or-path)
          (subseq uri-or-path (length prefix))
          uri-or-path))))

(defun extract-filepath (current-file-pair)
  (assert (eql (car current-file-pair) :selected))
  (assert (stringp (cdr current-file-pair)))
  (%uri-or-path->filepath (cdr current-file-pair)))

(defun %model-filepath (model)
  (let ((cf (and model (current-file model))))
    (when cf
      (if (consp cf)
          (extract-filepath cf)
          (%uri-or-path->filepath cf)))))

(defun open-file-dialog (&optional (model *basic-editor-model*))
  (let ((fn (host-ops-open-dialog-fn (model-host-ops model))))
    (when fn (funcall fn))))

(defun open-file (current-file-pair &optional (model *basic-editor-model*))
  (ecase (car current-file-pair)
    (:cancelled
     nil)
    (:selected
     (let ((clean-filepath (extract-filepath current-file-pair)))
       (when (or (null model)
                 (not (modified-p model))
                 (%confirm-discard-modified
                  model
                  (format nil "Discard unsaved changes and open ~A?" clean-filepath)))
         (let ((text-content (alexandria:read-file-into-string clean-filepath)))
           (when model
             (clear-selection model)
             (setf (current-file model) (cons :selected (format nil "file://~A" clean-filepath)))
             (setf (text model) (sy:rope text-content))
             (setf (modified-p model) nil
                   (undo-stack model) nil
                   (redo-stack model) nil)
             (reload-text-structure model)
             (move-cursor-to-position model 0)
             (setf *goal-col* nil)
             (when (view-port model)
               (setf (first-line (view-port model)) 0
                     (first-column (view-port model)) 0)))
           t))))))

(defun cancel-open-file (ddd)
  (warn "Closed open file ~s" ddd))

(defun save-file (current-file-pair &optional (model *basic-editor-model*))
  (ecase (car current-file-pair)
    (:cancelled
     nil)
    (:selected
     (let* ((clean-filepath (extract-filepath current-file-pair))
            (existing-path (%model-filepath model)))
       (if (string= clean-filepath (or existing-path ""))
           (warn "going to save ~S" clean-filepath)
           (warn "going to save AS ~S" clean-filepath))
       (when model
         (setf (current-file model) (cons :selected (format nil "file://~A" clean-filepath)))
         (alexandria:write-string-into-file
          (%text->string (text model))
          clean-filepath
          :if-exists :supersede
          :if-does-not-exist :create)
         (setf (modified-p model) nil))))))

(defun save-current-file (&optional (model *basic-editor-model*))
  (let ((path (%model-filepath model)))
    (if (and path (plusp (length path)))
        (save-file (cons :selected path) model)
        (file-save-selector model))))

(defun cancel-save-file (ddd)
  (warn "Closed save file ~s" ddd))

(defun file-save-selector (&optional (model *basic-editor-model*))
  (let* ((ops (model-host-ops model))
         (save-fn (host-ops-save-dialog-fn ops))
         (current-file-pair (and model (current-file model))))
    (when save-fn
      (if (and current-file-pair (consp current-file-pair))
          (let* ((current-file (extract-filepath current-file-pair))
                 (abs-path (uiop/pathname:absolute-pathname-p current-file))
                 (folder (when abs-path
                           (format nil "~A" (uiop/pathname:pathname-directory-pathname abs-path)))))
            (funcall save-fn
                     :title "Save me AS"
                     :initial-folder folder
                     :initial-file current-file))
          (funcall save-fn :title "Save me As")))))
