(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; ========================== clops-gui Adapter ===============================

(defclass/std clops-gui-backend (editor-backend)
  ((window :std nil)
   (testing-p :std nil)))

(defmethod backend-set-clipboard ((backend clops-gui-backend) text)
  (gui-window-gtk:clipboard-set-text text))

(defmethod backend-read-clipboard ((backend clops-gui-backend) on-text)
  (gui-window-gtk:clipboard-read-text on-text))

(defmethod backend-present-open-dialog ((backend clops-gui-backend) &key title initial-folder)
  (declare (ignore title initial-folder))
  (gui-window-gtk:present-file-open-dialog))

(defmethod backend-present-save-dialog ((backend clops-gui-backend) &key title initial-folder initial-file)
  (gui-window-gtk:present-file-save-dialog
   :title (or title "Save me As")
   :initial-folder initial-folder
   :initial-file initial-file))

(defmethod backend-present-about-dialog ((backend clops-gui-backend) info-plist)
  (gui-window-gtk:present-about-dialog info-plist))

(defmethod backend-confirm-discard ((backend clops-gui-backend) prompt)
  (if (or (testing-p backend) (eq *environment* :testing))
      (funcall *confirm-discard-modified-fn* prompt)
      (let* ((pkg (find-package :gui-window-gtk))
             (sym (and pkg (find-symbol "CONFIRM-DIALOG" pkg)))
             (gtk-res (when (and sym (fboundp sym))
                        (funcall (symbol-function sym)
                                 :title "Unsaved Changes"
                                 :message prompt))))
        (or gtk-res
            (funcall *confirm-discard-modified-fn* prompt)))))

(defmethod backend-request-redraw ((backend clops-gui-backend) window &key full-p damage-rects log)
  (unless (or (testing-p backend) (eq *environment* :testing))
    (cond
      (full-p
       (let* ((m (model backend))
              (w (or (and window (boxes:width window))
                     (and window (car (gui-window:dimensions window)))
                     (and m (world m) (boxes:width (world m)))
                     600))
              (h (or (and window (boxes:height window))
                     (and window (cdr (gui-window:dimensions window)))
                     (and m (world m) (boxes:height (world m)))
                     400)))
         (when window
           (gui-window:note-full-damage window w h))))
      (damage-rects
       (when window
         (gui-window:note-damage window damage-rects))))
    (when (and window (gui-window:has-pending-damage-p window))
      (gui-window:flush-damage window log))))

(defmethod backend-focus-editor ((backend clops-gui-backend) window)
  (unless (or (testing-p backend) (eq *environment* :testing))
    (when window
      (gui-window:steal-focus window))))

(defmethod backend-quit ((backend clops-gui-backend))
  (unless (or (testing-p backend) (eq *environment* :testing))
    (gui-window-gtk:close-all-windows-and-quit)))

(defun start-clops-gui-editor (&key (testing nil) (background t))
  (let* ((model (make-instance 'basic-editor-model))
         (backend (make-instance 'clops-gui-backend
                                 :model model
                                 :testing-p testing)))
    (setf *basic-editor-model* model
          boxes:*model* model
          *editor-backend* backend
          gui-app:*client*
          (make-instance 'gui-app:client
                         :process-event 'basic-editor:process-event
                         :draw 'basic-editor:draw-window
                         :menu-bar 'basic-editor:menu-bar
                         :open-file 'basic-editor:open-file
                         :cancel-open 'basic-editor:cancel-open-file
                         :save-file 'basic-editor:save-file
                         :cancel-save 'basic-editor:cancel-save-file)
          gui-window-gtk:*initial-window-width* 600
          gui-window-gtk:*initial-window-height* 400
          gui-window-gtk:*initial-title* "Basic-Editor")
    (if testing
        (let ((win (make-instance 'basic-editor-window)))
          (setf *environment* :testing
                (window backend) win
                (gui-window:gir-window win) :testing
                gui-app:*lisp-app* (gui-app:make-lisp-app nil))
          (gui-window-gtk:window-creation-from-simulation :testing win)
          win)
        (let ((win (make-instance 'basic-editor-window)))
          (setf *environment* :development
                (window backend) win)
          (if background
              (gui-window-gtk:window-main-async win)
              (gui-window-gtk:window-main win))))))
