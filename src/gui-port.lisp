(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; ========================== GUI Backend Port ================================

(defclass/std editor-backend ()
  ((model :std nil)))

(defclass/std headless-backend (editor-backend)
  ((clipboard-text :std "")
   (redraw-log :std '())))

(defparameter *editor-backend* (make-instance 'headless-backend)
  "Active GUI backend instance used by editor commands and event dispatch.")

(defgeneric backend-set-clipboard (backend text)
  (:documentation "Copy TEXT to the system or backend clipboard."))

(defgeneric backend-read-clipboard (backend on-text)
  (:documentation "Request clipboard text asynchronously or synchronously, calling (ON-TEXT string-or-nil)."))

(defgeneric backend-present-open-dialog (backend &key title initial-folder)
  (:documentation "Open a file selection dialog; completion is handled via open-file / cancel-open-file."))

(defgeneric backend-present-save-dialog (backend &key title initial-folder initial-file)
  (:documentation "Open a save file dialog; completion is handled via save-file / cancel-save-file."))

(defgeneric backend-present-about-dialog (backend info-plist)
  (:documentation "Display an About dialog using INFO-PLIST."))

(defgeneric backend-confirm-discard (backend prompt)
  (:documentation "Ask whether unsaved changes may be discarded for PROMPT; return non-nil to proceed."))

(defgeneric backend-request-redraw (backend window &key full-p damage-rects log)
  (:documentation "Request a full or partial redraw of WINDOW."))

(defgeneric backend-focus-editor (backend window)
  (:documentation "Focus the main editing surface for WINDOW."))

(defgeneric backend-quit (backend)
  (:documentation "Close application windows and exit."))

;;; Default / headless implementations

(defmethod backend-set-clipboard ((backend headless-backend) text)
  (setf (clipboard-text backend) text)
  text)

(defmethod backend-read-clipboard ((backend headless-backend) on-text)
  (when on-text
    (funcall on-text (clipboard-text backend))))

(defmethod backend-present-open-dialog ((backend headless-backend) &key title initial-folder)
  (declare (ignore title initial-folder))
  nil)

(defmethod backend-present-save-dialog ((backend headless-backend) &key title initial-folder initial-file)
  (declare (ignore title initial-folder initial-file))
  nil)

(defmethod backend-present-about-dialog ((backend headless-backend) info-plist)
  (declare (ignore info-plist))
  nil)

(defmethod backend-confirm-discard ((backend headless-backend) prompt)
  (declare (ignore backend prompt))
  t)

(defmethod backend-request-redraw ((backend headless-backend) window &key full-p damage-rects log)
  (push (list :window window :full-p full-p :damage-rects damage-rects :log log)
        (redraw-log backend))
  nil)

(defmethod backend-focus-editor ((backend headless-backend) window)
  (declare (ignore window))
  nil)

(defmethod backend-quit ((backend headless-backend))
  nil)
