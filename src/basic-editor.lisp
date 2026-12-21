(declaim (optimize (speed 0) (safety 3) (debug 3)))
;;; basic-editor

;; (ql:quickload :basic-editor)
;; (basic-editor:main)
;; (warn "hello")

(in-package #:basic-editor)
;; (setf *break-on-signals* t)
;; (setf *print-circle* t)

;;; minimal window -------------------------------------------------------------
(defun print-object-inner (obj stream)
  (print-unreadable-object (obj stream :type t :identity t)
    #+sbcl
    (format stream "~a"
            (loop for sl in (sb-mop:class-slots (class-of obj))
                  for slot-name = (sb-mop:slot-definition-name sl)
                  collect (cons slot-name
                                (if (slot-boundp obj slot-name)
                                    (format nil "~S" (slot-value obj slot-name))
                                    "---unbound---"))))
    #-sbcl
    (format stream "~S" (type-of obj))))

(defmethod print-object ((obj basic-editor-character) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~s" (list
                         :rel
                         (boxes:x (boxes:coordinates-relative obj))
                         (boxes:y (boxes:coordinates-relative obj))
                         :wh
                         (boxes:width obj)
                         (boxes:height obj)
                         :row/col
                         (row obj)
                         (col obj)
                         :out
                         (outside obj)))))

(defmethod print-object ((obj text-row) stream)
  (print-object-inner obj stream))

;;; ============================================================================

(defun %text->string (text)
  (cond
    ((null text) "")
    ((stringp text) text)
    (t (sy:rope-string text))))

(defun %text-length (text)
  (cond
    ((null text) 0)
    ((stringp text) (length text))
    (t
     (let* ((pkg (find-package :sy))
            (sym (and pkg (find-symbol "ROPE-LENGTH" pkg))))
       (if (and sym (fboundp sym))
           (funcall (symbol-function sym) text)
           (length (%text->string text)))))))

(defun print-text-stats (model)
  (let ((rx (sample-text-stats model))
        (txt (%text->string (text model))))
    (loop for r being the hash-value of rx
          do (let ((rtext (row-text r txt)))
               (format t "row ~S - ~S~%"
                       (row r)
                       rtext)))))

(defmethod row-text ((row text-row) text)
  (let ((str (%text->string text)))
    (subseq str
            (min (home row) (length str))
            (min (end row) (length str)))))

(defmethod the-container ((model basic-editor-model))
  (when (world model)
    (first (boxes:children (world model)))))

(defun model-characters (model)
  (let ((container (the-container model)))
    (when container
      (let ((box-index 0)
            (container-children (boxes:children container)))
        (when (< box-index (length container-children))
          (boxes:children (elt container-children box-index)))))))

;;; ----------------------------------------------------------------------------
(defparameter *confirm-discard-modified-fn*
  (lambda (prompt)
    (declare (ignore prompt))
    t)
  "Function of one argument (PROMPT) returning non-nil to discard unsaved changes.")

(defun %call-gtk-confirm-dialog (prompt)
  (let* ((pkg (find-package :gui-window-gtk))
         (sym (and pkg (find-symbol "CONFIRM-DIALOG" pkg))))
    (when (and sym (fboundp sym))
      (funcall (symbol-function sym)
               :title "Unsaved Changes"
               :message prompt))))

(defun %confirm-discard-modified (model prompt)
  (if (or (null model) (not (modified-p model)))
      t
      (if (eq *environment* :testing)
          (funcall *confirm-discard-modified-fn* prompt)
          (or (%call-gtk-confirm-dialog prompt)
              (funcall *confirm-discard-modified-fn* prompt)))))

(defmethod initialize-instance :after ((model basic-editor-model) &key)
  (new-file model :force t)
  (assert (equal "" (%text->string (text model)))))

(defun new-file (model &key (force nil))
  (when (or force
            (%confirm-discard-modified
             model
             "Discard unsaved changes and create a new file?"))
    (clear-selection model)
    (setf (text model) (sy:rope ""))
    (reload-text-structure model)
    (move-cursor-to-position model 0)
    (when (and model (view-port model))
      (setf (first-line (view-port model)) 0
            (first-column (view-port model)) 0))
    (setf (current-file model) nil
          (modified-p model) nil
          (undo-stack model) nil
          (redo-stack model) nil)
    t))

(defun %call-app-quit ()
  "Close every GTK window and quit the application. No-op outside GTK or in testing."
  (unless (eq *environment* :testing)
    (let* ((pkg (find-package :gui-window-gtk))
           (sym (and pkg (find-symbol "CLOSE-ALL-WINDOWS-AND-QUIT" pkg))))
      (when (and sym (fboundp sym))
        (funcall (symbol-function sym))))))

(defun request-quit (&optional (model *basic-editor-model*) &key (force nil))
  (when (or force
            (%confirm-discard-modified
             model
             "Discard unsaved changes and quit?"))
    (%call-app-quit)
    t))

(defun %status-filename (model)
  (let* ((cf (and model (slot-boundp model 'current-file) (current-file model)))
         (raw (cond
                ((null cf) nil)
                ((consp cf) (cdr cf))
                (t cf)))
         (clean (%uri-or-path->filepath raw)))
    (if (and clean (plusp (length clean)))
        (let ((name (file-namestring (pathname clean))))
          (if (and name (plusp (length name))) name clean))
        "[No Name]")))

(defun format-status-line (&optional (model *basic-editor-model*))
  (if (null model)
      "[No Name]  L1:C1"
      (let* ((dirty-mark (if (modified-p model) "*" " "))
             (fname (%status-filename model))
             (cur (and (slot-boundp model 'cursor) (cursor model)))
             (line (1+ (or (and cur (row cur)) 0)))
             (col (1+ (or (and cur (col cur)) 0)))
             (wrap (and (slot-boundp model 'text-wrap) (text-wrap model))))
        (if wrap
            (format nil "~A~A  L~D:C~D  [~A]" dirty-mark fname line col wrap)
            (format nil "~A~A  L~D:C~D" dirty-mark fname line col)))))

(defun format-window-title (&optional (model *basic-editor-model*))
  (let* ((dirty (and model (modified-p model)))
         (fname (%status-filename model))
         (prefix (if dirty "* " "")))
    (format nil "~A~A — Basic-Editor" prefix fname)))

;;; ----------------------------------------------------------------------------
(defmethod previous-row ((text-structure text-structure) (cursor cursor))
  (gethash (1- (row cursor)) (data text-structure)))

(defmethod current-row ((text-structure text-structure) (cursor cursor))
  (gethash (row cursor) (data text-structure)))

(defmethod next-row ((text-structure text-structure) (cursor cursor))
  (gethash (1+ (row cursor)) (data text-structure)))

(defmethod last-row ((text-structure text-structure))
  (let ((the-data (data text-structure)))
    (gethash (1- (hash-table-count the-data)) the-data)))

(defmethod nth-row ((text-structure text-structure) nth)
  (gethash nth (data text-structure)))

;;; ----------------------------------------------------------------------------

(defmethod wrap-toggle ((model basic-editor-model))
  (setf (text-wrap model) (ecase (text-wrap model)
                            (:trim :wrap)
                            (:wrap :trim))))

(defun sample-text-stats (model)
  "Build the row hash. In :WRAP mode, walk line-by-line and wrap at
WRAP-AT-COLUMN into visual rows. In :TRIM mode, emit one row per logical
line. HOME is the offset of a row's first char; END is one past its last char
(including any terminating newline). Empty text yields one empty row."
  (let* ((text (%text->string (text model)))
         (wrap-p (eq (text-wrap model) :wrap))
         (wrap-col (max 1 (or (wrap-at-column model) 80)))
         (lines-hash (make-hash-table :test #'eql))
         (len (length text))
         (pos 0)
         (row 0))
    (labels ((emit (home end)
               (setf (gethash row lines-hash)
                     (make-instance 'text-row
                                    :row row
                                    :home home
                                    :end end
                                    :ends-with-newline
                                    (and (plusp end)
                                         (<= end len)
                                         (char= #\Newline (char text (1- end))))))
               (incf row)))
      (if (zerop len)
          (emit 0 0)
          (loop while (< pos len)
                for nl = (position #\Newline text :start pos)
                for line-end = (or nl len)
                for row-end  = (if nl (1+ nl) len)
                for line-len = (- line-end pos)
                do (cond
                     ((or (not wrap-p) (<= line-len wrap-col))
                      (emit pos row-end))
                     (t
                      (loop for start from pos below line-end by wrap-col
                            for last = (>= (+ start wrap-col) line-end)
                            do (emit start
                                     (if last
                                         row-end
                                         (+ start wrap-col))))))
                   (setf pos row-end)))
      lines-hash)))

(defmethod reload-text-structure ((model basic-editor-model))
  (setf (text-structure model) (make-instance 'text-structure
                                              :data (sample-text-stats model))))

;;; ----------------------------------------------------------------------------
(defmethod find-cursor-position ((model basic-editor-model))
  (let ((cur-row (current-row (text-structure model) (cursor model))))
    (when cur-row
      (+ (col (cursor model))
         (home cur-row)))))

(defun %min-or-nil (seq key-fn)
  (when seq
    (loop for item in seq
          minimize (funcall key-fn item))))

(defun %max-or-nil (seq key-fn)
  (when seq
    (loop for item in seq
          maximize (funcall key-fn item))))

(defmethod find-first-visible-row ((model basic-editor-model))
  (%min-or-nil (seen-chars model) #'row))

(defmethod find-last-visible-row ((model basic-editor-model))
  (%max-or-nil (seen-chars model) #'row))

(defmethod find-first-visible-col ((model basic-editor-model))
  (%min-or-nil (seen-chars model) #'col))

(defmethod find-last-visible-col ((model basic-editor-model))
  (%max-or-nil (seen-chars model) #'col))

(defmethod find-page-rows ((model basic-editor-model))
  (let ((first-r (find-first-visible-row model))
        (last-r (find-last-visible-row model)))
    (if (and first-r last-r)
        (- last-r first-r)
        0)))

;;; main =======================================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "File"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "New" "new")
        (gui-menu:prepare-item-simple lisp-window app menu "Open" "open")
        (gui-menu:prepare-item-simple lisp-window app menu "Save" "save")
        (gui-menu:prepare-item-simple lisp-window app menu "Save As" "save-as")))
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit"))))
     (gui-menu:prepare-submenu
      "Edit"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Undo" "undo")
        (gui-menu:prepare-item-simple lisp-window app menu "Redo" "redo")
        (gui-menu:prepare-item-simple lisp-window app menu "Cut" "cut")
        (gui-menu:prepare-item-simple lisp-window app menu "Copy" "copy")
        (gui-menu:prepare-item-simple lisp-window app menu "Paste" "paste"))))

     (gui-menu:prepare-submenu
      "Help"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "About" "about")))))
    (values menu)))

(defun about-dialog ()
  (list :authors (list "Jacek Podkanski")
        :website "https://github.com/bigos/basic-editor"
        :program-name "Basic Editor"
        :comments (format nil "~A~%~A"
                          "Basic Editor"
                          "A sample editor experiment written in SBCL Common Lisp")
        :license "Public Domain"
        :system-information (format nil "~A~%~A~%~A~%~A~%~A~%"
                                    (lisp-implementation-type)
                                    (lisp-implementation-version)
                                    (uiop/os:detect-os)
                                    (uiop/os:architecture)
                                    (uiop/os:implementation-identifier))
        :logo-icon-name "applications-development"))

(defun main (&key (testing nil) (background t))
  (setf
   gui-app:*client*
   (make-instance 'gui-app:client
                  :process-event 'basic-editor:process-event
                  :draw          'basic-editor:draw-window
                  :menu-bar      'basic-editor:menu-bar
                  :open-file     'basic-editor:open-file
                  :cancel-open   'basic-editor:cancel-open-file
                  :save-file     'basic-editor:save-file
                  :cancel-save   'basic-editor:cancel-save-file)
   gui-window-gtk:*initial-window-width* 600
   gui-window-gtk:*initial-window-height* 400
   gui-window-gtk:*initial-title* "Basic-Editor"
   *basic-editor-model* (make-instance 'basic-editor-model)
   boxes:*model* *basic-editor-model*)

  (if testing
      (let ((experimental-window (make-instance 'basic-editor-window)))
        (setf *environment* :testing)
        (setf (gui-window:gir-window experimental-window) :testing)
        (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
        (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
        experimental-window)
      (progn
        (setf *environment* :development)
        (if background
            (gui-window-gtk:window-main-async (make-instance 'basic-editor-window))
            (gui-window-gtk:window-main (make-instance 'basic-editor-window))))))

(-> experiment () null)
(defun experiment ()
  (let ((ew (main :testing t)))
    (process-event ew :resize '(400 500))
    (process-event ew :motion-enter '(0 0))
    (process-event ew :motion '(10 10))
    nil))

;;; =========================== undo / redo ====================================
(defun %make-editor-snapshot (model)
  (list :text (%text->string (text model))
        :pos (or (and (cursor model) (text-position (cursor model))) 0)
        :modified-p (modified-p model)))

(defun %push-undo-snapshot (model)
  (when (and model (cursor model))
    (push (%make-editor-snapshot model) (undo-stack model))
    (setf (redo-stack
