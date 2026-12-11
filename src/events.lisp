(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; events =====================================================================

(defun %find-character-under-mouse (model)
  (let ((container (the-container model)))
    (when container
      (let* ((children (boxes:children container))
             (first-child-found (find-if #'boxes:mouse-over-p children))
             (candidate (or first-child-found
                            (when (and children (first children))
                              (find-if #'boxes:mouse-over-p
                                       (boxes:children (first children)))))))
        (when (and candidate (typep candidate 'basic-editor-character))
          candidate)))))

(defun %handle-menu-simple (lisp-window action)
  (let ((model *basic-editor-model*))
    (cond
      ((equalp action "new")
       (format t "menu selected new~%")
       (new-file model))
      ((equalp action "open")
       (format t "menu selected open~%")
       (gui-window-gtk:present-file-open-dialog))
      ((equalp action "save-as")
       (format t "menu selected save-as~%")
       (file-save-selector))
      ((equalp action "cut")
       (format t "menu selected cut~%")
       (cut-selection model))
      ((equalp action "copy")
       (format t "menu selected copy~%")
       (copy-selection model))
      ((equalp action "paste")
       (format t "menu selected paste~%")
       (paste-from-clipboard model))
      ((equalp action "quit")
       (format t "menu selected quit~%")
       (gui-window-gtk:close-all-windows-and-quit))
      ((equalp action "about")
       (format t "menu selected about~%")
       (gui-window-gtk:present-about-dialog (about-dialog)))
      (t
       (format t "unhandled menu action ~S~%" action)))
    (gui-window:steal-focus lisp-window)))

(defmethod process-event ((lisp-window basic-editor-window) event &rest args)
  (let ((model *basic-editor-model*))
    (case event
      (:timeout
       nil)
      (:motion
       (destructuring-bind ((x y)) args
         (setf (mouse-position model) (cons x y))
         (gui-app:mouse-motion-enter lisp-window x y)
         (when (and gui-app:*lisp-app*
                    (member 1 (gui-app:mouse-buttons gui-app:*lisp-app*))
                    (selection-anchor model))
           (let ((char-child-found (%find-character-under-mouse model)))
             (when (and char-child-found (pos char-child-found))
               (move-cursor-to model
                               (row char-child-found)
                               (col char-child-found)))))))
      (:motion-enter
       (destructuring-bind ((x y)) args
         (setf (mouse-position model) (cons x y))
         (gui-app:mouse-motion-enter lisp-window x y)))
      (:motion-leave
       (gui-app:mouse-motion-leave))
      (:focus-enter
       nil)
      (:focus-leave
       nil)
      (:pressed
       (destructuring-bind ((button x y)) args
         (gui-app:mouse-button-pressed button)
         ;; FIX: use mouse-buttons (list of held buttons) instead of removed mouse-button
         (warn "mouse state ~S ~S"
               (when gui-app:*lisp-app*
                 (gui-app:mouse-buttons gui-app:*lisp-app*))
               (list button x y))
         (let ((char-child-found (%find-character-under-mouse model)))
           (when char-child-found
             (warn "clicked ready to move cursor ~S" char-child-found)
             (clear-selection model)
             (move-cursor-to model
                             (row char-child-found)
                             (col char-child-found))
             (when (eql button 1)
               (ensure-selection-anchor model))))))
      (:released
       (destructuring-bind ((button x y)) args
         (gui-app:mouse-button-released button)
         ;; FIX: use mouse-buttons (list of held buttons) instead of removed mouse-button
         (warn "mouse state released ~S ~S"
               (when gui-app:*lisp-app*
                 (gui-app:mouse-buttons gui-app:*lisp-app*))
               (list button x y))))
      (:scroll
       nil)
      (:resize
       (destructuring-bind ((w h)) args
         (unless (eq *environment* :testing)
           (gui-window:window-resize w h lisp-window))
         (setf (width lisp-window) w
               (height lisp-window) h)
         (when (world model)
           (let* ((font-size 18)
                  (text-for-size "pOly()/_")
                  (text-data (text-size text-for-size font-size))
                  (bwidth (floor (/ (getf text-data :width)
                                    (length text-for-size))))
                  (container (the-container model)))
             (when (and (> bwidth 0) container (width container))
               (setf (wrap-at-column model)
                     (floor (/ (width container) bwidth)))
               (reload-text-structure model))))))
      (:key-pressed
       (destructuring-bind ((entered key-name key-code mods)) args
         (handle-key-pressed entered key-name key-code mods lisp-window)))
      (:menu-simple
       (destructuring-bind ((action)) args
         (%handle-menu-simple lisp-window action)))
      (otherwise
       (unless (eq event :key-released)
         (warn "not handled event ~S ~S" event args)))))

  (unless (eq *environment* :testing)
    (gui-window:redraw-canvas lisp-window (format nil "EVENT_~A" event))))
