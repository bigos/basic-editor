(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; events =====================================================================

(defun %box-damage-rect (box &optional (pad 4))
  "Return a normalized damage rect plist for BOX (with optional PAD), or NIL."
  (when (and box
             (boxes:coordinates-absolute box)
             (boxes:width box)
             (boxes:height box))
    (let* ((ax (boxes:x (boxes:coordinates-absolute box)))
           (ay (boxes:y (boxes:coordinates-absolute box)))
           (w (boxes:width box))
           (h (boxes:height box))
           (rect (list :x ax :y ay :w w :h h)))
      (if (and pad (> pad 0))
          (gui-drawing:expand-damage-rect rect pad)
          (gui-drawing:normalize-damage-rect rect)))))

(defun %collect-motion-damage-rects (model prev-mouse-pos new-mouse-pos)
  "Return a list of damage rect plists around previous and new pointer positions."
  (declare (ignore model))
  (let ((rects '()))
    (flet ((push-pos (pos)
             (when (and pos (car pos) (cdr pos))
               (let ((mx (car pos))
                     (my (cdr pos)))
                 ;; Matches render-mouse polygon span (+50 x, +50 y, +6..+15 offsets)
                 (push (list :x (- mx 4)
                             :y (- my 4)
                             :w 74
                             :h 74)
                       rects)))))
      (push-pos prev-mouse-pos)
      (push-pos new-mouse-pos))
    (nreverse rects)))

(defun %collect-target-damage-rects (model char-child)
  "Return targeted damage rect plists for CHAR-CHILD and status/viewport area."
  (let ((rects '())
        (char-rect (%box-damage-rect char-child 4))
        (container (and model (the-container model))))
    (when char-rect
      (push char-rect rects))
    (when (and container
               (boxes:coordinates-absolute container)
               (boxes:width container)
               (boxes:height container))
      ;; Include status line band above viewport (y ~ 50..80 in draw-window)
      (push (list :x (boxes:x (boxes:coordinates-absolute container))
                  :y 48
                  :w (boxes:width container)
                  :h 36)
            rects))
    (nreverse rects)))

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
       (when (new-file model)
         (backend-request-redraw *editor-backend* lisp-window :full-p t)))
      ((equalp action "open")
       (format t "menu selected open~%")
       (backend-present-open-dialog *editor-backend*))
      ((equalp action "save-as")
       (format t "menu selected save-as~%")
       (file-save-selector))
      ((equalp action "cut")
       (format t "menu selected cut~%")
       (when (cut-selection model)
         (backend-request-redraw *editor-backend* lisp-window :full-p t)))
      ((equalp action "copy")
       (format t "menu selected copy~%")
       (copy-selection model))
      ((equalp action "paste")
       (format t "menu selected paste~%")
       (when (paste-from-clipboard model)
         (backend-request-redraw *editor-backend* lisp-window :full-p t)))
      ((equalp action "quit")
       (format t "menu selected quit~%")
       (backend-quit *editor-backend*))
      ((equalp action "about")
       (format t "menu selected about~%")
       (backend-present-about-dialog *editor-backend* (about-dialog)))
      (t
       (format t "unhandled menu action ~S~%" action)))
    (backend-focus-editor *editor-backend* lisp-window)))

(defun %compute-wrap-column (model container-width char-width)
  (if (and container-width
           char-width
           (> char-width 0))
      (max 1
           (- (floor (/ container-width 10))
              (case (text-wrap model)
                (:trim 2)
                (:wrap 3)
                (t 3))))
      80))

(defmethod process-event ((lisp-window basic-editor-window) event &rest args)
  (let ((model *basic-editor-model*)
        (redraw-mode nil)
        (damage-rects '()))
    (case event
      (:timeout
       nil)
      (:motion
       (destructuring-bind ((x y)) args
         (let ((prev-pos (and model (mouse-position model))))
           (when model
             (setf (mouse-position model) (cons x y)))
           (gui-app:mouse-motion-enter lisp-window x y)
           (setf damage-rects
                 (nconc damage-rects
                        (%collect-motion-damage-rects model prev-pos (cons x y))))
           (when (and model
                      gui-app:*lisp-app*
                      (member 1 (gui-app:mouse-buttons gui-app:*lisp-app*))
                      (selection-anchor model))
             (let ((char-child-found (%find-character-under-mouse model)))
               (when (and char-child-found (pos char-child-found))
                 (move-cursor-to model
                                 (row char-child-found)
                                 (col char-child-found))
                 (setf damage-rects
                       (nconc damage-rects
                              (%collect-target-damage-rects model char-child-found))))))
           (when damage-rects
             (setf redraw-mode :partial)))))
      (:motion-enter
       (destructuring-bind ((x y)) args
         (let ((prev-pos (and model (mouse-position model))))
           (when model
             (setf (mouse-position model) (cons x y)))
           (gui-app:mouse-motion-enter lisp-window x y)
           (setf damage-rects (%collect-motion-damage-rects model prev-pos (cons x y)))
           (when damage-rects
             (setf redraw-mode :partial)))))
      (:motion-leave
       (let ((prev-pos (and model (mouse-position model))))
         (gui-app:mouse-motion-leave)
         (setf damage-rects (%collect-motion-damage-rects model prev-pos nil))
         (when damage-rects
           (setf redraw-mode :partial))))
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
         (let ((char-child-found (and model (%find-character-under-mouse model))))
           (when char-child-found
             (warn "clicked ready to move cursor ~S" char-child-found)
             (clear-selection model)
             (move-cursor-to model
                             (row char-child-found)
                             (col char-child-found))
             (when (eql button 1)
               (ensure-selection-anchor model))
             (setf damage-rects (%collect-target-damage-rects model char-child-found))
             (when damage-rects
               (setf redraw-mode :partial))))))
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
       (let ((dims (if (and (= (length args) 1) (consp (first args)))
                       (first args)
                       args)))
         (destructuring-bind (w h) dims
           (unless (eq *environment* :testing)
             (gui-window:window-resize w h lisp-window))
           (setf (width lisp-window) w
                 (height lisp-window) h)
           (when (and model (world model))
             (let* ((font-size 18)
                    (text-for-size "pOly()/_")
                    (text-data (text-size text-for-size font-size))
                    (bwidth (floor (/ (getf text-data :width)
                                      (length text-for-size))))
                    ;; The viewport's text container will be (max 20 (- w 40)) wide.
                    (container-width (max 20 (- w 40))))
               (when (plusp bwidth)
                 (setf (wrap-at-column model)
                       (%compute-wrap-column model container-width bwidth))
                 (reload-text-structure model))))
           (setf redraw-mode :full))))
      (:key-pressed
       (destructuring-bind ((entered key-name key-code mods)) args
         (handle-key-pressed entered key-name key-code mods lisp-window)
         (backend-focus-editor *editor-backend* lisp-window)
         (setf redraw-mode :full)))
      (:menu-simple
       (destructuring-bind ((action)) args
         (%handle-menu-simple lisp-window action)))
      (otherwise
       (unless (eq event :key-released)
         (warn "not handled event ~S ~S" event args))))

    (when redraw-mode
      (backend-request-redraw *editor-backend*
                              lisp-window
                              :full-p (eq redraw-mode :full)
                              :damage-rects (when (eq redraw-mode :partial)
                                              damage-rects)
                              :log (format nil "EVENT_~A" event)))))
