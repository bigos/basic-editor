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

(defun %note-editor-full-damage (lisp-window model)
  "Queue full-window damage for LISP-WINDOW using known window or model dimensions."
  (let* ((w (or (boxes:width lisp-window)
                (car (gui-window:dimensions lisp-window))
                (and model (world model) (boxes:width (world model)))
                600))
         (h (or (boxes:height lisp-window)
                (cdr (gui-window:dimensions lisp-window))
                (and model (world model) (boxes:height (world model)))
                400)))
    (gui-window:note-full-damage lisp-window w h)))

(defun %note-editor-motion-damage (lisp-window model prev-mouse-pos new-mouse-pos)
  "Queue damage around previous and new pointer overlay positions when visible."
  (declare (ignore model))
  (flet ((note-pos (pos)
           (when (and pos (car pos) (cdr pos))
             (multiple-value-bind (x y w h)
                 (%mouse-overlay-bounds (car pos) (cdr pos))
               (gui-window:note-damage
                lisp-window
                (list :x x :y y :w w :h h))))))
    (note-pos prev-mouse-pos)
    (note-pos new-mouse-pos)))

(defun %note-editor-target-damage (lisp-window model char-child)
  "Queue targeted damage for CHAR-CHILD and status/viewport area if available."
  (let ((char-rect (%box-damage-rect char-child 4))
        (container (and model (the-container model))))
    (when char-rect
      (gui-window:note-damage lisp-window char-rect))
    (when (and container
               (boxes:coordinates-absolute container)
               (boxes:width container)
               (boxes:height container))
      ;; Include status line band above viewport using shared status geometry
      (let* ((pad 2)
             (band-y (- *editor-status-y* pad))
             (band-h (+ *editor-status-height* (* 2 pad))))
        (gui-window:note-damage
         lisp-window
         (list :x (boxes:x (boxes:coordinates-absolute container))
               :y band-y
               :w (boxes:width container)
               :h band-h))))))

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
       (new-file model)
       (%note-editor-full-damage lisp-window model))
      ((equalp action "open")
       (format t "menu selected open~%")
       (gui-window-gtk:present-file-open-dialog))
      ((equalp action "save-as")
       (format t "menu selected save-as~%")
       (file-save-selector))
      ((equalp action "cut")
       (format t "menu selected cut~%")
       (cut-selection model)
       (%note-editor-full-damage lisp-window model))
      ((equalp action "copy")
       (format t "menu selected copy~%")
       (copy-selection model))
      ((equalp action "paste")
       (format t "menu selected paste~%")
       (paste-from-clipboard model)
       (%note-editor-full-damage lisp-window model))
      ((equalp action "quit")
       (format t "menu selected quit~%")
       (request-quit model))
      ((equalp action "about")
       (format t "menu selected about~%")
       (gui-window-gtk:present-about-dialog (about-dialog)))
      (t
       (format t "unhandled menu action ~S~%" action)))
    (unless (eq *environment* :testing)
      (gui-window:steal-focus lisp-window))))

(defun %compute-wrap-column (model container-width char-width)
  (if (and container-width
           char-width
           (> char-width 0))
      (let ((cols-in-container (floor (/ container-width char-width)))
            (margin-cols (case (text-wrap model)
                           (:trim 2)
                           (:wrap 3)
                           (t 3))))
        (max 1 (- cols-in-container margin-cols)))
      80))

(defun %log-hit-test (event button x y char-child)
  (let* ((abs-coords (and char-child (boxes:coordinates-absolute char-child)))
         (rel-coords (and char-child (boxes:coordinates-relative char-child))))
    (warn "~A mouse=(~S ~S) button=~S -> char=~S pos=~S rc=(~S ~S) rel=(~S ~S) abs=(~S ~S) wh=(~S ~S)"
          event
          x y
          button
          char-child
          (and char-child (pos char-child))
          (and char-child (row char-child))
          (and char-child (col char-child))
          (and rel-coords (boxes:x rel-coords))
          (and rel-coords (boxes:y rel-coords))
          (and abs-coords (boxes:x abs-coords))
          (and abs-coords (boxes:y abs-coords))
          (and char-child (boxes:width char-child))
          (and char-child (boxes:height char-child)))))

(defmethod process-event ((lisp-window basic-editor-window) event &rest args)
  (let ((model *basic-editor-model*))
    (case event
      (:timeout
       nil)
      (:motion
       (destructuring-bind ((x y)) args
         (let ((prev-pos (and model (mouse-position model))))
           (when model
             (setf (mouse-position model) (cons x y)))
           (gui-app:mouse-motion-enter lisp-window x y)
           (%note-editor-motion-damage lisp-window model prev-pos (cons x y))
           (when (and model
                      gui-app:*lisp-app*
                      (member 1 (gui-app:mouse-buttons gui-app:*lisp-app*))
                      (selection-anchor model))
             (let ((char-child-found (%find-character-under-mouse model)))
               (when char-child-found
                 (if (pos char-child-found)
                     (move-cursor-to-position model (pos char-child-found))
                     (move-cursor-to model
                                     (row char-child-found)
                                     (col char-child-found)))
                 (%note-editor-target-damage lisp-window model char-child-found)))))))
      (:motion-enter
       (destructuring-bind ((x y)) args
         (let ((prev-pos (and model (mouse-position model))))
           (when model
             (setf (mouse-position model) (cons x y)))
           (gui-app:mouse-motion-enter lisp-window x y)
           (%note-editor-motion-damage lisp-window model prev-pos (cons x y)))))
      (:motion-leave
       (let ((prev-pos (and model (mouse-position model))))
         (gui-app:mouse-motion-leave)
         (%note-editor-motion-damage lisp-window model prev-pos nil)))
      (:focus-enter
       nil)
      (:focus-leave
       nil)
      (:pressed
       (destructuring-bind ((button x y)) args
         (gui-app:mouse-button-pressed button)
         (let ((char-child-found (and model (%find-character-under-mouse model))))
           (if char-child-found
               (progn
                 (clear-selection model)
                 (if (pos char-child-found)
                     (move-cursor-to-position model (pos char-child-found))
                     (move-cursor-to model
                                     (row char-child-found)
                                     (col char-child-found)))
                 (when (eql button 1)
                   (ensure-selection-anchor model))
                 (%note-editor-full-damage lisp-window model))
               (%note-editor-full-damage lisp-window model)))))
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
         (when (and model (world model))
           (multiple-value-bind (bwidth bheight)
               (%editor-char-metrics)
             (declare (ignore bheight))
             (let ((container-width (%editor-content-width w)))
               (when (plusp bwidth)
                 (setf (wrap-at-column model)
                       (%compute-wrap-column model container-width bwidth))
                 (reload-text-structure model)))))
         (%note-editor-full-damage lisp-window model)))
      (:key-pressed
       (destructuring-bind ((entered key-name key-code mods)) args
         (handle-key-pressed entered key-name key-code mods lisp-window)
         (%note-editor-full-damage lisp-window model)
         (unless (eq *environment* :testing)
           (gui-window:steal-focus lisp-window))))
      (:menu-simple
       (destructuring-bind ((action)) args
         (%handle-menu-simple lisp-window action)))
      (otherwise
       (unless (eq event :key-released)
         (warn "not handled event ~S ~S" event args)))))

  (unless (eq *environment* :testing)
    (when (gui-window:has-pending-damage-p lisp-window)
      (gui-window:flush-damage lisp-window (format nil "EVENT_~A" event)))))
