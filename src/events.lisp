(defmethod process-event ((lisp-window basic-editor-window) event &rest args)
  (let* ((model *basic-editor-model*)
         (ev-args (if (and (= (length args) 1) (consp (first args)))
                      (first args)
                      args))
         (redraw-mode nil)
         (damage-rects '()))
    (case event
      (:timeout
       nil)
      (:motion
       (destructuring-bind (x y) ev-args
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
       (destructuring-bind (x y) ev-args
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
       (destructuring-bind (button x y) ev-args
         (gui-app:mouse-button-pressed button)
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
       (destructuring-bind (button x y) ev-args
         (gui-app:mouse-button-released button)
         (warn "mouse state released ~S ~S"
               (when gui-app:*lisp-app*
                 (gui-app:mouse-buttons gui-app:*lisp-app*))
               (list button x y))))
      (:scroll
       nil)
      (:resize
       (destructuring-bind (w h) ev-args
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
         (setf redraw-mode :full)))
      (:key-pressed
       (destructuring-bind (entered key-name key-code mods) ev-args
         (handle-key-pressed entered key-name key-code mods lisp-window)
         (backend-focus-editor *editor-backend* lisp-window)
         (setf redraw-mode :full)))
      (:menu-simple
       (destructuring-bind (action) ev-args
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
