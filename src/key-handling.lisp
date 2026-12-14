(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; key handling ===============================================================

(defun key-handling-f1-help ()
  (warn "------------ F1 Help --------------------")
  (warn "F1 = help")
  (warn "Ctrl Shift D = interactive debugger")
  (warn "F7 = stats")
  (warn "F8 = debug")
  (warn "F9 = examine model")
  (warn "Alt-n = new file")
  (warn "Alt-f = open file")
  (warn "Alt-s = save file")
  (warn "Alt-a = about")
  (warn "Alt-w = toggle wrap/trim")
  (warn "Alt-Home = move cursor to first row Home")
  (warn "Alt-End = move cursor to last row End")
  (warn "Ctrl-p = previous line")
  (warn "Ctrl-n = next line")
  (warn "Ctrl-b = backwards character")
  (warn "Ctrl-f = forwards character")
  (warn "-----------------------------------------"))

(defparameter *log-key-presses* nil
  "When non-nil, append key press events to /tmp/basic-editor-log-key-presses.txt.")

(defun %log-key-press (entered key-name key-code mods)
  (when *log-key-presses*
    (alexandria:write-string-into-file
     (format nil "~S~%" (list entered key-name key-code mods))
     "/tmp/basic-editor-log-key-presses.txt"
     :if-exists :append
     :if-does-not-exist :create)))

(defun %inspect-model-f9 (model)
  (warn "examine model ------------------------------")
  (warn "cursor ~S" (cursor model))
  (warn "type of text ~S" (type-of (text model)))
  (warn "file position ~S" (find-cursor-position model))
  (warn "model text structure ~S" (print-text-stats model))
  (let* ((vp (view-port model))
         (container (the-container model)))
    (warn "view port ~S" (list :view-port-size (and vp (size vp))
                              :view-port-lines (and vp (lines vp))
                              :view-port-max-column (and vp (max-column vp))
                              :view-port-first-line (and vp (first-line vp))
                              :view-port-first-column (and vp (first-column vp))
                              :container-width-pixels (and container (boxes:width container))
                              :container-height-pixels (and container (boxes:height container))
                              :wrap-at-column (wrap-at-column model)
                              :current-file (current-file model))))
  (warn "--------------------------------------------"))

(defun %refresh-view-after-scroll (model)
  (when (world model)
    (setf (boxes:children (world model)) nil)
    (adding-children model)))

(defun %max-scroll-line (model)
  (let ((last (and (text-structure model)
                   (last-row (text-structure model)))))
    (if last
        (max 0 (row last))
        0)))

(defun %max-scroll-column (model)
  (max 0 (1- (length (%text->string (text model))))))

(defun %has-ctrl-or-alt-p (mods)
  (some (lambda (m) (member m '(:ctrl :alt :CTRL :ALT))) mods))

(defun handle-key-pressed (entered key-name key-code mods lisp-window)
  (%log-key-press entered key-name key-code mods)
  (labels ((match-key (name &optional mod-keys)
             (and (equal key-name name)
                  (equal mods mod-keys))))
    (let* ((model *basic-editor-model*)
           (vp (and model (view-port model))))
      (cond
        ((match-key "F1")
         (key-handling-f1-help))

        ((match-key "F7")
         nil)

        ((match-key "F8")
         (break "examine the models ~S" (list lisp-window model)))

        ((match-key "F9")
         (if (and model (slot-boundp model 'text-structure))
             (%inspect-model-f9 model)
             (warn "no text loaded")))

        ((null model)
         nil)

        ((match-key "a" '(:CTRL))
         (format t "keyboard selected select-all~%")
         (select-all model))

        ((match-key "s" '(:CTRL))
         (format t "keyboard selected direct save~%")
         (save-current-file model))

        ((match-key "z" '(:CTRL))
         (format t "keyboard selected undo~%")
         (undo-edit model))

        ((or (match-key "z" '(:CTRL :SHIFT))
             (match-key "y" '(:CTRL)))
         (format t "keyboard selected redo~%")
         (redo-edit model))

        ((or (match-key "q" '(:CTRL))
             (match-key "q" '(:ALT)))
         (format t "keyboard selected quit~%")
         (request-quit model))

        ((match-key "j" '(:CTRL))
         (insert-character-at-cursor model (format nil "~%") nil)
         (move-cursor-down model :ignored)
         (move-cursor-home model))

        ((match-key "n" '(:ALT))
         (format t "keyboard selected new~%")
         (new-file model))

        ((match-key "f" '(:ALT))
         (format t "keyboard selected open~%")
         (gui-window-gtk:present-file-open-dialog))

        ((match-key "s" '(:ALT))
         (format t "keyboard selected save~%")
         (file-save-selector))

        ((match-key "a" '(:ALT))
         (format t "keyboard selected about~%")
         (gui-window-gtk:present-about-dialog (about-dialog)))

        ((match-key "w" '(:ALT))
         (format t "keyboard selected wrap toggle~%")
         (wrap-toggle model))

        ((match-key "Home" '(:ALT))
         (format t "keyboard selected Alt Home~%")
         (clear-selection model)
         (move-cursor-first-line-home model))

        ((match-key "End" '(:ALT))
         (format t "keyboard selected Alt End~%")
         (clear-selection model)
         (move-cursor-last-line-end model))

        ((match-key "Home" '(:ALT :SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-first-line-home model))

        ((match-key "End" '(:ALT :SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-last-line-end model))

        ((and vp (match-key "p" '(:CTRL)))
         (setf (first-line vp) (max 0 (1- (first-line vp))))
         (%refresh-view-after-scroll model))

        ((and vp (match-key "n" '(:CTRL)))
         (setf (first-line vp)
               (min (%max-scroll-line model)
                    (1+ (first-line vp))))
         (%refresh-view-after-scroll model))

        ((and vp (or (match-key "Page_Up")
                     (match-key "Page Up")))
         (clear-selection model)
         (let ((fl (max 0 (- (first-line vp)
                             (find-page-rows model)))))
           (setf (first-line vp) fl)
           (move-cursor-to model fl 0)))

        ((and vp (match-key "Page_Down"))
         (clear-selection model)
         (let* ((pr (find-page-rows model))
                (step (if (plusp pr) pr 1))
                (fl (min (%max-scroll-line model)
                         (+ (first-line vp) step))))
           (setf (first-line vp) fl)
           (move-cursor-to model fl 0)))

        ((and vp (or (match-key "Page_Up" '(:SHIFT))
                     (match-key "Page Up" '(:SHIFT))))
         (ensure-selection-anchor model)
         (let ((fl (max 0 (- (first-line vp)
                             (find-page-rows model)))))
           (setf (first-line vp) fl)
           (move-cursor-to model fl 0)))

        ((and vp (match-key "Page_Down" '(:SHIFT)))
         (ensure-selection-anchor model)
         (let* ((pr (find-page-rows model))
                (step (if (plusp pr) pr 1))
                (fl (min (%max-scroll-line model)
                         (+ (first-line vp) step))))
           (setf (first-line vp) fl)
           (move-cursor-to model fl 0)))

        ((and vp (match-key "b" '(:CTRL)))
         (setf (first-column vp) (max 0 (1- (first-column vp))))
         (%refresh-view-after-scroll model))

        ((and vp (match-key "f" '(:CTRL)))
         (setf (first-column vp)
               (min (%max-scroll-column model)
                    (1+ (first-column vp))))
         (%refresh-view-after-scroll model))

        ((match-key "c" '(:CTRL))
         (format t "keyboard selected copy~%")
         (copy-selection model))

        ((match-key "x" '(:CTRL))
         (format t "keyboard selected cut~%")
         (cut-selection model))

        ((match-key "v" '(:CTRL))
         (format t "keyboard selected paste~%")
         (paste-from-clipboard model))

        ((match-key "Left")
         (clear-selection model)
         (move-cursor-left model))

        ((match-key "Right")
         (clear-selection model)
         (move-cursor-right model))

        ((match-key "Up")
         (clear-selection model)
         (move-cursor-up model)
         (when (and vp (cursor model))
           (let ((cur-row (row (cursor model))))
             (when (< cur-row (first-line vp))
               (setf (first-line vp) cur-row)))))

        ((match-key "Down")
         (clear-selection model)
         (move-cursor-down model :ignored)
         (when (and vp (cursor model))
           (let ((pr (find-page-rows model))
                 (cur-row (row (cursor model))))
             (when (> cur-row (+ (first-line vp) pr))
               (setf (first-line vp) (- cur-row pr))))))

        ((match-key "Home")
         (clear-selection model)
         (move-cursor-home model))

        ((match-key "End")
         (clear-selection model)
         (move-cursor-end model :ignored))

        ((match-key "Left" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-left model))

        ((match-key "Right" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-right model))

        ((match-key "Up" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-up model)
         (when (and vp (cursor model))
           (let ((cur-row (row (cursor model))))
             (when (< cur-row (first-line vp))
               (setf (first-line vp) cur-row)))))

        ((match-key "Down" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-down model :ignored)
         (when (and vp (cursor model))
           (let ((pr (find-page-rows model))
                 (cur-row (row (cursor model))))
             (when (> cur-row (+ (first-line vp) pr))
               (setf (first-line vp) (- cur-row pr))))))

        ((match-key "Home" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-home model))

        ((match-key "End" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-end model :ignored))

        ((match-key "Delete")
         (delete-character-at-cursor model))

        ((match-key "BackSpace")
         (if (selection-range model)
             (delete-character-at-cursor model)
             (let* ((cur (cursor model))
                    (prev-pos (and cur (text-position cur))))
               (when (and prev-pos (> prev-pos 0))
                 (move-cursor-left model)
                 (delete-character-at-cursor model)))))

        (t
         (if (or (equal entered "")
                 (%has-ctrl-or-alt-p mods))
             (format t "unhandled key ~S~%" (list entered key-name key-code mods))
             (insert-character-at-cursor model entered key-name)))))))
