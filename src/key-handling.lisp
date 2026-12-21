(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; key handling ===============================================================

(defun key-handling-f1-help ()
  nil)

(defparameter *log-key-presses* nil
  "When non-nil, append key press events to /tmp/basic-editor-log-key-presses.txt.")

(defparameter *scroll-wheel-lines* 3
  "Number of lines to scroll per vertical wheel step.")

(defparameter *scroll-wheel-columns* 6
  "Number of columns to scroll per horizontal wheel step in :TRIM mode.")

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

(defun %visible-cols-estimate (model)
  (let* ((vp (and model (view-port model)))
         (container (and model (the-container model)))
         (raw-w (or (and container (boxes:width container))
                    (and vp (car (size vp)))
                    400))
         (content-w (if container
                        (max 1 (- raw-w *editor-right-gutter*))
                        (%editor-content-width raw-w))))
    (multiple-value-bind (bwidth _bheight)
        (%editor-char-metrics)
      (declare (ignore _bheight))
      (max 1 (floor content-w (max 1 (1+ bwidth)))))))

(defun %max-scroll-column (model)
  (let* ((ts (and model (text-structure model)))
         (data (and ts (data ts)))
         (text (%text->string (text model)))
         (text-len (length text)))
    (if (and data (plusp (hash-table-count data)))
        (loop for row being the hash-values of data
              for width = (max 0 (- (end row) (home row)))
              for effective-width = (if (and (> width 0)
                                             (<= (end row) text-len)
                                             (char= #\Newline (char text (1- (end row)))))
                                        (1- width)
                                        width)
              maximize (max 0 (1- effective-width)))
        0)))

(defun scroll-viewport-lines (model delta &key (refresh-p t))
  "Scroll MODEL's viewport vertically by DELTA lines, clamped to [0, max-line].
Returns T if FIRST-LINE changed, NIL otherwise."
  (let ((vp (and model (view-port model))))
    (when (and vp (integerp delta) (not (zerop delta)))
      (let* ((old-fl (max 0 (or (first-line vp) 0)))
             (max-fl (%max-scroll-line model))
             (new-fl (max 0 (min max-fl (+ old-fl delta)))))
        (unless (= new-fl old-fl)
          (setf (first-line vp) new-fl)
          (when refresh-p
            (%refresh-view-after-scroll model))
          t)))))

(defun scroll-viewport-columns (model delta &key (refresh-p t))
  "Scroll MODEL's viewport horizontally by DELTA columns in :TRIM mode.
In :WRAP mode, clamps FIRST-COLUMN to 0. Returns T if FIRST-COLUMN changed."
  (let ((vp (and model (view-port model))))
    (when (and vp (integerp delta) (not (zerop delta)))
      (let* ((old-fc (max 0 (or (first-column vp) 0)))
             (max-fc (if (eq (text-wrap model) :wrap)
                         0
                         (%max-scroll-column model)))
             (new-fc (max 0 (min max-fc (+ old-fc delta)))))
        (unless (= new-fc old-fc)
          (setf (first-column vp) new-fc)
          (when refresh-p
            (%refresh-view-after-scroll model))
          t)))))

(defun %ensure-cursor-row-visible (model &optional (vp (and model (view-port model))))
  (when (and vp model (cursor model) (row (cursor model)))
    (let ((cur-row (max 0 (row (cursor model))))
          (pr (find-page-rows model))
          (fl (or (first-line vp) 0)))
      (cond
        ((< cur-row fl)
         (setf (first-line vp) cur-row))
        ((and (plusp pr) (> cur-row (+ fl pr)))
         (setf (first-line vp) (max 0 (- cur-row pr))))))))

(defun %ensure-cursor-visible (model &optional (vp (and model (view-port model))))
  (when (and vp model (cursor model))
    (%ensure-cursor-row-visible model vp)
    (let* ((cur-col (max 0 (or (col (cursor model)) 0)))
           (fc (max 0 (or (first-column vp) 0)))
           (vis (max 1 (%visible-cols-estimate model)))
           (scroll-margin (if (eq (text-wrap model) :trim)
                              (min 3 (floor vis 4))
                              0)))
      (cond
        ((< cur-col (+ fc scroll-margin))
         (setf (first-column vp) (max 0 (- cur-col scroll-margin))))
        ((>= cur-col (+ fc vis (- scroll-margin)))
         (setf (first-column vp)
               (max 0 (+ cur-col (- vis) scroll-margin 1))))))))

(defun %normalize-mods (mods)
  (remove-duplicates
   (mapcar (lambda (m)
             (if (symbolp m)
                 (intern (string-upcase (symbol-name m)) :keyword)
                 m))
           mods)))

(defun %mods-equal-p (mods expected)
  (null (set-exclusive-or (%normalize-mods mods)
                          (%normalize-mods expected))))

(defun %has-shift-p (mods)
  (some (lambda (m)
          (and (symbolp m)
               (string-equal (symbol-name m) "SHIFT")))
        mods))

(defun %has-ctrl-or-alt-p (mods)
  (some (lambda (m) (member m '(:ctrl :alt)))
        (%normalize-mods mods)))

(defun handle-key-pressed (entered key-name key-code mods lisp-window)
  (%log-key-press entered key-name key-code mods)
  (labels ((match-key (name &optional mod-keys)
             (and (equal key-name name)
                  (%mods-equal-p mods mod-keys))))
    (let* ((model (%event-model lisp-window))
           (ops (model-host-ops model))
           (vp (and model (view-port model)))
           (find-active (and model (%search-active-p model))))
      ;; --- Find mode intercepts all keys while active ---
      (when find-active
        (cond
          ((match-key "Escape")
           (search-end model)
           (%ensure-cursor-visible model vp)
           (return-from handle-key-pressed nil))
          ((and (equal key-name "F3")
                (not (%has-ctrl-or-alt-p mods)))
           (if (%has-shift-p mods)
               (search-prev model)
               (search-next model))
           (%ensure-cursor-visible model vp)
           (return-from handle-key-pressed nil))
          ((and (equal key-name "Return")
                (not (%has-ctrl-or-alt-p mods)))
           (if (%has-shift-p mods)
               (search-prev model)
               (search-next model))
           (%ensure-cursor-visible model vp)
           (return-from handle-key-pressed nil))
          ((match-key "BackSpace")
           (search-backspace model)
           (return-from handle-key-pressed nil))
          ((or (equal entered "")
               (%has-ctrl-or-alt-p mods))
           (return-from handle-key-pressed nil))
          (t
           (search-append model entered)
           (return-from handle-key-pressed nil))))

      ;; --- Normal editing mode ---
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
         (undo-edit model)
         (%ensure-cursor-visible model vp))

        ((or (match-key "z" '(:CTRL :SHIFT))
             (match-key "y" '(:CTRL)))
         (format t "keyboard selected redo~%")
         (redo-edit model)
         (%ensure-cursor-visible model vp))

        ((or (match-key "q" '(:CTRL))
             (match-key "q" '(:ALT)))
         (format t "keyboard selected quit~%")
         (request-quit model))

        ((match-key "j" '(:CTRL))
         ;; Inserting the newline already leaves the cursor at column 0 of
         ;; the new line, so no further cursor movement is needed.
         (insert-character-at-cursor model (format nil "~%") nil)
         (%ensure-cursor-visible model vp))

        ((match-key "n" '(:ALT))
         (format t "keyboard selected new~%")
         (new-file model))

        ((match-key "o" '(:ALT))
         (format t "keyboard selected open~%")
         (open-file-dialog model))

        ((match-key "s" '(:ALT))
         (format t "keyboard selected save~%")
         (file-save-selector model))

        ((match-key "a" '(:ALT))
         (format t "keyboard selected about~%")
         (let ((about-fn (host-ops-about-dialog-fn ops)))
           (when about-fn (funcall about-fn (about-dialog)))))

        ((match-key "w" '(:ALT))
         (format t "keyboard selected wrap toggle~%")
         (wrap-toggle model)
         (multiple-value-bind (bwidth bheight)
             (%editor-char-metrics)
           (declare (ignore bheight))
           (let* ((container (the-container model))
                  (container-width (or (and container (boxes:width container))
                                       (%editor-content-width
                                        (or (and lisp-window (boxes:width lisp-window))
                                            (and (world model) (boxes:width (world model)))
                                            400)))))
             (when (plusp bwidth)
               (setf (wrap-at-column model)
                     (%compute-wrap-column model container-width bwidth)))))
         (reload-text-structure model)
         (let ((pos (and (cursor model) (text-position (cursor model)))))
           (when pos
             (move-cursor-to-position model pos)))
         (when vp
           (if (eq (text-wrap model) :wrap)
               (setf (first-column vp) 0)
               (setf (first-column vp)
                     (min (max 0 (or (first-column vp) 0))
                          (max 0 (or (and (cursor model) (col (cursor model))) 0))))))
         (%ensure-cursor-visible model vp)
         (%refresh-view-after-scroll model))

        ;; --- Find: Alt-F starts Find mode; F3 / Shift-F3 repeat ---
        ((match-key "f" '(:ALT))
         (format t "keyboard selected find~%")
         (search-begin model))

        ((and (equal key-name "F3")
              (not (%has-ctrl-or-alt-p mods)))
         (if (%has-shift-p mods)
             (search-prev model)
             (search-next model))
         (%ensure-cursor-visible model vp))

        ((match-key "Home" '(:ALT))
         (format t "keyboard selected Alt Home~%")
         (clear-selection model)
         (move-cursor-first-line-home model)
         (%ensure-cursor-visible model vp))

        ((match-key "End" '(:ALT))
         (format t "keyboard selected Alt End~%")
         (clear-selection model)
         (move-cursor-last-line-end model)
         (%ensure-cursor-visible model vp))

        ((match-key "Home" '(:ALT :SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-first-line-home model)
         (%ensure-cursor-visible model vp))

        ((match-key "End" '(:ALT :SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-last-line-end model)
         (%ensure-cursor-visible model vp))

        ((and vp (match-key "p" '(:CTRL)))
         (scroll-viewport-lines model -1))

        ((and vp (match-key "n" '(:CTRL)))
         (scroll-viewport-lines model 1))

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
         (clear-selection model)
         (move-cursor-left model)
         (%ensure-cursor-visible model vp))

        ((and vp (match-key "f" '(:CTRL)))
         (clear-selection model)
         (move-cursor-right model)
         (%ensure-cursor-visible model vp))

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
         (move-cursor-left model)
         (%ensure-cursor-visible model vp))

        ((match-key "Right")
         (clear-selection model)
         (move-cursor-right model)
         (%ensure-cursor-visible model vp))

        ((match-key "Up")
         (clear-selection model)
         (move-cursor-up model)
         (%ensure-cursor-visible model vp))

        ((match-key "Down")
         (clear-selection model)
         (move-cursor-down model)
         (%ensure-cursor-visible model vp))

        ((match-key "Home")
         (clear-selection model)
         (move-cursor-home model)
         (%ensure-cursor-visible model vp))

        ((match-key "End")
         (clear-selection model)
         (move-cursor-end model :ignored)
         (%ensure-cursor-visible model vp))

        ((match-key "Left" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-left model)
         (%ensure-cursor-visible model vp))

        ((match-key "Right" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-right model)
         (%ensure-cursor-visible model vp))

        ((match-key "Up" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-up model)
         (%ensure-cursor-visible model vp))

        ((match-key "Down" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-down model)
         (%ensure-cursor-visible model vp))

        ((match-key "Home" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-home model)
         (%ensure-cursor-visible model vp))

        ((match-key "End" '(:SHIFT))
         (ensure-selection-anchor model)
         (move-cursor-end model :ignored)
         (%ensure-cursor-visible model vp))

        ((match-key "Delete")
         (delete-character-at-cursor model)
         (%ensure-cursor-visible model vp))

        ((match-key "BackSpace")
         (if (selection-range model)
             (delete-character-at-cursor model)
             (let* ((cur (cursor model))
                    (prev-pos (and cur (text-position cur))))
               (when (and prev-pos (> prev-pos 0))
                 (move-cursor-left model)
                 (delete-character-at-cursor model))))
         (%ensure-cursor-visible model vp))

        (t
         (if (or (equal entered "")
                 (%has-ctrl-or-alt-p mods))
             (format t "unhandled key ~S~%" (list entered key-name key-code mods))
             (progn
               (insert-character-at-cursor model entered key-name)
               (%ensure-cursor-visible model vp))))))))
