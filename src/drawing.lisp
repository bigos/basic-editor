(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

;;; drawing ====================================================================

(defun %muffle-cairo-warnings (condition)
  (when (alexandria:starts-with-subseq
         "function returned with status ~a"
         (simple-condition-format-control condition))
    (muffle-warning condition)))

(defun text-size (text text-size)
  (if (eq *environment* :testing)
      (let ((len (length (format nil "~A" text))))
        (list :xb 0.0d0
              :yb (- (float text-size 0.0d0))
              :width (float (* len 10) 0.0d0)
              :height (float text-size 0.0d0)))
      (handler-bind ((simple-warning #'%muffle-cairo-warnings))
        (cairo:select-font-face "Ubuntu Mono" :normal :normal)
        (cairo:set-font-size text-size)
        (multiple-value-bind (xb yb width height)
            (cairo:text-extents (format nil "~A" text))
          (list :xb xb :yb yb :width width :height height)))))

(defun calculate-bwidth (model)
  (assert (typep model 'basic-editor-model))
  (let* ((font-size 18)
         (text-for-size "pOly()/_")
         (text-data (text-size text-for-size font-size))
         (twidth (floor (/ (getf text-data :width)
                           (length text-for-size)))))
    twidth))

(defun model-text-wrap (model)
  (eq (text-wrap model) :wrap))

(defun calculate-chars (model width-text-container height-text-container)
  (assert (typep model 'basic-editor-model))
  (let* ((margin-horizontal 0)
         (margin-vertical 0)
         (font-size 18)
         (text-for-size "pOly()/_")
         (text-data (text-size text-for-size font-size))
         (twidth (floor (/ (getf text-data :width)
                           (length text-for-size))))
         (theight (getf text-data :height))
         (bwidth twidth)
         (bheight theight)
         (wrap-column (if (and width-text-container
                               (> bwidth 0))
                          (- (floor (/ width-text-container 10))
                             (case (text-wrap model)
                               (:trim 2)
                               (:wrap 3)
                               (t 3)))
                          80))
         (model-text-wrap (model-text-wrap model))
         (cur (cursor model))
         (cur-pos (and cur (text-position cur)))
         (cur-row (and cur (row cur)))
         (cur-col (and cur (col cur)))
         (vp (view-port model))
         (first-col (first-column vp))
         (first-row (first-line vp)))

    (setf (wrap-at-column model) wrap-column)

    (loop for last-relx = nil then relx
          for last-rely = nil then rely
          for last-char = nil then c

          for c across (sycamore:rope-string (text model))

          for trim-row = 0 then (if (eql last-char #\Newline)
                                    (1+ trim-row)
                                    trim-row)
          for trim-col = 0 then (if (eql last-char #\Newline)
                                    0
                                    (1+ trim-col))
          for row = 0 then (if (or (eql last-char #\Newline)
                                   (and model-text-wrap
                                        (>= col wrap-column)))
                               (1+ row)
                               row)
          for col = 0 then (if (or (eql last-char #\Newline)
                                   (and model-text-wrap
                                        (>= col wrap-column)))
                               0
                               (1+ col))
          for pos = 0 then (1+ pos)
          for maxcol = 0 then (max maxcol col)
          for relx = (+ margin-horizontal
                        (ceiling (* (- col first-col) (1+ bwidth))))
          for rely = (+ margin-vertical
                        (ceiling (* (- row first-row) (1+ bheight))))
          for outside = (let ((max-x-coord (+ relx bwidth))
                              (max-y-coord (+ rely bheight)))
                          (or (and width-text-container
                                   (>= max-x-coord (- width-text-container 10)))
                              (< relx 0)
                              (and height-text-container
                                   (>= max-y-coord height-text-container))
                              (< rely 0)))
          for max-seen-row = 0 then (if outside
                                        max-seen-row
                                        (max row max-seen-row))
          for max-seen-col = 0 then (if outside
                                        max-seen-col
                                        (max col max-seen-col))

          unless outside
            collect (make-instance 'basic-editor-character
                                   :bchar c
                                   :font-size font-size
                                   :coordinates-relative (make-coordinates-relative relx rely)
                                   :width bwidth
                                   :height bheight
                                   :color (if (and (eql cur-row row)
                                                   (eql cur-col col))
                                              "red"
                                              "pink")
                                   :row row
                                   :col col
                                   :trim-row trim-row
                                   :trim-col trim-col
                                   :pos pos
                                   :outside outside)
              into the-chars

          when (eql cur-pos pos)
            do (setf (row cur) row
                     (col cur) col)
            and collect (make-instance 'basic-editor-cursor
                                       :bchar #\_
                                       :font-size font-size
                                       :coordinates-relative (make-coordinates-relative relx rely)
                                       :width bwidth
                                       :height bheight
                                       :color "#FFFF8844"
                                       :row row
                                       :col col
                                       :pos pos)
                  into cursors

          finally
             (setf (all-lines-count model) row)
             (setf (lines vp) (when max-seen-row (1+ max-seen-row)))
             (setf (max-column vp) maxcol)
             (setf (seen-chars model) the-chars)
             (return (list
                      :chars the-chars
                      :cursor (or cursors
                                  (when (and last-relx last-rely)
                                    (list
                                     (make-instance 'basic-editor-cursor
                                                    :bchar #\_
                                                    :font-size font-size
                                                    :coordinates-relative
                                                    (make-coordinates-relative
                                                     (+ last-relx bwidth)
                                                     last-rely)
                                                    :width bwidth
                                                    :height bheight
                                                    :color "#FFFF8844"
                                                    :row nil
                                                    :col nil
                                                    :pos nil)))))))))

(defun adding-children-viewport (model world)
  (assert (typep model 'basic-editor-model))
  (assert (typep world 'boxes:node))
  (let* ((world-w (or (width world) 400))
         (world-h (or (height world) 200))
         (view-h (max 20 (- world-h 60)))
         (linenum-container (make-node 20 120 120 view-h "red"))
         (text-container (make-node 20
                                    340
                                    (max 20 (- world-w 40
                                               (if (show-line-numbers model)
                                                   (width linenum-container)
                                                   0)))
                                    view-h
                                    "yellow"))
         (calculated-characters (calculate-chars model
                                                 (width text-container)
                                                 (height text-container))))
    (add-children text-container (getf calculated-characters :chars))
    (add-children text-container (getf calculated-characters :cursor))

    (when (show-line-numbers model)
      (add-children linenum-container
                    (loop for lc in (boxes:children text-container)
                          when (and (typep lc 'basic-editor-character)
                                    (zerop (trim-col lc)))
                            collect (make-instance 'node-text
                                                   :coordinates-relative
                                                   (make-coordinates-relative
                                                    10
                                                    (boxes:y (boxes:coordinates-relative lc)))
                                                   :width 80
                                                   :height 15
                                                   :color "white"
                                                   :wrap 'truncate
                                                   :text (format nil "~S" (1+ (trim-row lc)))))))

    (let ((viewport-row (make-node-right 20 340 (max 20 (- world-w 40)) view-h "black")))
      (add-children viewport-row
                    (append (when (show-line-numbers model) (list linenum-container))
                            (list text-container)))
      viewport-row)))

(defun adding-children (model)
  (assert (typep model 'basic-editor-model))
  (let* ((world (world model))
         (content-w (max 20 (- (or (width world) 400) 40)))
         ;; FIX: use mouse-buttons (list of held buttons) instead of the removed mouse-button
         (mouse-btns (if gui-app:*lisp-app*
                         (gui-app:mouse-buttons gui-app:*lisp-app*)
                         nil))
         (cursor-cons (cursor-position (cursor model)))
         (vp (view-port model)))
    (add-children world
                  (list
                   (make-instance 'node-text
                                  :coordinates-relative (make-coordinates-relative 10 50)
                                  :width content-w
                                  :height 30
                                  :color "white"
                                  :wrap 'truncate
                                  :text (format nil "Heading , mouse buttons ~S, wrap ~S"
                                                mouse-btns
                                                (text-wrap model)))

                   (adding-children-viewport model world)

                   (make-instance 'node-text
                                  :coordinates-relative (make-coordinates-relative 10 50)
                                  :width content-w
                                  :height 30
                                  :color "white"
                                  :wrap 'truncate
                                  :text (format nil
                                                "rowcols ~S ~S, fl ~S, fc ~S"
                                                (format nil "[~S ~S]"
                                                        (car cursor-cons)
                                                        (cdr cursor-cons))
                                                (list :lines (lines vp)
                                                      :max-column (max-column vp))
                                                (first-line vp)
                                                (first-column vp)))))))

(defmethod draw-window ((window basic-editor-window))
  (let ((cv 0.95))
    (cairo:set-source-rgb cv cv cv))
  (cairo:paint)

  (let ((model *basic-editor-model*))
    (if (world model)
        (setf (children (world model)) nil
              (width (world model)) (width window)
              (height (world model)) (height window))
        (setf (world model) (boxes:make-node-down
                             0 0 (width window) (height window) "#cccccc88")))

    (adding-children model)
    (render (world model)))

  (render-mouse window))

(defun render-mouse (window)
  (let ((app gui-app:*lisp-app*))
    (when (and app
               (eq (gui-app:current-motion app) window)
               (gui-app:mouse-coordinates app))
      (let* ((mouse-position (gui-app:mouse-coordinates app))
             (mx (car mouse-position))
             (my (cdr mouse-position))
             (px (+ mx 20))
             (py (+ my 20))
             (po 6)
             (ao 15))
        (labels ((drrr ()
                   (cairo:line-to (+ 50 mx) (+ po 50 my))
                   (cairo:line-to px (+ po py))
                   (cairo:line-to (+ ao mx) (+ 50 my))
                   (cairo:line-to mx my)
                   (cairo:line-to (+ 50 mx) (+ ao my))
                   (cairo:line-to (+ po px) py)
                   (cairo:line-to (+ po 50 mx) (+ 50 my))
                   (cairo:line-to (+ 50 mx) (+ po 50 my))))
          (drrr)
          (cairo:set-source-rgba 0.2 1.0 0.3 0.3)
          (cairo:fill-path)

          (cairo:set-line-width 1.0)
          (drrr)
          (cairo:set-source-rgb 0.0 0.0 0.0)
          (cairo:stroke))))))
