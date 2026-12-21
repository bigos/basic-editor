(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

(defparameter *editor-font-size* 18)
(defparameter *editor-metric-sample* "pOly()/_")
(defparameter *editor-margin-horizontal* 0)
(defparameter *editor-margin-vertical* 0)
(defparameter *editor-right-gutter* 10)
(defparameter *editor-horizontal-padding* 40) ; 20px left + 20px right
(defparameter *editor-status-height* 30)
(defparameter *editor-status-y* 50)
(defparameter *editor-viewport-y* 0)
(defparameter *editor-bottom-margin* 0)
(defparameter *editor-min-viewport-size* 20)
(defparameter *editor-last-char-width* 10)
(defparameter *editor-last-char-height* 18.0d0)

(defun %editor-char-metrics (&optional (font-size *editor-font-size*))
  "Return (values char-width char-height) for the editor's monospace sample."
  (let* ((sample *editor-metric-sample*)
         (metrics (text-size sample font-size))
         (raw-width (floor (/ (getf metrics :width) (length sample))))
         (raw-height (getf metrics :height))
         (width (if (and raw-width (> raw-width 0))
                    raw-width
                    (or *editor-last-char-width*
                        (max 1 (round (* font-size 0.6))))))
         (height (if (and raw-height (> raw-height 0))
                     raw-height
                     (or *editor-last-char-height*
                         (float font-size 0.0d0)))))
    (unless (eq *environment* :testing)
      (when (and raw-width (> raw-width 0))
        (setf *editor-last-char-width* width))
      (when (and raw-height (> raw-height 0))
        (setf *editor-last-char-height* height)))
    (values width height)))

(defun %editor-cell-width (char-width)
  "Pixel advance per character cell. Must match the wrap-column calculation."
  (1+ char-width))

(defun %editor-content-width (container-or-window-width)
  (max *editor-min-viewport-size*
       (- (or container-or-window-width 400)
          *editor-horizontal-padding*)))

(defun %mouse-overlay-bounds (mx my)
  "Compute (values x y w h) enclosing RENDER-MOUSE's polygon and stroke."
  (let* ((px (+ mx 20))
         (py (+ my 20))
         (po 6)
         (ao 15)
         (max-x (max (+ mx 50) px (+ mx ao) (+ po px) (+ po mx 50)))
         (max-y (max (+ my po 50) (+ py po) (+ my ao) (+ my 50)))
         (min-x (min mx px (+ mx ao) (+ po px) (+ po mx 50)))
         (min-y (min my (+ py po) (+ my ao) (+ my 50)))
         (pad 4))
    (values (- min-x pad)
            (- min-y pad)
            (+ (- max-x min-x) (* 2 pad))
            (+ (- max-y min-y) (* 2 pad)))))

;;; drawing ====================================================================

(defun %muffle-cairo-warnings (condition)
  (when (alexandria:starts-with-subseq
         "function returned with status ~a"
         (simple-condition-format-control condition))
    (muffle-warning condition)))

(defun %active-cairo-context ()
  (let* ((pkg (find-package :cl-cairo2))
         (sym (and pkg (find-symbol "*CONTEXT*" pkg))))
    (when (and sym (boundp sym))
      (symbol-value sym))))

(defun text-size (text text-size)
  (let ((ctx (%active-cairo-context)))
    (if (or (eq *environment* :testing)
            (null ctx))
        (let* ((str (format nil "~A" text))
               (len (length str))
               (char-w (or *editor-last-char-width*
                           (max 1 (round (* text-size 0.6)))))
               (char-h (or *editor-last-char-height*
                           (float text-size 0.0d0))))
          (list :xb 0.0d0
                :yb (- char-h)
                :width (float (* len char-w) 0.0d0)
                :height (float char-h 0.0d0)))
        (handler-bind ((simple-warning #'%muffle-cairo-warnings))
          (cairo:select-font-face "Ubuntu Mono" :normal :normal)
          (cairo:set-font-size text-size)
          (multiple-value-bind (xb yb width height)
              (cairo:text-extents (format nil "~A" text))
            (list :xb xb :yb yb :width width :height height))))))

(defun model-text-wrap (model)
  (eq (text-wrap model) :wrap))

(defun %wrap-break-p (model-text-wrap last-char col wrap-column)
  "Single source of truth for whether the character following LAST-CHAR at
column COL starts a new visual row.

LAST-CHAR is the character that was just placed; COL is its column index
(0-based) within the current visual row. A newline always ends the row;
in wrap mode, a row also ends once COL reaches WRAP-COLUMN."
  (or (eql last-char #\Newline)
      (and model-text-wrap
           (>= (1+ col) wrap-column))))

(defun %wrap-now-p (model-text-wrap last-char col wrap-column)
  "Backward-compatible alias for %WRAP-BREAK-P."
  (%wrap-break-p model-text-wrap last-char col wrap-column))

(defun calculate-chars (model width-text-container height-text-container)
  (assert (typep model 'basic-editor-model))
  (let* ((font-size *editor-font-size*)
         (margin-horizontal *editor-margin-horizontal*)
         (margin-vertical *editor-margin-vertical*))
    (multiple-value-bind (bwidth bheight)
        (%editor-char-metrics font-size)
      (let* ((cell-w (%editor-cell-width bwidth))
             (wrap-column (max 1 (or (wrap-at-column model) 80)))
             (model-text-wrap (model-text-wrap model))
             (cur (cursor model))
             (cur-pos (and cur (text-position cur)))
             (vp (view-port model))
             (first-col (max 0 (or (first-column vp) 0)))
             (first-row (max 0 (or (first-line vp) 0)))
             (sel (selection-range model))
             (resolved-cursor-rc nil))

        (loop for last-relx = nil then relx
              for last-rely = nil then rely
              for last-char = nil then c

              for c across (%text->string (text model))

              for trim-row = 0 then (if (eql last-char #\Newline)
                                        (1+ trim-row)
                                        trim-row)
              for trim-col = 0 then (if (eql last-char #\Newline)
                                        0
                                        (1+ trim-col))
              for row = 0 then (if (%wrap-break-p model-text-wrap last-char col wrap-column)
                                   (1+ row)
                                   row)
              for col = 0 then (if (%wrap-break-p model-text-wrap last-char col wrap-column)
                                   0
                                   (1+ col))
              for pos = 0 then (1+ pos)
              for maxcol = col then (max maxcol col)
              for relx = (+ margin-horizontal
                            (ceiling (* (- col first-col) cell-w)))
              for rely = (+ margin-vertical
                            (ceiling (* (- row first-row) (1+ bheight))))
              for outside = (let ((max-x-coord (+ relx bwidth))
                                  (max-y-coord (+ rely bheight))
                                  (right-limit (and width-text-container
                                                    (- width-text-container
                                                       *editor-right-gutter*))))
                              (or (< relx 0)
                                  (< rely 0)
                                  (and height-text-container
                                       (>= max-y-coord height-text-container))
                                  (and right-limit
                                       (>= max-x-coord right-limit))))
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
                                       :color (cond
                                                ((and sel
                                                      (<= (car sel) pos)
                                                      (< pos (cdr sel)))
                                                 "#00FFFF")
                                                ((and cur-pos (eql cur-pos pos))
                                                 "red")
                                                (t "pink"))
                                       :row row
                                       :col col
                                       :trim-row trim-row
                                       :trim-col trim-col
                                       :pos pos
                                       :outside outside)
                  into the-chars

              when (eql cur-pos pos)
                do (setf resolved-cursor-rc (cons row col))

              when (and (eql cur-pos pos) (not outside))
                collect (make-instance 'basic-editor-cursor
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
                 (let ((fallback-x (and last-relx (+ last-relx bwidth)))
                       (fallback-outside
                         (or (null last-relx)
                             (null last-rely)
                             (< (+ last-relx bwidth) 0)
                             (< last-rely 0)
                             (and height-text-container
                                  (>= (+ last-rely bheight) height-text-container))
                             (and width-text-container
                                  (>= (+ last-relx bwidth bwidth)
                                      (- width-text-container *editor-right-gutter*))))))
                   (return (list
                            :chars the-chars
                            :wrap-column wrap-column
                            :all-lines-count row
                            :lines (when max-seen-row (1+ max-seen-row))
                            :max-column maxcol
                            :seen-chars the-chars
                            :cursor-row-col resolved-cursor-rc
                            :cursor (or cursors
                                        (unless fallback-outside
                                          (list
                                           (make-instance 'basic-editor-cursor
                                                          :bchar #\_
                                                          :font-size font-size
                                                          :coordinates-relative
                                                          (make-coordinates-relative
                                                           fallback-x
                                                           last-rely)
                                                          :width bwidth
                                                          :height bheight
                                                          :color "#FFFF8844"
                                                          :row nil
                                                          :col nil
                                                          :pos nil))))))))))))

(defun %sync-cursor-row-col-from-layout (model cursor-row-col)
  (let ((cur (and model (cursor model))))
    (when (and cur cursor-row-col
               (or (null (row cur)) (null (col cur))))
      (setf (row cur) (car cursor-row-col)
            (col cur) (cdr cursor-row-col)))))

(defun %apply-layout-metrics (model layout)
  (let ((vp (view-port model)))
    (setf (all-lines-count model) (getf layout :all-lines-count)
          (seen-chars model) (getf layout :seen-chars))
    (when vp
      (setf (lines vp) (getf layout :lines)
            (max-column vp) (getf layout :max-column))))
  (%sync-cursor-row-col-from-layout model
                                    (getf layout :cursor-row-col)))

(defun adding-children-viewport (model world)
  (assert (typep model 'basic-editor-model))
  (assert (typep world 'boxes:node))
  (let* ((world-w (or (width world) 400))
         (world-h (or (height world) 200))
         (content-w (%editor-content-width world-w))
         (view-h (max *editor-min-viewport-size*
                      (- world-h *editor-status-height* *editor-bottom-margin*)))
         (text-container (make-node *editor-horizontal-padding*
                                    *editor-viewport-y*
                                    content-w
                                    view-h
                                    "yellow"))
         (calculated-characters (calculate-chars model
                                                 (width text-container)
                                                 (height text-container))))
    (%apply-layout-metrics model calculated-characters)
    (add-children text-container (getf calculated-characters :chars))
    (add-children text-container (getf calculated-characters :cursor))

    (let ((viewport-row (make-node-right *editor-horizontal-padding*
                                         *editor-viewport-y*
                                         content-w
                                         view-h
                                         "black")))
      (add-children viewport-row
                    (list text-container))
      viewport-row)))

(defun %logical-line-col-and-count (model)
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (max 0 (min (or (text-position (cursor model)) 0) len)))
         (last-nl (position #\Newline text :end pos :from-end t))
         (line-start (if last-nl (1+ last-nl) 0))
         (line (1+ (count #\Newline text :end pos)))
         (col (1+ (- pos line-start)))
         (nl-count (count #\Newline text))
         (ends-with-nl-p (and (plusp len)
                              (char= #\Newline (char text (1- len)))))
         (total-lines (if (zerop len)
                          0
                          (+ nl-count (if ends-with-nl-p 0 1)))))
    (values line col total-lines)))

(defun adding-children (model)
  (assert (typep model 'basic-editor-model))
  (let* ((world (world model))
         (content-w (%editor-content-width (and world (width world))))
         (status-x (floor (/ *editor-horizontal-padding* 4)))
         (status-y (max 0 (- (or (and world (height world)) 400)
                              *editor-status-height*))))
    (multiple-value-bind (line col total-lines)
        (%logical-line-col-and-count model)
      (add-children world
                    (list
                     (adding-children-viewport model world)

                     (make-instance 'node-text
                                    :coordinates-relative (make-coordinates-relative
                                                           status-x
                                                           status-y)
                                    :width content-w
                                    :height *editor-status-height*
                                    :color "white"
                                    :wrap 'truncate
                                    :text (format nil
                                                  "~A  Line ~D, column ~D - ~D lines~A~A"
                                                  (%status-filename model)
                                                  line
                                                  col
                                                  total-lines
                                                  (if (eq (text-wrap model) :wrap)
                                                      " [wrap]"
                                                      " [trim]")
                                                  (if (modified-p model) " *" ""))))))))

(defmethod draw-window ((window basic-editor-window))
  (let ((damage-rects (gui-drawing:active-damage-rects-for-window window)))
    (gui-drawing:with-damage-clip (damage-rects)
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
        (render (world model))))

    (render-mouse window)))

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
