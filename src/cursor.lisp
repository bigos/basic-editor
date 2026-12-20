(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

(defparameter *cursor-goal-columns*
  #+sbcl (make-hash-table :test #'eq :weakness :key)
  #-sbcl (make-hash-table :test #'eq)
  "Maps CURSOR instances to their preferred column across vertical moves.")

(defun reset-cursor-goal-column (cursor)
  "Clear any remembered vertical goal column for CURSOR."
  (when cursor
    (remhash cursor *cursor-goal-columns*)))

(defun %row-content-length (row)
  "Return the number of editable characters in ROW, excluding a trailing newline."
  (if row
      (max 0 (- (end row)
                (home row)
                (if (ends-with-newline row) 1 0)))
      0))

(defmethod print-object ((obj cursor) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~Sx~S - ~S"
            (row obj)
            (col obj)
            (text-position obj))))

(defmethod cursor-position ((cursor cursor))
  (cons (row cursor)
        (col cursor)))

(defun max-col (row)
  (if row
      (max 0 (1- (- (end row) (home row))))
      0))

(defun %row-last-index-pos (row)
  "Return the last valid character position within ROW, or (HOME ROW) if ROW is empty."
  (if (and row (> (end row) (home row)))
      (1- (end row))
      (if row (home row) 0)))

(defun %find-row-for-position (text-structure position)
  (let* ((data (data text-structure))
         (count (hash-table-count data)))
    (when (plusp count)
      (loop for idx from 0 below count
            for r = (gethash idx data)
            for next-r = (gethash (1+ idx) data)
            when r
              do (cond
                   ;; Skip this row when POSITION is strictly past the next
                   ;; row's home, OR when it is exactly at the next row's home
                   ;; and this row ends with a newline (logical boundary).
                   ;; At a wrap boundary (no newline), POSITION stays on this
                   ;; row at col = wrap-col.
                   ((and next-r
                         (or (> position (home next-r))
                             (and (= position (home next-r))
                                  (ends-with-newline r))))
                    nil)
                   ((<= (home r) position (end r))
                    (return r)))
            finally (return (or (gethash (1- count) data)
                                (last-row text-structure)))))))

(defmethod move-cursor-to-position ((model basic-editor-model) position)
  (let* ((cursor (cursor model))
         (ts (text-structure model))
         (position (max 0 position))
         (the-row (%find-row-for-position ts position)))
    (if the-row
        (if (<= (home the-row) position (end the-row))
            (setf (text-position cursor) position
                  (row cursor) (row the-row)
                  (col cursor) (max 0 (- position (home the-row))))
            (let ((clamped-pos (max (home the-row)
                                    (min position (%row-last-index-pos the-row)))))
              (warn "moving cursor outside normal range ~S"
                    (list :position position :row the-row))
              (setf (text-position cursor) clamped-pos
                    (row cursor) (row the-row)
                    (col cursor) (max 0 (- clamped-pos (home the-row))))))
        (setf (text-position cursor) 0
              (row cursor) 0
              (col cursor) 0))))

(defmethod valid-cursor-position ((model basic-editor-model) row col)
  (reload-text-structure model)
  (let* ((ts (text-structure model))
         (last (last-row ts))
         (target-row (nth-row ts row)))
    (and last
         target-row
         (integerp row)
         (integerp col)
         (<= 0 row (row last))
         (<= 0 col (max-col target-row)))))

(defmethod move-cursor-to ((model basic-editor-model) row col)
  (let ((target-row (nth-row (text-structure model) row)))
    (when target-row
      (reset-cursor-goal-column (cursor model))
      (move-cursor-to-position model (+ col (home target-row))))))

(defmethod move-cursor-left ((model basic-editor-model))
  (let ((pos (text-position (cursor model))))
    (when (and pos (> pos 0))
      (reset-cursor-goal-column (cursor model))
      (move-cursor-to-position model (1- pos)))))

(defmethod move-cursor-right ((model basic-editor-model))
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (or (text-position (cursor model)) 0)))
    (when (< pos len)
      (reset-cursor-goal-column (cursor model))
      (move-cursor-to-position model (1+ pos)))))

(defun %move-cursor-vertical (model direction)
  "Move CURSOR one row :UP or :DOWN while preserving a goal column."
  (let* ((ts (text-structure model))
         (cur (cursor model))
         (cur-row-num (and cur (row cur)))
         (target-row-num (case direction
                           (:up (and cur-row-num (1- cur-row-num)))
                           (:down (and cur-row-num (1+ cur-row-num)))))
         (target-row (and target-row-num (nth-row ts target-row-num))))
    (when target-row
      (let* ((goal-col (or (gethash cur *cursor-goal-columns*)
                           (col cur)
                           0))
             (target-col (min goal-col (%row-content-length target-row)))
             (target-pos (+ (home target-row) target-col)))
        (setf (gethash cur *cursor-goal-columns*) goal-col)
        (move-cursor-to-position model target-pos)
        (unless (eql (row cur) target-row-num)
          (setf (row cur) target-row-num
                (col cur) target-col
                (text-position cur) target-pos))))))

(defparameter *goal-col* nil)

(defun %step-row (model delta)
  (let* ((cur (cursor model))
         (ts (text-structure model))
         (target-row-num (+ (row cur) delta))
         (target-row (nth-row ts target-row-num)))
    (when target-row
      (let* ((goal (or *goal-col* (col cur) 0))
             (row-len (max 0 (- (end target-row)
                                (home target-row)
                                (if (ends-with-newline target-row) 1 0))))
             (col (min goal row-len)))
        (setf *goal-col* goal
              (row cur) target-row-num
              (col cur) col
              (text-position cur) (+ (home target-row) col))))))

(defmethod move-cursor-up ((model basic-editor-model))
  (%step-row model -1))

(defmethod move-cursor-down ((model basic-editor-model) ignored)
  (declare (ignore ignored))
  (%step-row model 1))

(defmethod move-cursor-home ((model basic-editor-model))
  (let* ((text (%text->string (text model)))
         (pos (max 0 (min (or (text-position (cursor model)) 0)
                          (length text))))
         (prev-nl (and (plusp pos)
                       (position #\Newline text :end pos :from-end t)))
         (line-start (if prev-nl (1+ prev-nl) 0)))
    (reset-cursor-goal-column (cursor model))
    (move-cursor-to-position model line-start)))

(defmethod move-cursor-end ((model basic-editor-model) ignored)
  (declare (ignore ignored))
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (max 0 (min (or (text-position (cursor model)) 0)
                          len)))
         (next-nl (position #\Newline text :start pos))
         (line-end (or next-nl len)))
    (reset-cursor-goal-column (cursor model))
    (move-cursor-to-position model line-end)))

(defmethod move-cursor-first-line-home ((model basic-editor-model))
  (reset-cursor-goal-column (cursor model))
  (move-cursor-to-position model 0))

(defmethod move-cursor-last-line-end ((model basic-editor-model))
  (let ((last (last-row (text-structure model))))
    (when last
      (reset-cursor-goal-column (cursor model))
      (move-cursor-to-position model (%row-last-index-pos last)))))
