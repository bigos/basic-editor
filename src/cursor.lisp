(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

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
      (move-cursor-to-position model (+ col (home target-row))))))

(defmethod move-cursor-left ((model basic-editor-model))
  (let ((pos (text-position (cursor model))))
    (when (and pos (> pos 0))
      (move-cursor-to-position model (1- pos)))))

(defmethod move-cursor-right ((model basic-editor-model))
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (or (text-position (cursor model)) 0)))
    (when (< pos len)
      (move-cursor-to-position model (1+ pos)))))

(defmethod move-cursor-up ((model basic-editor-model))
  (let ((column (col (cursor model)))
        (previous-row (previous-row (text-structure model) (cursor model))))
    (when previous-row
      (move-cursor-to-position model
                              (max (home previous-row)
                                   (min (%row-last-index-pos previous-row)
                                        (+ column (home previous-row))))))))

(defmethod move-cursor-down ((model basic-editor-model) ignored)
  (declare (ignore ignored))
  (let ((column (col (cursor model)))
        (next-row (next-row (text-structure model) (cursor model))))
    (when next-row
      (move-cursor-to-position model
                              (max (home next-row)
                                   (min (%row-last-index-pos next-row)
                                        (+ column (home next-row))))))))

(defmethod move-cursor-home ((model basic-editor-model))
  (let ((cur-row (current-row (text-structure model) (cursor model))))
    (when cur-row
      (move-cursor-to-position model (home cur-row)))))

(defmethod move-cursor-end ((model basic-editor-model) ignored)
  (declare (ignore ignored))
  (let* ((ts (text-structure model))
         (cur-row (current-row ts (cursor model))))
    (when cur-row
      (let* ((text (%text->string (text model)))
             (row-end (end cur-row))
             (before-newline-p (ends-with-newline cur-row)))
        ;; With the updated %find-row-for-position, moving to ROW-END at a
        ;; wrap boundary resolves to (row, wrap-col) on CUR-ROW. At a logical
        ;; boundary it resolves to the next row's col 0, so back off to the
        ;; newline position.
        (move-cursor-to-position model
                                 (if before-newline-p
                                     (1- row-end)
                                     row-end))))))

(defmethod move-cursor-first-line-home ((model basic-editor-model))
  (move-cursor-to-position model 0))

(defmethod move-cursor-last-line-end ((model basic-editor-model))
  (let ((last (last-row (text-structure model))))
    (when last
      (move-cursor-to-position model (%row-last-index-pos last)))))
