(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

(defparameter *goal-col* nil)

(defun %row-content-length (row)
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
      (max 0 (- (end row)
                (home row)
                (if (ends-with-newline row) 1 0)))
      0))

(defun %row-last-index-pos (row)
  (if (and row (> (end row) (home row)))
      (1- (end row))
      (if row (home row) 0)))

(defun %row-contains-position-p (row next-row position row-index count)
  "True when POSITION belongs to ROW rather than the following row.
NEXT-ROW and ROW-INDEX/COUNT are used to keep the old boundary semantics:
a position equal to NEXT-ROW's HOME belongs to NEXT-ROW when ROW ends
with a newline, when ROW is not the first row, or when NEXT-ROW has content."
  (cond
    ((and next-row
          (or (> position (home next-row))
              (and (= position (home next-row))
                   (or (ends-with-newline row)
                       (< (1+ row-index) (1- count))
                       (> (end next-row) (home next-row))))))
     nil)
    ((and (<= (home row) position)
          (< position (end row)))
     t)
    ((and next-row
          (= position (end row))
          (= position (home next-row)))
     nil)
    ((<= (home row) position (end row))
     t)
    (t nil)))

(defun %find-row-for-position (text-structure position)
  (let* ((data (data text-structure))
         (count (hash-table-count data)))
    (when (plusp count)
      (loop for idx from 0 below count
            for r = (gethash idx data)
            for next-r = (gethash (1+ idx) data)
            when (and r (%row-contains-position-p r next-r position idx count))
              do (return r)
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
  "Predicate: return T when (ROW, COL) is a valid cursor position.
Does not reload the text structure as a side effect; callers that need
fresh structure should call RELOAD-TEXT-STRUCTURE first."
  (let* ((ts (text-structure model))
         (last (last-row ts))
         (target-row (and (integerp row) (nth-row ts row))))
    (and last
         target-row
         (integerp row)
         (integerp col)
         (<= 0 row (row last))
         (not (and (plusp row)
                   (= row (row last))
                   (= (home target-row) (end target-row))
                   (ends-with-newline (nth-row ts (1- row)))))
         (<= 0 col (max-col target-row)))))

(defmethod move-cursor-to ((model basic-editor-model) row col)
  (let* ((cur (cursor model))
         (target-row (nth-row (text-structure model) row)))
    (when (and cur target-row)
      (let ((safe-col (max 0 (min col (%row-content-length target-row)))))
        (setf *goal-col* nil
              (row cur) (row target-row)
              (col cur) safe-col
              (text-position cur) (+ (home target-row) safe-col))))))

(defmethod move-cursor-left ((model basic-editor-model))
  (let ((pos (text-position (cursor model))))
    (when (and pos (> pos 0))
      (setf *goal-col* nil)
      (move-cursor-to-position model (1- pos)))))

(defmethod move-cursor-right ((model basic-editor-model))
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (or (text-position (cursor model)) 0)))
    (when (< pos len)
      (setf *goal-col* nil)
      (move-cursor-to-position model (1+ pos)))))

(defun %step-row (model delta)
  (let* ((cur (cursor model))
         (ts (text-structure model))
         (target-row-num (+ (row cur) delta))
         (target-row (nth-row ts target-row-num)))
    (when target-row
      (let* ((goal (or *goal-col* (col cur) 0))
             (col (min goal (%row-content-length target-row))))
        (setf *goal-col* goal
              (row cur) target-row-num
              (col cur) col
              (text-position cur) (+ (home target-row) col))))))

(defmethod move-cursor-up ((model basic-editor-model))
  (%step-row model -1))

(defmethod move-cursor-down ((model basic-editor-model))
  (%step-row model 1))

(defmethod move-cursor-home ((model basic-editor-model))
  (let* ((text (%text->string (text model)))
         (pos (max 0 (min (or (text-position (cursor model)) 0)
                          (length text))))
         (prev-nl (and (plusp pos)
                       (position #\Newline text :end pos :from-end t)))
         (line-start (if prev-nl (1+ prev-nl) 0)))
    (setf *goal-col* nil)
    (move-cursor-to-position model line-start)))

(defmethod move-cursor-end ((model basic-editor-model) ignored)
  (declare (ignore ignored))
  (let* ((text (%text->string (text model)))
         (len (length text))
         (pos (max 0 (min (or (text-position (cursor model)) 0)
                          len)))
         (next-nl (position #\Newline text :start pos))
         (line-end (or next-nl len)))
    (setf *goal-col* nil)
    (move-cursor-to-position model line-end)))

(defmethod move-cursor-first-line-home ((model basic-editor-model))
  (setf *goal-col* nil)
  (move-cursor-to-position model 0))

(defmethod move-cursor-last-line-end ((model basic-editor-model))
  (let ((last (last-row (text-structure model))))
    (when last
      (setf *goal-col* nil)
      (move-cursor-to-position model (%row-last-index-pos last)))))
