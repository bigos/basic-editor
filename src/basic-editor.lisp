;;; =========================== clipboard ======================================
(defun %clamp-selection-anchor (model text-len)
  (when (and model (selection-anchor model))
    (setf (selection-anchor model)
          (max 0 (min (selection-anchor model) text-len)))))

(defmethod insert-character-at-cursor ((model basic-editor-model) entered key-name)
  (when (and model (cursor model))
    (let ((sel (selection-range model)))
      (when sel
        (delete-range model (car sel) (cdr sel))))
    (let* ((cur-pos (or (text-position (cursor model)) 0))
           (entered-key (if (equal key-name "Return")
                            (format nil "~%")
                            entered))
           (text (%text->string (text model)))
           (safe-pos (max 0 (min cur-pos (length text)))))
      (setf (text model) (sy:rope (concatenate 'string
                                               (subseq text 0 safe-pos)
                                               entered-key
                                               (subseq text safe-pos))))
      (reload-text-structure model)
      (move-cursor-to-position model (1+ safe-pos))
      (clear-selection model))))

(defmethod insert-string-at-cursor ((model basic-editor-model) str)
  (when (and model (cursor model) (stringp str) (plusp (length str)))
    (let ((sel (selection-range model)))
      (when sel
        (delete-range model (car sel) (cdr sel))))
    (let* ((cur-pos (or (text-position (cursor model)) 0))
           (text (%text->string (text model)))
           (safe-pos (max 0 (min cur-pos (length text)))))
      (setf (text model) (sy:rope (concatenate 'string
                                               (subseq text 0 safe-pos)
                                               str
                                               (subseq text safe-pos))))
      (reload-text-structure model)
      (move-cursor-to-position model (+ safe-pos (length str)))
      (clear-selection model))))

(defun paste-from-clipboard (&optional (model *basic-editor-model*))
  (when (and model (cursor model))
    (gui-window-gtk:clipboard-read-text
     (lambda (txt)
       (when (and txt (plusp (length txt)))
         (insert-string-at-cursor model txt))))))

(defun copy-text-to-clipboard (str)
  (when (stringp str)
    (gui-window-gtk:clipboard-set-text str)))

(defmethod delete-range ((model basic-editor-model) start end)
  (when (and model (cursor model))
    (let* ((text (%text->string (text model)))
           (len (length text))
           (s (max 0 (min start len)))
           (e (max s (min end len))))
      (when (< s e)
        (let ((removed (subseq text s e)))
          (setf (text model) (sy:rope (concatenate 'string
                                                   (subseq text 0 s)
                                                   (subseq text e))))
          (reload-text-structure model)
          (move-cursor-to-position model s)
          (%clamp-selection-anchor model (length (%text->string (text model))))
          removed)))))

(defun cut-text-to-clipboard (str &optional (model *basic-editor-model*) start end)
  (when (stringp str)
    (gui-window-gtk:clipboard-set-text str)
    (when (and model start end)
      (delete-range model start end))
    str))

(defun selected-text-and-range (model start end)
  (when (and model start end)
    (let* ((text (%text->string (text model)))
           (len (length text))
           (s (max 0 (min start end len)))
           (e (max start end)))
      (setf e (max s (min e len)))
      (when (< s e)
        (values (subseq text s e) s e)))))

(defun select-all (&optional (model *basic-editor-model*))
  (when (and model (cursor model))
    (let ((len (length (%text->string (text model)))))
      (if (plusp len)
          (progn
            (setf (selection-anchor model) 0)
            (move-cursor-to-position model len))
          (clear-selection model)))))

(defun clear-selection (model)
  (when model
    (setf (selection-anchor model) nil)))

(defun ensure-selection-anchor (model)
  (when (and model
             (null (selection-anchor model))
             (cursor model))
    (setf (selection-anchor model)
          (or (text-position (cursor model)) 0))))

(defun selection-range (model)
  (when (and model
             (selection-anchor model)
             (cursor model)
             (text-position (cursor model)))
    (let* ((a (selection-anchor model))
           (b (text-position (cursor model)))
           (start (min a b))
           (end (max a b)))
      (when (< start end)
        (cons start end)))))

(defun copy-selection (&optional (model *basic-editor-model*))
  (let ((range (selection-range model)))
    (when range
      (multiple-value-bind (str s e)
          (selected-text-and-range model (car range) (cdr range))
        (declare (ignore s e))
        (when str
          (copy-text-to-clipboard str))))))

(defun cut-selection (&optional (model *basic-editor-model*))
  (let ((range (selection-range model)))
    (when range
      (multiple-value-bind (str s e)
          (selected-text-and-range model (car range) (cdr range))
        (when str
          (cut-text-to-clipboard str model s e)
          (clear-selection model))))))

(defmethod delete-character-at-cursor ((model basic-editor-model))
  (when (and model (cursor model))
    (let ((sel (selection-range model)))
      (if sel
          (progn
            (delete-range model (car sel) (cdr sel))
            (clear-selection model))
          (let* ((cur-pos (text-position (cursor model)))
                 (text (%text->string (text model))))
            (when (and (not (string= text ""))
                       cur-pos
                       (>= cur-pos 0)
                       (< cur-pos (length text)))
              (setf (text model) (sy:rope (concatenate 'string
                                                       (subseq text 0 cur-pos)
                                                       (subseq text (1+ cur-pos)))))
              (reload-text-structure model)
              (move-cursor-to-position model cur-pos)
              (%clamp-selection-anchor model (length (%text->string (text model))))))))))
