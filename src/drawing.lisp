(in-package #:basic-editor)

(defun calculate-chars (model)
  (let* ((vp (view-port model))
         (x0 (x-offset vp))
         (y0 (y-offset vp))
         (font-desc (font-desc vp))
         (first-line (first-line vp))
         (first-column (first-column vp))
         (line-height (line-height vp))
         (char-width (char-width vp))
         (max-column (max-column vp))
         (wrap-column (wrap-column vp)))
    (loop for c across (%text->string (text model))
          for i from 0
          for row = 0 then (if (char= c #\Newline) (1+ row) row)
          for col = 0 then (if (char= c #\Newline) 0 (1+ col))
          for maxcol = 0 then (max maxcol col)
          for col-wrapped = 0 then (if (or (char= c #\Newline)
                                           (> (1+ col-wrapped) wrap-column))
                                       0
                                       (1+ col-wrapped))
          for row-wrapped = 0 then (if (char= c #\Newline)
                                       (1+ row-wrapped)
                                       (if (> (1+ col-wrapped) wrap-column)
                                           (1+ row-wrapped)
                                           row-wrapped))
          for x = (+ x0 (* (- col first-column) char-width))
            then (+ x0 (* (- col first-column) char-width))
          for y = (+ y0 (* (- row-wrapped first-line) line-height))
            then (+ y0 (* (- row-wrapped first-line) line-height))
          collect (list :index i
                        :char c
                        :row row
                        :col col
                        :maxcol maxcol
                        :col-wrapped col-wrapped
                        :row-wrapped row-wrapped
                        :x x
                        :y y
                        :font-desc font-desc))))
