(declaim (optimize (speed 0) (safety 3) (debug 3)))
;;; basic-editor

;; (ql:quickload :basic-editor)
;; (basic-editor:main)
;; (warn "hello")

(in-package #:basic-editor)
;; (setf *break-on-signals* t)
;; (setf *print-circle* t)

;;; minimal window -------------------------------------------------------------
(defun print-object-inner (obj stream)
  (print-unreadable-object (obj stream :type t :identity t)
    #+sbcl
    (format stream "~a"
            (loop for sl in (sb-mop:class-slots (class-of obj))
                  for slot-name = (sb-mop:slot-definition-name sl)
                  collect (cons slot-name
                                (if (slot-boundp obj slot-name)
                                    (format nil "~S" (slot-value obj slot-name))
                                    "---unbound---"))))
    #-sbcl
    (format stream "~S" (type-of obj))))

(defmethod print-object ((obj basic-editor-character) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~s" (list
                         :rel
                         (boxes:x (boxes:coordinates-relative obj))
                         (boxes:y (boxes:coordinates-relative obj))
                         :wh
                         (boxes:width obj)
                         (boxes:height obj)
                         :row/col
                         (row obj)
                         (col obj)
                         :out
                         (outside obj)))))

(defmethod print-object ((obj text-row) stream)
  (print-object-inner obj stream))

;;; ============================================================================
(declaim (ftype (function (basic-editor-model &optional t) *) %ensure-cursor-visible))

(defun %text->string (text)
  (cond
    ((null text) "")
    ((stringp text) text)
    (t (sy:rope-string text))))

(defun %text-length (text)
  (cond
    ((null text) 0)
    ((stringp text) (length text))
    (t
     (let* ((pkg (find-package :sy))
            (sym (and pkg (find-symbol "ROPE-LENGTH" pkg))))
       (if (and sym (fboundp sym))
           (funcall (symbol-function sym) text)
           (length (%text->string text)))))))

(defun print-text-stats (model)
  (let ((rx (sample-text-stats model))
        (txt (%text->string (text model))))
    (loop for r being the hash-value of rx
          do (let ((rtext (row-text r txt)))
               (format t "row ~S - ~S~%"
                       (row r)
                       rtext)))))

(defmethod row-text ((row text-row) text)
  (let ((str (%text->string text)))
    (subseq str
            (min (home row) (length str))
            (min (end row) (length str)))))

(defmethod the-container ((model basic-editor-model))
  (when (world model)
    (first (boxes:children (world model)))))

(defun model-characters (model)
  (let ((container (the-container model)))
    (when container
      (let ((box-index 0)
            (container-children (boxes:children container)))
        (when (< box-index (length container-children))
          (boxes:children (elt container-children box-index)))))))

;;; ----------------------------------------------------------------------------
(defparameter *confirm-discard-modified-fn*
  (lambda (prompt)
    (declare (ignore prompt))
    t)
  "Function of one argument (PROMPT) returning non-nil to discard unsaved changes.")

(defun %confirm-discard-modified (model prompt)
  (if (or (null model) (not (modified-p model)))
      t
      (let ((fn (host-ops-confirm-discard-fn (model-host-ops model))))
        (if fn
            (funcall fn prompt)
            t))))

(defmethod initialize-instance :after ((model basic-editor-model) &key)
  (new-file model :force t)
  (assert (equal "" (%text->string (text model)))))

(defun new-file (model &key (force nil))
  (when (or force
            (%confirm-discard-modified
             model
             "Discard unsaved changes and create a new file?"))
    (clear-selection model)
    (setf (text model) (sy:rope ""))
    (reload-text-structure model)
    (move-cursor-to-position model 0)
    (setf *goal-col* nil)
    (when (and model (view-port model))
      (setf (first-line (view-port model)) 0
            (first-column (view-port model)) 0))
    (setf (current-file model) nil
          (modified-p model) nil
          (undo-stack model) nil
          (redo-stack model) nil)
    t))

(defun %call-app-quit (&optional (model *basic-editor-model*))
  "Close every GTK window and quit the application. No-op outside GTK or in testing."
  (unless (eq *environment* :testing)
    (let ((fn (host-ops-quit-fn (model-host-ops model))))
      (when fn (funcall fn)))))

(defun request-quit (&optional (model *basic-editor-model*) &key (force nil))
  (when (or force
            (%confirm-discard-modified
             model
             "Discard unsaved changes and quit?"))
    (%call-app-quit model)
    t))

(defun %status-filename (model)
  (let* ((cf (and model (slot-boundp model 'current-file) (current-file model)))
         (raw (cond
                ((null cf) nil)
                ((consp cf) (cdr cf))
                (t cf)))
         (clean (%uri-or-path->filepath raw)))
    (if (and clean (plusp (length clean)))
        (let ((name (file-namestring (pathname clean))))
          (if (and name (plusp (length name))) name clean))
        "[No Name]")))

(defun format-status-line (&optional (model *basic-editor-model*))
  (if (null model)
      "[No Name]  L1:C1"
      (let* ((st (%search-state model)))
        (if (and st (getf st :active-p))
            (format nil "Find: ~A" (or (getf st :query) ""))
            (let* ((dirty-mark (if (modified-p model) "*" " "))
                   (fname (%status-filename model))
                   (cur (and (slot-boundp model 'cursor) (cursor model)))
                   (line (1+ (or (and cur (row cur)) 0)))
                   (col (1+ (or (and cur (col cur)) 0)))
                   (wrap (and (slot-boundp model 'text-wrap) (text-wrap model))))
              (if wrap
                  (format nil "~A~A  L~D:C~D  [~A]" dirty-mark fname line col wrap)
                  (format nil "~A~A  L~D:C~D" dirty-mark fname line col)))))))

(defun format-window-title (&optional (model *basic-editor-model*))
  (let* ((dirty (and model (modified-p model)))
         (fname (%status-filename model))
         (prefix (if dirty "* " "")))
    (format nil "~A~A — Basic-Editor" prefix fname)))

;;; ----------------------------------------------------------------------------
(defmethod previous-row ((text-structure text-structure) (cursor cursor))
  (gethash (1- (row cursor)) (data text-structure)))

(defmethod current-row ((text-structure text-structure) (cursor cursor))
  (gethash (row cursor) (data text-structure)))

(defmethod next-row ((text-structure text-structure) (cursor cursor))
  (gethash (1+ (row cursor)) (data text-structure)))

(defmethod last-row ((text-structure text-structure))
  (let ((the-data (data text-structure)))
    (gethash (1- (hash-table-count the-data)) the-data)))

(defmethod nth-row ((text-structure text-structure) nth)
  (gethash nth (data text-structure)))

;;; ----------------------------------------------------------------------------

(defmethod wrap-toggle ((model basic-editor-model))
  (setf (text-wrap model) (ecase (text-wrap model)
                            (:trim :wrap)
                            (:wrap :trim))))

(defun sample-text-stats (model)
  "Build the row hash. In :WRAP mode, walk line-by-line and wrap at
WRAP-AT-COLUMN into visual rows. In :TRIM mode, emit one row per logical
line. HOME is the offset of a row's first char; END is one past its last char
(including any terminating newline). Empty text yields one empty row.

The per-row break decision is delegated to %WRAP-BREAK-P so that
SAMPLE-TEXT-STATS and CALCULATE-CHARS agree on wrap boundaries."
  (let* ((text (%text->string (text model)))
         (wrap-p (eq (text-wrap model) :wrap))
         (wrap-col (max 1 (or (wrap-at-column model) 80)))
         (lines-hash (make-hash-table :test #'eql))
         (len (length text))
         (pos 0)
         (row 0))
    (labels ((emit (home end)
               (setf (gethash row lines-hash)
                     (make-instance 'text-row
                                    :row row
                                    :home home
                                    :end end
                                    :ends-with-newline
                                    (and (plusp end)
                                         (<= end len)
                                         (char= #\Newline (char text (1- end))))))
               (incf row)))
      (if (zerop len)
          (emit 0 0)
          (progn
            (loop while (< pos len)
                  for nl = (position #\Newline text :start pos)
                  for line-end = (or nl len)
                  for row-end  = (if nl (1+ nl) len)
                  for line-len = (- line-end pos)
                  do (cond
                       ((or (not wrap-p) (<= line-len wrap-col))
                        (emit pos row-end))
                       (t
                        ;; Wrapping within the logical line; %WRAP-BREAK-P
                        ;; decides whether the next character starts a new
                        ;; visual row given the current column count.
                        (let ((start pos))
                          (loop while (< start line-end)
                                for col-count from 0
                                do (let* ((next-start (+ start wrap-col))
                                          (last (>= next-start line-end)))
                                     (emit start
                                           (if last row-end next-start))
                                     (setf start next-start))))))
                  (setf pos row-end))
            (when (and (plusp len)
                       (char= #\Newline (char text (1- len))))
              (emit len len))))
      lines-hash)))

(defmethod reload-text-structure ((model basic-editor-model))
  (setf (text-structure model) (make-instance 'text-structure
                                              :data (sample-text-stats model))))

;;; ----------------------------------------------------------------------------
(defmethod find-cursor-position ((model basic-editor-model))
  (let ((cur-row (current-row (text-structure model) (cursor model))))
    (when cur-row
      (+ (col (cursor model))
         (home cur-row)))))

(defun %min-or-nil (seq key-fn)
  (when seq
    (loop for item in seq
          minimize (funcall key-fn item))))

(defun %max-or-nil (seq key-fn)
  (when seq
    (loop for item in seq
          maximize (funcall key-fn item))))

(defmethod find-first-visible-row ((model basic-editor-model))
  (%min-or-nil (seen-chars model) #'row))

(defmethod find-last-visible-row ((model basic-editor-model))
  (%max-or-nil (seen-chars model) #'row))

(defmethod find-first-visible-col ((model basic-editor-model))
  (%min-or-nil (seen-chars model) #'col))

(defmethod find-last-visible-col ((model basic-editor-model))
  (%max-or-nil (seen-chars model) #'col))

(defmethod find-page-rows ((model basic-editor-model))
  (let ((first-r (find-first-visible-row model))
        (last-r (find-last-visible-row model)))
    (if (and first-r last-r)
        (- last-r first-r)
        0)))

;;; main =======================================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "File"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "New" "new")
        (gui-menu:prepare-item-simple lisp-window app menu "Open" "open")
        (gui-menu:prepare-item-simple lisp-window app menu "Save" "save")
        (gui-menu:prepare-item-simple lisp-window app menu "Save As" "save-as")))
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit"))))
     (gui-menu:prepare-submenu
      "Edit"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Undo" "undo")
        (gui-menu:prepare-item-simple lisp-window app menu "Redo" "redo")
        (gui-menu:prepare-item-simple lisp-window app menu "Cut" "cut")
        (gui-menu:prepare-item-simple lisp-window app menu "Copy" "copy")
        (gui-menu:prepare-item-simple lisp-window app menu "Paste" "paste"))))

     (gui-menu:prepare-submenu
      "Help"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "About" "about")))))
    (values menu)))

(defun about-dialog ()
  (list :authors (list "Jacek Podkanski")
        :website "https://github.com/bigos/basic-editor"
        :program-name "Basic Editor"
        :comments (format nil "~A~%~A"
                          "Basic Editor"
                          "A sample editor experiment written in SBCL Common Lisp")
        :license "Public Domain"
        :system-information (format nil "~A~%~A~%~A~%~A~%~A~%"
                                    (lisp-implementation-type)
                                    (lisp-implementation-version)
                                    (uiop/os:detect-os)
                                    (uiop/os:architecture)
                                    (uiop/os:implementation-identifier))
        :logo-icon-name "applications-development"))

(defun main (&key (testing nil) (background t))
  (setf
   gui-app:*client*
   (make-instance 'gui-app:client
                  :process-event 'basic-editor:process-event
                  :draw          'basic-editor:draw-window
                  :menu-bar      'basic-editor:menu-bar
                  :open-file     'basic-editor:open-file
                  :cancel-open   'basic-editor:cancel-open-file
                  :save-file     'basic-editor:save-file
                  :cancel-save   'basic-editor:cancel-save-file)
   gui-window-gtk:*initial-window-width* 600
   gui-window-gtk:*initial-window-height* 400
   gui-window-gtk:*initial-title* "Basic-Editor"
   *basic-editor-model* (make-instance 'basic-editor-model
                                       :host-ops (if testing
                                                     (make-headless-host-ops)
                                                     (make-gtk-host-ops)))
   boxes:*model* *basic-editor-model*)

  (if testing
      (let ((experimental-window (make-instance 'basic-editor-window
                                                :model *basic-editor-model*)))
        (setf *environment* :testing)
        (setf (gui-window:gir-window experimental-window) :testing)
        (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
        (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
        experimental-window)
      (let ((win (make-instance 'basic-editor-window
                                :model *basic-editor-model*)))
        (setf *environment* :development)
        (if background
            (gui-window-gtk:window-main-async win)
            (gui-window-gtk:window-main win)))))

(-> experiment () null)
(defun experiment ()
  (let ((ew (main :testing t)))
    (process-event ew :resize '(400 500))
    (process-event ew :motion-enter '(0 0))
    (process-event ew :motion '(10 10))
    nil))

;;; =========================== undo / redo ====================================
(defun %make-editor-snapshot (model)
  (list :text (%text->string (text model))
        :pos (or (and (cursor model) (text-position (cursor model))) 0)
        :modified-p (modified-p model)))

(defun %push-undo-snapshot (model)
  (when (and model (cursor model))
    (push (%make-editor-snapshot model) (undo-stack model))
    (setf (redo-stack model) nil)))

(defun %apply-editor-snapshot (model snapshot &key modified)
  (when (and model (cursor model) snapshot)
    (let* ((str (or (getf snapshot :text) ""))
           (pos (or (getf snapshot :pos) 0))
           (safe-pos (max 0 (min pos (length str)))))
      (setf (text model) (sy:rope str))
      (reload-text-structure model)
      (move-cursor-to-position model safe-pos)
      (setf *goal-col* nil)
      (clear-selection model)
      (setf (modified-p model) modified))))

(defun undo-edit (&optional (model *basic-editor-model*))
  (when (and model (cursor model) (undo-stack model))
    (let ((prev (pop (undo-stack model))))
      (push (%make-editor-snapshot model) (redo-stack model))
      (%apply-editor-snapshot model prev :modified (getf prev :modified-p))
      t)))

(defun redo-edit (&optional (model *basic-editor-model*))
  (when (and model (cursor model) (redo-stack model))
    (let ((next (pop (redo-stack model))))
      (push (%make-editor-snapshot model) (undo-stack model))
      (%apply-editor-snapshot model next :modified (getf next :modified-p))
      t)))

;;; =========================== clipboard & edits ==============================
(defun %clamp-selection-anchor (model text-len)
  (when (and model (selection-anchor model))
    (setf (selection-anchor model)
          (max 0 (min (selection-anchor model) text-len)))))

(defun %splice-text-at-edit (model insert-str &key (delete-start nil) (delete-end nil))
  "Atomically apply an optional [DELETE-START, DELETE-END) deletion and INSERT-STR
insertion with a single undo snapshot and a single text-structure reload."
  (when (and model (cursor model))
    (let* ((text (%text->string (text model)))
           (len (length text))
           (cur-pos (or (text-position (cursor model)) 0))
           (has-del (and delete-start delete-end))
           (s (if has-del (max 0 (min delete-start len)) (max 0 (min cur-pos len))))
           (e (if has-del (max s (min delete-end len)) s))
           (ins (or insert-str ""))
           (will-delete (< s e))
           (will-insert (plusp (length ins))))
      (when (or will-delete will-insert)
        (%push-undo-snapshot model)
        (let* ((prefix (subseq text 0 s))
               (suffix (subseq text e))
               (new-pos (+ s (length ins))))
          (setf (text model) (sy:rope (concatenate 'string prefix ins suffix))
                (modified-p model) t)
          (reload-text-structure model)
          (move-cursor-to-position model new-pos)
          (setf *goal-col* nil)
          (clear-selection model)
          t)))))

(defmethod insert-character-at-cursor ((model basic-editor-model) entered key-name)
  (when (and model (cursor model))
    (let* ((sel (selection-range model))
           (entered-key (if (member key-name '("Return" "Enter") :test #'equal)
                            (format nil "~%")
                            entered)))
      (%splice-text-at-edit model
                            entered-key
                            :delete-start (and sel (car sel))
                            :delete-end (and sel (cdr sel))))))

(defmethod insert-string-at-cursor ((model basic-editor-model) str)
  (when (and model (cursor model) (stringp str) (plusp (length str)))
    (let ((sel (selection-range model)))
      (%splice-text-at-edit model
                            str
                            :delete-start (and sel (car sel))
                            :delete-end (and sel (cdr sel))))))

(defun paste-from-clipboard (&optional (model *basic-editor-model*))
  (when (and model (cursor model))
    (let ((get-fn (host-ops-clipboard-get-fn (model-host-ops model))))
      (when get-fn
        (funcall get-fn
                 (lambda (txt)
                   (when (and txt (plusp (length txt)))
                     (insert-string-at-cursor model txt))))))))

(defun copy-text-to-clipboard (str &optional (model *basic-editor-model*))
  (when (stringp str)
    (let ((set-fn (host-ops-clipboard-set-fn (model-host-ops model))))
      (when set-fn (funcall set-fn str)))))

(defmethod delete-range ((model basic-editor-model) start end)
  (when (and model (cursor model))
    (let* ((text (%text->string (text model)))
           (len (length text))
           (s (max 0 (min start len)))
           (e (max s (min end len))))
      (when (< s e)
        (let ((removed (subseq text s e)))
          (%splice-text-at-edit model nil :delete-start s :delete-end e)
          (%clamp-selection-anchor model (%text-length (text model)))
          removed)))))

(defun cut-text-to-clipboard (str &optional (model *basic-editor-model*) start end)
  (when (stringp str)
    (copy-text-to-clipboard str model)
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
    (let ((len (%text-length (text model))))
      (if (plusp len)
          (progn
            (setf (selection-anchor model) 0)
            (move-cursor-to-position model len)
            (setf *goal-col* nil))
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
          (copy-text-to-clipboard str model))))))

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
            (%splice-text-at-edit model
                                  nil
                                  :delete-start (car sel)
                                  :delete-end (cdr sel))
            (clear-selection model))
          (let* ((cur-pos (text-position (cursor model)))
                 (text (%text->string (text model))))
            (when (and (not (string= text ""))
                       cur-pos
                       (>= cur-pos 0)
                       (< cur-pos (length text)))
              (%splice-text-at-edit model
                                    nil
                                    :delete-start cur-pos
                                    :delete-end (1+ cur-pos))))))))

;;; =========================== find ============================================

(defun %search-state (model)
  "Return the model's search-state plist, or NIL."
  (and model (slot-boundp model 'search-state) (search-state model)))

(defun %set-search-state (model state)
  (when model
    (setf (search-state model) state)))

(defun %search-query (model)
  (getf (%search-state model) :query))

(defun %search-active-p (model)
  (getf (%search-state model) :active-p))

(defun %ensure-search-state (model)
  (or (%search-state model)
      (let ((st (list :query "" :origin (or (text-position (cursor model)) 0)
                      :last-match nil :active-p nil)))
        (%set-search-state model st)
        st)))

(defun %find-next-position (text query start)
  "Return the start position of the next occurrence of QUERY at or after START,
or NIL. If START is past the last match, wraps to 0."
  (when (and (stringp query) (plusp (length query)) (stringp text))
    (let* ((len (length text))
           (qlen (length query))
           (start (max 0 (min start len)))
           (pos (search query text :start2 start)))
      (or pos
          (when (plusp start)
            (search query text :start2 0))))))

(defun %find-prev-position (text query start)
  "Return the start position of the previous occurrence of QUERY strictly before
START, wrapping to the last match if none."
  (when (and (stringp query) (plusp (length query)) (stringp text))
    (let* ((len (length text))
           (qlen (length query))
           (start (max 0 (min start len)))
           (limit (1- start)))
      (flet ((find-last-at-or-before (upper-limit)
               (let ((best nil)
                     (scan 0))
                 (loop while (<= scan (- len qlen))
                       for hit = (search query text :start2 scan)
                       while hit
                       do (cond
                            ((<= hit upper-limit)
                             (setf best hit)
                             (setf scan (1+ hit)))
                            (t
                             (return))))
                 best)))
        (or (when (>= limit 0)
              (find-last-at-or-before limit))
            (find-last-at-or-before (- len qlen)))))))

(defun %select-match (model pos query)
  "Select the occurrence of QUERY at POS (anchor=POS, cursor=POS+LEN)."
  (when (and model pos query)
    (setf (selection-anchor model) pos)
    (move-cursor-to-position model (+ pos (length query)))
    (setf *goal-col* nil)
    (%ensure-cursor-visible model)))

(defun search-begin (&optional (model *basic-editor-model*))
  "Enter Find mode. Starts a new query and preserves the cursor position as the origin."
  (when (and model (cursor model))
    (let* ((pos (or (text-position (cursor model)) 0))
           (st (%ensure-search-state model)))
      (setf (getf st :origin) pos
            (getf st :active-p) t
            (getf st :query) ""
            (getf st :last-match) nil)
      (%set-search-state model st)
      t)))

(defun search-end (&optional (model *basic-editor-model*))
  "Leave Find mode, keeping the current query for F3 reuse."
  (when model
    (let ((st (%search-state model)))
      (when st
        (setf (getf st :active-p) nil)
        (%set-search-state model st)))
    t))

(defun search-append (model str)
  "Append STR to the current query while in Find mode."
  (when (and model (stringp str))
    (let ((st (%ensure-search-state model)))
      (setf (getf st :active-p) t
            (getf st :query) (concatenate 'string (or (getf st :query) "") str)
            (getf st :last-match) nil)
      (%set-search-state model st))))

(defun search-backspace (model)
  "Remove the last character of the current query."
  (when model
    (let* ((st (%ensure-search-state model))
           (q (or (getf st :query) "")))
      (setf (getf st :query) (if (plusp (length q)) (subseq q 0 (1- (length q))) "")
            (getf st :last-match) nil)
      (%set-search-state model st))))

(defun search-next (&optional (model *basic-editor-model*))
  "Jump to the next occurrence of the current query, wrapping around."
  (when model
    (let* ((st (%search-state model))
           (query (getf st :query))
           (text (%text->string (text model)))
           (from (or (and st (getf st :last-match))
                     (and (cursor model) (text-position (cursor model)))
                     0)))
      (when (and query (plusp (length query)))
        (let* ((search-from (if st (if (getf st :last-match)
                                       (1+ from)
                                       from)
                                from))
               (pos (%find-next-position text query search-from)))
          (when pos
            (%select-match model pos query)
            (setf (getf st :last-match) pos)
            (%set-search-state model st)
            t))))))

(defun search-prev (&optional (model *basic-editor-model*))
  "Jump to the previous occurrence of the current query, wrapping around."
  (when model
    (let* ((st (%search-state model))
           (query (getf st :query))
           (text (%text->string (text model)))
           (from (or (and st (getf st :last-match))
                     (and (cursor model) (text-position (cursor model)))
                     0)))
      (when (and query (plusp (length query)))
        (let ((pos (%find-prev-position text query from)))
          (when pos
            (%select-match model pos query)
            (setf (getf st :last-match) pos)
            (%set-search-state model st)
            t))))))
