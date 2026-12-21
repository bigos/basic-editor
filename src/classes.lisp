(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:basic-editor)

(defclass/std view-port ()
  ((size :std (cons nil nil))
   (lines :std 0)
   (max-column :std 0)
   (first-line :std 0)
   (first-column :std 0)))

(defclass/std text-row ()
  ((row  :type integer)
   (home :type integer)
   (end  :type integer)
   (ends-with-newline :std nil :type boolean
                      :documentation "T when the last character of this row is a NEWLINE."))
  (:documentation
   "Element of text-structure hash."))

(defclass/std text-structure ()
  ((data :std (make-hash-table :test #'eql)
         :type hash-table
         :documentation "Hash mapping 0-based row numbers to text-row instances."))
  (:documentation
   "A hash where the keys are row numbers starting at 0 and values are instances of text-row."))

(defclass/std basic-editor-window (boxes:boxes-window)
  ((model :std nil
          :documentation "Editor model bound to this window, if any.")))

(defclass/std basic-editor-character (boxes:node-character)
  ((row)
   (col)
   (trim-row)
   (trim-col)
   (pos)
   (outside)))

(defclass/std basic-editor-cursor (boxes:node-character)
  ((row)
   (col)
   (pos)
   (outside)))

(defclass/std cursor (boxes:node-character)
  ((row)
   (col)
   (text-position)))

(defclass/std basic-editor-model (boxes:model)
  ((text :std (sy:rope ""))
   (text-structure :std (make-instance 'text-structure)
                   :type text-structure)
   (cursor :std (make-instance 'cursor :row 0 :col 0 :text-position 0))
   (view-port :std (make-instance 'view-port))
   (all-lines-count :std 0)
   (text-wrap :std :wrap
              :documentation "Text display mode: :trim or :wrap.")
   (world)
   (seen-chars)
   (current-file :documentation "A cons used in open-file and other file dialogs.")
   (modified-p :std nil
               :documentation "Non-nil when buffer has unsaved changes.")
   (undo-stack :std nil
               :documentation "List of previous editor snapshots for undo.")
   (redo-stack :std nil
               :documentation "List of undone editor snapshots for redo.")
   (wrap-at-column :std 80
                   :documentation "Column threshold when wrapping text.")
   (selection-anchor :std nil
                     :documentation "Start offset of active selection, or NIL.")
   (search-state :std nil
                 :documentation "Active Find state plist: :query, :origin, :last-match, :active-p, or NIL.")
   (host-ops :std (make-headless-host-ops)
             :documentation "Host port struct for dialogs, clipboard, quit, and focus.")))
