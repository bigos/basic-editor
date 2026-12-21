(in-package #:basic-editor)

(defun %gtk-fn (symbol-name)
  (let* ((pkg (find-package :gui-window-gtk))
         (sym (and pkg (find-symbol symbol-name pkg))))
    (and sym (fboundp sym) (symbol-function sym))))

(defun make-gtk-host-ops (&key (fallback-confirm-fn *confirm-discard-modified-fn*))
  "Host operations backed by gui-window-gtk when available."
  (%make-host-ops
   :confirm-discard-fn
   (lambda (prompt)
     (let ((fn (%gtk-fn "CONFIRM-DIALOG")))
       (or (and fn (funcall fn :title "Unsaved Changes" :message prompt))
           (and fallback-confirm-fn (funcall fallback-confirm-fn prompt)))))
   :quit-fn
   (lambda ()
     (let ((fn (%gtk-fn "CLOSE-ALL-WINDOWS-AND-QUIT")))
       (when fn (funcall fn))))
   :clipboard-get-fn
   (lambda (cb)
     (let ((fn (%gtk-fn "CLIPBOARD-READ-TEXT")))
       (when fn (funcall fn cb))))
   :clipboard-set-fn
   (lambda (text)
     (let ((fn (%gtk-fn "CLIPBOARD-SET-TEXT")))
       (when fn (funcall fn text))))
   :open-dialog-fn
   (lambda ()
     (let ((fn (%gtk-fn "PRESENT-FILE-OPEN-DIALOG")))
       (when fn (funcall fn))))
   :save-dialog-fn
   (lambda (&key title initial-folder initial-file)
     (let ((fn (%gtk-fn "PRESENT-FILE-SAVE-DIALOG")))
       (when fn
         (funcall fn
                  :title title
                  :initial-folder initial-folder
                  :initial-file initial-file))))
   :about-dialog-fn
   (lambda (spec)
     (let ((fn (%gtk-fn "PRESENT-ABOUT-DIALOG")))
       (when fn (funcall fn spec))))
   :steal-focus-fn
   (lambda (window)
     (unless (eq *environment* :testing)
       (gui-window:steal-focus window)))))
