(defpackage #:basic-editor
  (:use #:cl)
  (:import-from :serapeum
                ~>
                ->)
  (:import-from :defclass-std
                defclass/std)
  (:import-from :boxes
                model
                make-node
                make-node-right
                make-coordinates-relative
                node-text
                boxes-window
                width
                height
                text
                render
                bchar
                children
                add-children
                mouse-position
                mouse-over-p
                )
  (:local-nicknames (#:sy #:sycamore))
  (:export
   main
   draw-window
   process-event
   menu-bar
   open-file
   cancel-open-file
   save-file
   cancel-save-file
   *editor-backend*
   editor-backend
   headless-backend
   clops-gui-backend
   custom-backend
   start-clops-gui-editor
   start-custom-editor
   backend-set-clipboard
   backend-read-clipboard
   backend-present-open-dialog
   backend-present-save-dialog
   backend-present-about-dialog
   backend-confirm-discard
   backend-request-redraw
   backend-focus-editor
   backend-quit
   ))
