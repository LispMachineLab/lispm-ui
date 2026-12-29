;;; notes-app.el --- Master-detail Notes app using only lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Standalone master-detail multi-route application depending only on `lispm-ui'.
;; Demonstrates `lispm-kit-define-app' with `:layout 'master-detail', graphical
;; bevel sidebar buttons, cards, Markdown rendering, key-value inspector,
;; navigation history (`lispm-kit-app-navigate' / `back'), and toasts.
;;
;; Run directly from the `lispm-ui' repository root:
;;
;;   emacs -Q -L src -l examples/notes-app.el -f lispm-ui-example-notes

;;; Code:

(require 'cl-lib)
(require 'lispm-ui)

(defconst lispm-ui-example-notes--seed
  '((:id "welcome" :title "Welcome to LispM UI" :tag "Guide"
     :body "Build native-looking **Emacs 30.1+** applications\nwith zero external LispM dependencies.\n\n- Click notes in the sidebar or press `j` / `k`\n- Click **+ New Note** or press `n` to add a note\n- Click **Inspect Metadata** or press `RET` for details")
    (:id "architecture" :title "Clean Layering" :tag "Design"
     :body "`lispm-ui` owns palettes, SVG controls, FRP signals,\nForm 2.0, and App Kit 2.0.\n\nApps stay completely decoupled from host shells.")
    (:id "shortcuts" :title "Keyboard Navigation" :tag "Tips"
     :body "Every button and sidebar item supports both mouse\nclicks and keyboard navigation via `TAB`, `S-TAB`,\n`RET`, and single-key app commands."))
  "Initial seed notes for the standalone Notes example.")

(defun lispm-ui-example-notes--find (state id)
  "Return note plist with ID from STATE, or the first note."
  (or (cl-find id (plist-get state :notes)
               :key (lambda (n) (plist-get n :id)) :test #'equal)
      (car (plist-get state :notes))))

(defun lispm-ui-example-notes--render-sidebar (app state)
  "Render the clickable note list sidebar for APP and STATE."
  (let ((selected (plist-get state :selected)))
    (insert (lispm-ui-list-header '(("Notes" 184 t))) "\n\n ")
    (lispm-ui-insert-push-button "+ New Note"
                                 (lambda () (lispm-ui-example-notes-add))
                                 :default t)
    (insert "\n\n")
    (dolist (note (plist-get state :notes))
      (let* ((id (plist-get note :id))
             (title (plist-get note :title))
             (active (equal id selected)))
        (insert " ")
        (lispm-ui-insert-bevel-button
         title
         (lambda ()
           (lispm-kit-app-dispatch app (lambda (s) (plist-put s :selected id)))
           (unless (eq (plist-get (lispm-kit-app-current-route app) :route) 'index)
             (lispm-kit-app-navigate app 'index)))
         :active active)
        (insert "\n\n")))
    nil))

(defun lispm-ui-example-notes--render-index (app state _params)
  "Render the main note reader pane for APP and STATE."
  (let ((note (lispm-ui-example-notes--find state (plist-get state :selected))))
    (insert (lispm-ui-title-bar (if note (plist-get note :title) "Notes") 480 t) "\n\n")
    (if note
        (progn
          (insert "  " (lispm-ui-group-edge 456 (or (plist-get note :tag) "Note")) "\n\n")
          (dolist (line (split-string (lispm-ui-markdown (plist-get note :body) :width 52) "\n"))
            (insert "    " line "\n"))
          (insert "\n  " (lispm-ui-group-edge 456 nil t) "\n\n  ")
          (lispm-ui-insert-push-button
           "Inspect Metadata"
           (lambda ()
             (lispm-kit-app-navigate app 'detail (list :id (plist-get note :id))
                                     (plist-get note :title))))
          (insert "  ")
          (lispm-ui-insert-push-button
           "+ New Note"
           (lambda () (lispm-ui-example-notes-add))
           :default t)
          (insert "\n"))
      (insert (lispm-ui-empty-state "No notes yet"
                                    :description "Create your first note to get started."
                                    :action (lambda () (lispm-ui-example-notes-add))
                                    :action-label "+ New Note")
              "\n"))
    nil))

(defun lispm-ui-example-notes--render-detail (app state params)
  "Render the detail inspector card for APP, STATE, and PARAMS."
  (let ((note (lispm-ui-example-notes--find state (plist-get params :id))))
    (insert "\n")
    (if note
        (progn
          (lispm-ui-insert-card
           (lispm-ui-kv-render
            `((:label "Identifier" :value ,(plist-get note :id))
              (:label "Title"      :value ,(plist-get note :title))
              (:label "Tag"        :value ,(or (plist-get note :tag) "Note"))
              (:label "Length"     :value ,(format "%d chars" (length (plist-get note :body)))))
            :label-width 14 :width 56)
           :title (format "Inspecting: %s" (plist-get note :title))
           :header-right (lispm-ui-badge "Metadata" :tone 'accent)
           :width 460)
          (insert "\n\n  ")
          (lispm-ui-insert-button "← Back to Note"
                                  (lambda () (lispm-kit-app-back app))
                                  :variant 'secondary)
          (insert "\n"))
      (insert (lispm-ui-empty-state "Note not found") "\n"))
    nil))

(defun lispm-ui-example-notes--move (delta)
  "Move the selected note by DELTA (+1 or -1)."
  (when-let* ((app (lispm-kit-app-current)))
    (let* ((state (lispm-kit-app-state app))
           (notes (plist-get state :notes))
           (ids (mapcar (lambda (n) (plist-get n :id)) notes))
           (idx (or (cl-position (plist-get state :selected) ids :test #'equal) 0))
           (next (nth (mod (+ idx delta) (max 1 (length ids))) ids)))
      (when next
        (lispm-kit-app-dispatch app (lambda (s) (plist-put s :selected next)))))))

(defun lispm-ui-example-notes-next ()
  "Select the next note."
  (interactive)
  (lispm-ui-example-notes--move 1))

(defun lispm-ui-example-notes-prev ()
  "Select the previous note."
  (interactive)
  (lispm-ui-example-notes--move -1))

(defun lispm-ui-example-notes-add (&optional title body)
  "Add a new note with TITLE and BODY."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (let* ((count (1+ (length (plist-get (lispm-kit-app-state app) :notes))))
           (final-title (or title (format "Note %d" count)))
           (final-body (or body (format "Created inside standalone **lispm-ui** (#%d)." count)))
           (id (format "note-%d" count))
           (entry (list :id id :title final-title :tag "New" :body final-body)))
      (lispm-kit-app-dispatch
       app
       (lambda (s)
         (let ((updated (append (plist-get s :notes) (list entry))))
           (plist-put (plist-put s :notes updated) :selected id))))
      (lispm-kit-app-notify app (format "Added %s" final-title) :tone 'success :duration 2))))

(defun lispm-ui-example-notes-inspect ()
  "Navigate to the detail route of the currently selected note."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (let* ((state (lispm-kit-app-state app))
           (note (lispm-ui-example-notes--find state (plist-get state :selected))))
      (when note
        (lispm-kit-app-navigate app 'detail (list :id (plist-get note :id))
                                (plist-get note :title))))))

(defun lispm-ui-example-notes-back ()
  "Navigate back in history."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (lispm-kit-app-back app)))

(lispm-kit-define-app lispm-ui-example-notes-app
  :title "Notes"
  :version "0.1.0"
  :layout 'master-detail
  :initial-state `(:notes ,lispm-ui-example-notes--seed :selected "welcome")
  :default-route 'index
  :sidebar #'lispm-ui-example-notes--render-sidebar
  :routes `((index  :label "Notes"  :render ,#'lispm-ui-example-notes--render-index)
            (detail :label "Detail" :render ,#'lispm-ui-example-notes--render-detail))
  :commands
  (:menu "Notes"
   (lispm-ui-example-notes-add     :key "n"   :label "New Note"  :help "Create a note")
   (lispm-ui-example-notes-next    :key "j"   :label "Next Note" :help "Select next note")
   (lispm-ui-example-notes-prev    :key "k"   :label "Prev Note" :help "Select previous note")
   (lispm-ui-example-notes-inspect :key "RET" :label "Inspect"   :help "Open note detail")
   (lispm-ui-example-notes-back    :key "["   :label "Back"      :help "Previous route")))

;;;###autoload
(defun lispm-ui-example-notes (&optional look)
  "Launch the standalone LispM UI Notes example in LOOK (default `classic')."
  (interactive)
  (when (or look (null lispm-ui-current-palette))
    (lispm-ui-look-apply (or look 'classic)))
  (lispm-kit-app-launch 'lispm-ui-example-notes-app))

(provide 'lispm-ui-example-notes)
;;; notes-app.el ends here
