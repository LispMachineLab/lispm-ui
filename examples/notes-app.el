;;; notes-app.el --- Master-detail Notes app using only lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Standalone master-detail multi-route application depending ONLY on `lispm-ui'.
;; Demonstrates `lispm-kit-define-app' with `:layout 'master-detail',
;; `:sidebar', `:routes', navigation history (`lispm-kit-app-navigate',
;; `lispm-kit-app-back', `lispm-kit-app-forward'), reactive store dispatch,
;; and toast notifications.
;;
;; Run directly from the `lispm-ui' repository root:
;;
;;   emacs -Q -L . -l examples/notes-app.el -f lispm-ui-example-notes

;;; Code:

(require 'cl-lib)
(require 'lispm-ui)

(defconst lispm-ui-example-notes--seed
  '((:id "welcome" :title "Welcome to LispM UI"
     :body "This app depends ONLY on lispm-ui (pure Emacs Lisp, Emacs 30.1+).")
    (:id "shortcuts" :title "Keyboard Navigation"
     :body "Press n to add a note, j/k to switch notes, [ and ] for history, q to quit."))
  "Initial seed notes for the standalone Notes example.")

(defun lispm-ui-example-notes--find (state id)
  "Return note plist with ID from STATE, or the first note."
  (or (cl-find id (plist-get state :notes)
               :key (lambda (n) (plist-get n :id)) :test #'equal)
      (car (plist-get state :notes))))

(defun lispm-ui-example-notes--render-sidebar (_app state)
  "Render the note list sidebar for STATE."
  (let ((selected (plist-get state :selected)))
    (concat
     "Notes\n"
     "-----\n"
     (mapconcat
      (lambda (note)
        (let ((id (plist-get note :id))
              (title (plist-get note :title)))
          (format "%s %s" (if (equal id selected) ">" " ") title)))
      (plist-get state :notes)
      "\n")
     "\n")))

(defun lispm-ui-example-notes--render-index (_app state _params)
  "Render the index route for STATE."
  (let ((note (lispm-ui-example-notes--find state (plist-get state :selected))))
    (if note
        (format "%s\n%s\n\n%s\n\nKeys: n new note  j/k next/prev  RET inspect  q quit\n"
                (plist-get note :title)
                (make-string (length (plist-get note :title)) ?=)
                (plist-get note :body))
      "No notes yet. Press n to create one.\n")))

(defun lispm-ui-example-notes--render-detail (_app state params)
  "Render the detail route for PARAMS from STATE."
  (let ((note (lispm-ui-example-notes--find state (plist-get params :id))))
    (if note
        (format "Inspecting: %s (%s)\n\n%s\n\nPress [ to go back.\n"
                (plist-get note :title)
                (plist-get note :id)
                (plist-get note :body))
      "Note not found.\n")))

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
           (final-body (or body (format "Created inside standalone lispm-ui (#%d)." count)))
           (id (format "note-%d" count))
           (entry (list :id id :title final-title :body final-body)))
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
(defun lispm-ui-example-notes ()
  "Launch the standalone LispM UI Notes example."
  (interactive)
  (lispm-kit-app-launch 'lispm-ui-example-notes-app))

(provide 'lispm-ui-example-notes)
;;; notes-app.el ends here
