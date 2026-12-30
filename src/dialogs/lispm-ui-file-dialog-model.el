;;; lispm-ui-file-dialog-model.el --- File dialog state and navigation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Manage the listed folder, selection, sorting and recently chosen files.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-frp)
(require 'lispm-ui-i18n)
(require 'lispm-ui-modal)

(defconst lispm-ui-file-dialog-width 450
  "Width in pixels of the dialog choosing a file, its outline included.")

(defconst lispm-ui-file-dialog-rows 7
  "How many rows of the dialog's list show at once.")

(defconst lispm-ui-file-dialog-row-height 20
  "Height in pixels of a row of the dialog's list, the white line under it
included, as Mac OS 9's lists drew them.")

(defconst lispm-ui-file-dialog-preview-limit (* 16 1024 1024)
  "Size in bytes of the largest picture the dialog previews.")

(defvar lispm-ui-choose-recent nil
  "The files chosen in the dialog choosing a file, the last first.
`savehist-mode' keeps them from one session to the next.")

(defconst lispm-ui-choose-recent-count 10
  "How many files the dialog's Recent menu keeps.")

(with-eval-after-load 'savehist
  (defvar savehist-additional-variables)
  (add-to-list 'savehist-additional-variables 'lispm-ui-choose-recent))

(cl-defstruct (lispm-ui-file-dialog--dialog
               (:constructor lispm-ui-file-dialog--make-dialog)
               (:copier nil))
  "A dialog choosing a file, as it stands.
ITEMS are the folder's, each (NAME FILE FOLDER TIME), in the order
shown; SELECTED is the index of the one selected, TOP of the first
row shown; SORT is `name' or `date', DESCENDING turns its order over;
PRESSED names the control held down; TYPED and TYPED-AT are the
letters typed to select a name and when the last was; PICTURES keeps
the pictures previewed."
  title predicate preview directory items selected (top 0) (sort 'name) descending
  pressed (typed "") (typed-at 0) (pictures (make-hash-table :test #'equal)))

;;;; The folder's items

(defun lispm-ui-file-dialog--read (directory predicate)
  "Return the items of DIRECTORY the dialog lists, as (NAME FILE FOLDER TIME):
its folders and the files PREDICATE, a function of a file's name, takes,
or all of them for nil; those whose names start with a dot are hidden,
as Finder hid them."
  (let ((items nil))
    (dolist (entry (ignore-errors (directory-files-and-attributes directory nil "\\`[^.]" t)))
      (let* ((file (expand-file-name (concat "./" (car entry)) directory))
             (folder (file-directory-p file)))
        (when (or folder (null predicate) (funcall predicate file))
          (push (list (car entry) file folder (file-attribute-modification-time (cdr entry)))
                items))))
    items))

(defun lispm-ui-file-dialog--item (dialog)
  "Return DIALOG's item selected, or nil."
  (when-let* ((index (lispm-ui-file-dialog--dialog-selected dialog)))
    (nth index (lispm-ui-file-dialog--dialog-items dialog))))

(defun lispm-ui-file-dialog--select (dialog index)
  "Select DIALOG's item INDEX, kept among its items, or none for nil,
scrolled into view."
  (let ((count (length (lispm-ui-file-dialog--dialog-items dialog))))
    (setf (lispm-ui-file-dialog--dialog-selected dialog)
          (and index (> count 0) (max 0 (min index (1- count)))))
    (when-let* ((selected (lispm-ui-file-dialog--dialog-selected dialog)))
      (let ((top (lispm-ui-file-dialog--dialog-top dialog)))
        (cond ((< selected top) (setq top selected))
              ((>= selected (+ top lispm-ui-file-dialog-rows))
               (setq top (- selected lispm-ui-file-dialog-rows -1))))
        (lispm-ui-file-dialog--scroll-to dialog top)))))

(defun lispm-ui-file-dialog--scroll-to (dialog top)
  "Show DIALOG's list from row TOP, kept within its items."
  (let ((next (max 0 (min top (- (length (lispm-ui-file-dialog--dialog-items dialog))
                                 lispm-ui-file-dialog-rows)))))
    (unless (eql next (lispm-ui-file-dialog--dialog-top dialog))
      (lispm-ui-modal-reset-double-tap)
      (setf (lispm-ui-file-dialog--dialog-top dialog) next))))

(defun lispm-ui-file-dialog--sort (dialog)
  "Sort DIALOG's items as it says, the item selected staying selected:
by name, A first whatever its case, the numbers in names counted, or
by date, the latest first; DESCENDING the other way."
  (lispm-ui-modal-reset-double-tap)
  (let* ((selected (lispm-ui-file-dialog--item dialog))
         (items (sort (copy-sequence (lispm-ui-file-dialog--dialog-items dialog))
                      (if (eq (lispm-ui-file-dialog--dialog-sort dialog) 'date)
                          (lambda (a b) (time-less-p (nth 3 b) (nth 3 a)))
                        (lambda (a b) (string-version-lessp (downcase (car a)) (downcase (car b))))))))
    (setf (lispm-ui-file-dialog--dialog-items dialog)
          (if (lispm-ui-file-dialog--dialog-descending dialog) (nreverse items) items))
    (lispm-ui-file-dialog--select dialog (and selected (seq-position (lispm-ui-file-dialog--dialog-items dialog)
                                                                     selected #'eq)))))

(defun lispm-ui-file-dialog--go (dialog directory &optional name)
  "Show DIRECTORY in DIALOG, the item NAME selected, else the first."
  (let ((directory (file-name-as-directory (expand-file-name directory))))
    (setf (lispm-ui-file-dialog--dialog-directory dialog) directory
          (lispm-ui-file-dialog--dialog-items dialog)
          (lispm-ui-file-dialog--read directory (lispm-ui-file-dialog--dialog-predicate dialog))
          (lispm-ui-file-dialog--dialog-selected dialog) nil
          (lispm-ui-file-dialog--dialog-top dialog) 0)
    (lispm-ui-file-dialog--sort dialog)
    (lispm-ui-file-dialog--select
     dialog (or (and name (seq-position (lispm-ui-file-dialog--dialog-items dialog) name
                                        (lambda (item n) (equal (car item) n))))
                0))))

(defun lispm-ui-file-dialog--parent (directory)
  "Return the folder holding DIRECTORY, or nil at the top."
  (let ((parent (file-name-directory (directory-file-name directory))))
    (unless (or (null parent) (equal parent directory)) parent)))

(defun lispm-ui-file-dialog--up (dialog)
  "Go up to the folder holding the one DIALOG shows, this one selected."
  (let ((directory (lispm-ui-file-dialog--dialog-directory dialog)))
    (when-let* ((parent (lispm-ui-file-dialog--parent directory)))
      (lispm-ui-file-dialog--go dialog parent (file-name-nondirectory (directory-file-name directory))))))

(defun lispm-ui-file-dialog--open (dialog)
  "Open DIALOG's item selected: go into a folder; return a file, chosen."
  (when-let* ((item (lispm-ui-file-dialog--item dialog)))
    (if (nth 2 item)
        (progn (lispm-ui-file-dialog--go dialog (nth 1 item)) nil)
      (nth 1 item))))

(defun lispm-ui-file-dialog--directory-only-p (dialog)
  "Return non-nil when DIALOG chooses a folder rather than a file."
  (eq (lispm-ui-file-dialog--dialog-predicate dialog) #'file-directory-p))

(defun lispm-ui-file-dialog--choose (dialog)
  "Choose DIALOG's item selected, or its folder when choosing a folder."
  (if (lispm-ui-file-dialog--directory-only-p dialog)
      (if-let* ((item (lispm-ui-file-dialog--item dialog)))
          (file-name-as-directory (nth 1 item))
        (lispm-ui-file-dialog--dialog-directory dialog))
    (lispm-ui-file-dialog--open dialog)))

(defun lispm-ui-file-dialog--type (dialog char)
  "Select DIALOG's first item whose name starts with the letters typed, CHAR
the last: letters typed within a second of each other make one name."
  (pcase-let ((`(,typed . ,now)
               (lispm-ui-frp-type-select-step
                (cons (lispm-ui-file-dialog--dialog-typed dialog)
                      (lispm-ui-file-dialog--dialog-typed-at dialog))
                (downcase char) 1.0)))
    (setf (lispm-ui-file-dialog--dialog-typed dialog) typed
          (lispm-ui-file-dialog--dialog-typed-at dialog) now)
    (when-let* ((index (seq-position (lispm-ui-file-dialog--dialog-items dialog) typed
                                     (lambda (item typed) (string-prefix-p typed (downcase (car item)))))))
      (lispm-ui-file-dialog--select dialog index))))

(defun lispm-ui-file-dialog--places ()
  "Return the usual places, which the Shortcuts button pops up: (NAME . FOLDER)
for each that is there."
  (let ((home (file-name-as-directory
               (or (and (eq system-type 'windows-nt) (getenv "USERPROFILE"))
                   "~"))))
    (seq-filter (lambda (place) (file-directory-p (cdr place)))
                (list (cons (lispm-ui-tr "Desktop") (concat home "Desktop/"))
                      (cons (lispm-ui-tr "Home") home)
                      (cons (lispm-ui-tr "Documents") (concat home "Documents/"))
                      (cons (lispm-ui-tr "Downloads") (concat home "Downloads/"))
                      (cons (lispm-ui-tr "Pictures") (concat home "Pictures/"))))))

(defun lispm-ui-file-dialog--recent (dialog)
  "Return the files chosen lately that DIALOG may choose, the last first."
  (let ((predicate (lispm-ui-file-dialog--dialog-predicate dialog)))
    (seq-filter (lambda (file) (and (file-regular-p file) (or (null predicate) (funcall predicate file))))
                lispm-ui-choose-recent)))

(defun lispm-ui-file-dialog--remember (file)
  "Put FILE first among the files chosen lately."
  (setq lispm-ui-choose-recent
        (seq-take (cons file (delete file lispm-ui-choose-recent)) lispm-ui-choose-recent-count)))

(defalias 'lispm-ui-choose-remember #'lispm-ui-file-dialog--remember)

(defun lispm-ui-file-dialog--date (time)
  "Return TIME as the list's Date Modified column shows it."
  (let ((days (- (time-to-days nil) (time-to-days time))))
    (cond ((= days 0) (lispm-ui-tr "Today"))
          ((= days 1) (lispm-ui-tr "Yesterday"))
          (t (lispm-ui-format-time "%-m/%-d/%y" time)))))

(provide 'lispm-ui-file-dialog-model)
;;; lispm-ui-file-dialog-model.el ends here
