;;; lispm-ui-file-dialog.el --- Choosing a file, in LispM UI's own dialog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Where an application asks for a file, as a form asks for a
;; character's picture (`lispm-ui-choose-file'), LispM UI shows a dialog
;; of its own, as Mac OS 9's Navigation Services showed one: a movable modal window over the window asking,
;; titled with what is asked.  At its top, a pop-up menu of the folder
;; shown and the folders holding it, and buttons popping up the usual
;; places and the files chosen lately; under them the folder's folders
;; and the files that may be chosen, in a list sorted by name or by date,
;; a scroll bar beside it; beside the list, a preview of the picture
;; selected; at the bottom, Cancel, and the default button, which opens
;; the folder selected or chooses the file.
;;
;;   folder --items, sorted--> list --selected--> preview --Choose--> file
;;
;; It is drawn as one image in a child frame and reads events in a loop
;; of its own until a file is chosen or it is cancelled, as LispM UI's
;; alerts do (lispm-ui-modal.el): it waits for the answer as
;; `read-file-name' does, and never hands the choice to the system's own
;; panel, which an application shown on its own would hide.
;;
;; Keys, all on the HHKB: C-n and C-p, or the arrows, select; C-v and
;; M-v go a list's height down and up, M-< and M-> to the ends; Return
;; opens the folder selected or chooses the file, C-f opens a folder too;
;; C-b or Delete goes up to the folder holding this one, ~ home; / pops
;; up the usual places; typing a name's first letters selects it; Escape
;; or C-g cancels.  The mouse selects, opens with a double click, scrolls
;; with the wheel and the scroll bar, and sorts by the column whose
;; heading it presses.  Where no dialog can be drawn, as on a text
;; terminal, the file is read in the minibuffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-ui-base)
(require 'lispm-ui-i18n)
(require 'lispm-ui-scroll)
(require 'lispm-ui-icons)
(require 'lispm-ui-popup)
(require 'lispm-ui-menu)
(require 'lispm-ui-modal)
(require 'lispm-ui-ask)
(require 'lispm-ui-file-dialog-model)
(require 'lispm-ui-file-dialog-view)

;;;; Keys

(defun lispm-ui-file-dialog--clean-path (raw)
  "Return trimmed single-line path candidate from RAW, or nil."
  (when (and (stringp raw) (not (string-match-p "[\n\r\0]" raw)))
    (let* ((trimmed (string-trim raw))
           (unquoted (if (and (>= (length trimmed) 2)
                              (string-prefix-p "\"" trimmed)
                              (string-suffix-p "\"" trimmed))
                         (substring trimmed 1 -1)
                       trimmed)))
      (and (not (string-empty-p unquoted)) unquoted))))

(defun lispm-ui-file-dialog--path-like-p (text)
  "Return non-nil when TEXT syntactically resembles a file or folder path."
  (and (stringp text)
       (string-match-p "\\`[~.]\\|/" text)
       t))

(defun lispm-ui-file-dialog--go-to-path (dialog raw &optional require-new-p)
  "Navigate DIALOG to existing folder or file RAW; return non-nil when moved.
When REQUIRE-NEW-P is non-nil, return nil if DIALOG already shows that target."
  (when-let* ((clean (lispm-ui-file-dialog--clean-path raw)))
    (let* ((cur-dir (or (lispm-ui-file-dialog--dialog-directory dialog)
                        default-directory))
           (expanded (expand-file-name clean cur-dir))
           (target (cond
                    ((file-directory-p expanded)
                     (cons (file-name-as-directory expanded) nil))
                    ((file-exists-p expanded)
                     (cons (file-name-directory expanded)
                           (file-name-nondirectory expanded))))))
      (when (and target
                 (not (and require-new-p
                           (equal (car target) cur-dir)
                           (or (null (cdr target))
                               (equal (cdr target)
                                      (car (lispm-ui-file-dialog--item dialog)))))))
        (lispm-ui-file-dialog--go dialog (car target) (cdr target))
        (when (and (null (cdr target))
                   (lispm-ui-file-dialog--directory-only-p dialog))
          (lispm-ui-file-dialog--select dialog nil))
        t))))

(defun lispm-ui-file-dialog--paste-path (dialog &optional require-new-p)
  "Navigate DIALOG to a file or folder path on the clipboard if valid."
  (let ((clip (lispm-ui-file-dialog--clean-path (ignore-errors (current-kill 0 t)))))
    (and (lispm-ui-file-dialog--path-like-p clip)
         (lispm-ui-file-dialog--go-to-path dialog clip require-new-p))))

(defun lispm-ui-file-dialog--prompt-path (dialog &optional start-dir)
  "Read a path starting from START-DIR and navigate DIALOG to it."
  (let* ((base (file-name-as-directory
                (expand-file-name
                 (or start-dir
                     (lispm-ui-file-dialog--dialog-directory dialog)
                     default-directory))))
         (chosen (condition-case nil
                     (let ((use-dialog-box nil)
                           (lispm-ui--intercepting t))
                       (lispm-ui-without-gui-action
                         (lispm-ui-modal-with-text-input
                          (lambda ()
                            (read-file-name (lispm-ui-tr "Folder: ") base base nil nil)))))
                   (quit nil))))
    (and (stringp chosen)
         (or (lispm-ui-file-dialog--go-to-path dialog chosen)
             (let ((parent (file-name-directory (expand-file-name chosen base))))
               (and parent (file-directory-p parent)
                    (progn (lispm-ui-file-dialog--go dialog parent) t)))))))

(defun lispm-ui-file-dialog--key (dialog event)
  "Do what EVENT, a key, does in DIALOG.
Return the file chosen, `cancel', `ignore' when EVENT does nothing,
or nil while the dialog stays."
  (let ((rows lispm-ui-file-dialog-rows)
        (selected (or (lispm-ui-file-dialog--dialog-selected dialog) -1)))
    (pcase (lispm-ui-modal-role event)
      ('cancel 'cancel)
      ('confirm (lispm-ui-file-dialog--choose dialog))
      ('down (lispm-ui-file-dialog--select dialog (1+ selected)) nil)
      ('up (lispm-ui-file-dialog--select
            dialog
            (if (and (<= selected 0) (lispm-ui-file-dialog--directory-only-p dialog))
                nil
              (max 0 (1- selected))))
           nil)
      ('right (if (nth 2 (lispm-ui-file-dialog--item dialog))
                  (lispm-ui-file-dialog--open dialog)
                'ignore))
      ((or 'left 'back) (lispm-ui-file-dialog--up dialog) nil)
      (_
       (pcase event
         ((or ?\C-v 'next) (lispm-ui-file-dialog--select dialog (+ (max selected 0) rows)) nil)
         ('prior (lispm-ui-file-dialog--select dialog (max 0 (- selected rows))) nil)
         (?\M-v
          (unless (lispm-ui-file-dialog--paste-path dialog t)
            (lispm-ui-file-dialog--select dialog (max 0 (- selected rows))))
          nil)
         ((or ?\C-y ?\s-v 'yank)
          (if (lispm-ui-file-dialog--paste-path dialog) nil 'ignore))
         (?\C-l
          (if (lispm-ui-file-dialog--prompt-path dialog) nil 'ignore))
         (?/
          (if (lispm-ui-file-dialog--prompt-path dialog "/") nil 'ignore))
         ((or ?\M-< 'home) (lispm-ui-file-dialog--select dialog 0) nil)
         ((or ?\M-> 'end)
          (lispm-ui-file-dialog--select dialog (1- (length (lispm-ui-file-dialog--dialog-items dialog))))
          nil)
         (?~ (lispm-ui-file-dialog--go dialog "~/") nil)
         ((and (or ?\C-@ 'M-return 'C-return)
               (guard (lispm-ui-file-dialog--directory-only-p dialog)))
          (if (eq event ?\C-@)
              (progn (lispm-ui-file-dialog--select dialog nil) nil)
            (file-name-as-directory (lispm-ui-file-dialog--dialog-directory dialog))))
         ((pred characterp)
          (if (and (>= event ?\s) (< event 127) (not (eq event ?/)))
              (progn (lispm-ui-file-dialog--type dialog event) nil)
            'ignore))
         (_ 'ignore))))))

;;;; The mouse

(defun lispm-ui-file-dialog--at (event frame dialog)
  "Return what of DIALOG, shown in FRAME, mouse EVENT is over, see
`lispm-ui-file-dialog--hit'; nil when it is not over FRAME."
  (when-let* ((position (lispm-ui-modal-over event frame))
              (xy (posn-x-y position)))
    (lispm-ui-file-dialog--hit dialog (lispm-ui-file-dialog--layout) (car xy) (cdr xy))))

(defun lispm-ui-file-dialog--hold (frame dialog part)
  "Hold PART of DIALOG, shown in FRAME, pressed while the mouse stays down
over it; return non-nil when it rose over it."
  (lispm-ui-modal-hold
   (lambda (event) (equal (lispm-ui-file-dialog--at event frame dialog) part))
   (lambda (down)
     (setf (lispm-ui-file-dialog--dialog-pressed dialog) (and down part))
     (lispm-ui-file-dialog--show frame dialog))))

(defun lispm-ui-file-dialog--menu (frame dialog part items)
  "Pop up ITEMS under PART of DIALOG, shown in FRAME, held pressed while the
menu is open; return the item chosen, or nil."
  (pcase-let ((`(,x ,y ,_ ,h) (plist-get (lispm-ui-file-dialog--layout) part))
              (`(,fx . ,fy) (frame-position frame)))
    (setf (lispm-ui-file-dialog--dialog-pressed dialog) (intern (substring (symbol-name part) 1)))
    (lispm-ui-file-dialog--show frame dialog)
    (unwind-protect
        (let ((lispm-ui-menu-parent (or (and (framep frame) (frame-live-p frame) (frame-parent frame))
                                        (selected-frame))))
          (lispm-ui-menu-choose items (+ fx x) (+ fy y h)))
      (setf (lispm-ui-file-dialog--dialog-pressed dialog) nil))))

(defun lispm-ui-file-dialog--folder-icon ()
  "Return the image of a folder's small icon, for a menu item."
  (create-image (lispm-ui-icon-file "folder") nil nil :ascent 'center))

(defun lispm-ui-file-dialog--path-items (dialog)
  "Return the menu of the folders holding the one DIALOG shows, it first."
  (let ((folders nil)
        (directory (lispm-ui-file-dialog--dialog-directory dialog)))
    (while directory
      (push directory folders)
      (setq directory (lispm-ui-file-dialog--parent directory)))
    (mapcar (lambda (folder)
              (let ((name (file-name-nondirectory (directory-file-name folder))))
                (list :label (if (string-empty-p name) "/" name) :value folder
                      :icon (lispm-ui-file-dialog--folder-icon))))
            (nreverse folders))))

(defun lispm-ui-file-dialog--shortcut (frame dialog &optional keyboard)
  "Pop up the usual places under DIALOG's Shortcuts button, in FRAME, and go
to the one chosen.  KEYBOARD says the keyboard asked: nothing is held."
  (when-let* ((item (if keyboard
                        (pcase-let ((`(,x ,y ,_ ,h) (plist-get (lispm-ui-file-dialog--layout) :shortcuts))
                                    (`(,fx . ,fy) (frame-position frame))
                                    (lispm-ui-menu-parent (or (and (framep frame) (frame-live-p frame)
                                                                   (frame-parent frame))
                                                              (selected-frame))))
                          (lispm-ui-menu-choose (lispm-ui-file-dialog--place-items) (+ fx x) (+ fy y h)))
                      (lispm-ui-file-dialog--menu frame dialog :shortcuts
                                                  (lispm-ui-file-dialog--place-items)))))
    (let ((value (plist-get item :value)))
      (if (eq value 'prompt)
          (lispm-ui-file-dialog--prompt-path dialog)
        (lispm-ui-file-dialog--go dialog value)))))

(defun lispm-ui-file-dialog--place-items ()
  "Return the menu of the usual places and Go to Folder."
  (let ((places (mapcar (pcase-lambda (`(,name . ,folder))
                          (list :label name :value folder :icon (lispm-ui-file-dialog--folder-icon)))
                        (lispm-ui-file-dialog--places)))
        (go-item (list :label (lispm-ui-tr "Go to Folder…")
                       :key "/"
                       :value 'prompt
                       :icon (lispm-ui-file-dialog--folder-icon))))
    (if places
        (append places (list 'separator go-item))
      (list go-item))))

(defun lispm-ui-file-dialog--drag-thumb (frame dialog grab)
  "Drag DIALOG's scroll bar thumb, in FRAME, held GRAB pixels below its top,
the list following it, until the mouse rises."
  (pcase-let* ((`(,_ ,top ,_ ,height) (plist-get (lispm-ui-file-dialog--layout) :scroll))
               (bar (lispm-ui-scroll-layout height))
               (track (plist-get bar :track))
               (thumb (lispm-ui-file-dialog--thumb dialog height))
               (travel (max 1 (- (plist-get bar :track-length) (cdr thumb))))
               (room (- (length (lispm-ui-file-dialog--dialog-items dialog))
                        lispm-ui-file-dialog-rows))
               (origin (lispm-ui-file-dialog--dialog-top dialog)))
    (catch 'done
      (while t
        (let* ((event (lispm-ui-modal-read))
               (release (lispm-ui-modal-mouse-up-p event)))
          (when (or (lispm-ui-modal-cancel-p event) (eq event 'lispm-ui-touch-cancel))
            (throw 'done nil))
          ;; A single image glyph may deliver just the press and release.
          (when (or release (mouse-movement-p event))
            (unless release
              (setq event (lispm-ui-modal-coalesce-mouse-move event)))
            (when-let* ((pos (lispm-ui-modal-over event frame))
                        (y (cdr (posn-x-y pos))))
              (let* ((at (- y top grab))
                     ;; Several rows can map to one pixel.  Preserve the
                     ;; exact row when the thumb returns to its origin.
                     (row (if (= at (car thumb)) origin
                            (round (* room (- at track)) travel))))
                (when (and (lispm-ui-file-dialog--scroll-to dialog row) (not release))
                  (lispm-ui-file-dialog--show frame dialog))))
            (when release (throw 'done nil))))))))

(defun lispm-ui-file-dialog--click (frame dialog event)
  "Do what mouse EVENT, a press, does in DIALOG, shown in FRAME.
Return the file chosen, `cancel', or nil while the dialog stays."
  (let ((double (memq 'double (event-modifiers event))))
    (pcase (lispm-ui-file-dialog--at event frame dialog)
      ('cancel (if (lispm-ui-file-dialog--hold frame dialog 'cancel) 'cancel 'ignore))
      ('choose (if (and (or (lispm-ui-file-dialog--item dialog)
                            (lispm-ui-file-dialog--directory-only-p dialog))
                        (lispm-ui-file-dialog--hold frame dialog 'choose))
                   (lispm-ui-file-dialog--choose dialog)
                 'ignore))
      ('location
       (when-let* ((item (lispm-ui-file-dialog--menu frame dialog :location
                                                     (lispm-ui-file-dialog--path-items dialog))))
         (lispm-ui-file-dialog--go dialog (plist-get item :value)))
       nil)
      ('shortcuts (lispm-ui-file-dialog--shortcut frame dialog) nil)
      ('recent
       (when-let* ((files (lispm-ui-file-dialog--recent dialog))
                   (item (lispm-ui-file-dialog--menu
                          frame dialog :recent
                          (mapcar (lambda (file)
                                    (list :label (file-name-nondirectory file) :value file
                                          :icon (create-image (lispm-ui-icon-file
                                                               (lispm-ui-file-icon-name file))
                                                              nil nil :ascent 'center)))
                                  files))))
         ;; The file is shown selected, its preview beside it, to be chosen.
         (let ((file (plist-get item :value)))
           (lispm-ui-file-dialog--go dialog (file-name-directory file) (file-name-nondirectory file))))
       nil)
      (`(header . ,column)
       (if (eq column 'direction)
           (setf (lispm-ui-file-dialog--dialog-descending dialog)
                 (not (lispm-ui-file-dialog--dialog-descending dialog)))
         (setf (lispm-ui-file-dialog--dialog-sort dialog) column))
       (lispm-ui-file-dialog--sort dialog)
       nil)
      (`(row . ,index)
       (lispm-ui-file-dialog--select dialog index)
       (when double (lispm-ui-file-dialog--open dialog)))
      (`(scroll . ,part)
       (let ((top (lispm-ui-file-dialog--dialog-top dialog)))
         (pcase part
           ('up (lispm-ui-file-dialog--scroll-to dialog (1- top)))
           ('down (lispm-ui-file-dialog--scroll-to dialog (1+ top)))
           ('page-up (lispm-ui-file-dialog--scroll-to dialog (- top lispm-ui-file-dialog-rows)))
           ('page-down (lispm-ui-file-dialog--scroll-to dialog (+ top lispm-ui-file-dialog-rows)))
           ('thumb
            (pcase-let* ((`(,_ ,bar-top ,_ ,height) (plist-get (lispm-ui-file-dialog--layout) :scroll))
                         (y (cdr (posn-x-y (event-start event)))))
              (lispm-ui-file-dialog--drag-thumb
               frame dialog (- y bar-top (car (lispm-ui-file-dialog--thumb dialog height))))))))
       nil)
      (_
       (if-let* (((lispm-ui-file-dialog--directory-only-p dialog))
                 (pos (lispm-ui-modal-over event frame))
                 (xy (posn-x-y pos))
                 ((lispm-ui-modal-inside-p (plist-get (lispm-ui-file-dialog--layout) :rows)
                                           (car xy) (cdr xy))))
           (progn (lispm-ui-file-dialog--select dialog nil) nil)
         'ignore)))))

;;;; The dialog

(defun lispm-ui-file-dialog--wheel-delta (event)
  "Return row scroll delta for wheel EVENT, or nil when not a vertical wheel."
  (let ((basic (or (ignore-errors (event-basic-type event)) (car-safe event))))
    (cond ((memq basic '(wheel-down mouse-5 double-wheel-down triple-wheel-down)) 3)
          ((memq basic '(wheel-up mouse-4 double-wheel-up triple-wheel-up)) -3))))

(defun lispm-ui-file-dialog--touch-double-tap (frame dialog event)
  "Open a file or folder row when both taps of touch EVENT hit the same row."
  (pcase-let* ((`(,_ ,first-posn ,second-posn) event)
               (layout (lispm-ui-file-dialog--layout))
               (p1 (lispm-ui-modal-over (list 'mouse-1 first-posn) frame))
               (p2 (lispm-ui-modal-over (list 'mouse-1 second-posn) frame))
               (xy1 (and p1 (posn-x-y p1)))
               (xy2 (and p2 (posn-x-y p2)))
               (hit1 (and xy1 (lispm-ui-file-dialog--hit dialog layout (car xy1) (cdr xy1))))
               (hit2 (and xy2 (lispm-ui-file-dialog--hit dialog layout (car xy2) (cdr xy2)))))
    (if (and (eq (car-safe hit1) 'row)
             (equal hit1 hit2))
        (progn
          (lispm-ui-file-dialog--select dialog (cdr hit2))
          (lispm-ui-file-dialog--open dialog))
      'ignore)))

(defun lispm-ui-file-dialog--loop (frame dialog)
  "Read events for DIALOG, shown in FRAME, until a file is chosen or it is
cancelled; return the file, or nil."
  (lispm-ui-modal-with-raw-input
   (lambda ()
     (track-mouse
       (catch 'done
         (while t
           (let* ((event (lispm-ui-modal-read))
                  (wheel (lispm-ui-file-dialog--wheel-delta event))
                  (result
                   (cond
                    ((lispm-ui-modal-mouse-down-p event)
                     (unless (lispm-ui-modal-over event frame)
                       (lispm-ui-modal-raise frame))
                     (lispm-ui-file-dialog--click frame dialog event))
                    ((eq (car-safe event) 'lispm-ui-touch-double-tap)
                     (lispm-ui-file-dialog--touch-double-tap frame dialog event))
                    (wheel
                     (if (not (lispm-ui-modal-over event frame))
                         'ignore
                       (let ((old (lispm-ui-file-dialog--dialog-top dialog))
                             (delta (lispm-ui-modal-coalesce-wheel
                                     wheel #'lispm-ui-file-dialog--wheel-delta
                                     (lambda (ev) (lispm-ui-modal-over ev frame)))))
                         (lispm-ui-file-dialog--scroll-to dialog (+ old delta))
                         (if (= old (lispm-ui-file-dialog--dialog-top dialog))
                             'ignore
                           nil))))
                    ((eq (car-safe event) 'switch-frame)
                     (lispm-ui-modal-raise frame)
                     'ignore)
                    ((or (mouse-event-p event) (mouse-movement-p event)) 'ignore)
                    ((and (lispm-ui-modal-confirm-p event)
                          (or (lispm-ui-file-dialog--item dialog)
                              (lispm-ui-file-dialog--directory-only-p dialog)))
                     ;; Return presses the default button, which blinks.
                     (lispm-ui-modal-flash 'button
                                           (lambda ()
                                             (setf (lispm-ui-file-dialog--dialog-pressed dialog) 'choose)
                                             (lispm-ui-file-dialog--show frame dialog)))
                     (setf (lispm-ui-file-dialog--dialog-pressed dialog) nil)
                     (lispm-ui-file-dialog--key dialog event))
                    (t (lispm-ui-file-dialog--key dialog event)))))
             (pcase result
               ('cancel (throw 'done nil))
               ((pred stringp) (throw 'done result))
               ('ignore nil)
               (_
                (lispm-ui-modal-raise frame)
                (lispm-ui-file-dialog--show frame dialog))))))))))

(cl-defun lispm-ui-file-dialog (&key title file directory predicate preview)
  "Show LispM UI's dialog choosing a file; return the file chosen, or nil.
TITLE titles it, by default \"Choose a File\".  It opens on FILE's
folder, FILE selected, else on DIRECTORY, by default `default-directory'.
It lists the folders, and the files PREDICATE, a function of a file's
name, takes, by default all; PREVIEW shows the picture selected beside
the list.  It sits over the upper middle of the selected frame, as Mac
OS 9's dialogs sat on the screen.  Where no dialog can be drawn, on a
text terminal or without a palette, the file is read in the minibuffer.
This is the default `lispm-ui-choose-file-function'."
  (let ((title (or title (lispm-ui-tr "Choose a File")))
        (directory (or (and file (file-name-directory file)) directory default-directory)))
    (if (not (lispm-ui-popup-graphic-p))
        (lispm-ui--choose-file-in-minibuffer title file directory predicate)
      (let* ((dialog (lispm-ui-file-dialog--make-dialog :title title :predicate predicate :preview preview))
             (parent (let ((f (or lispm-ui-menu-parent (selected-frame))))
                       (while (and (framep f) (frame-live-p f) (frame-parent f))
                         (setq f (frame-parent f)))
                       f))
             (frame (progn (lispm-ui-file-dialog--go dialog directory (and file (file-name-nondirectory file)))
                           (lispm-ui-popup-make-frame parent)))
             (layout (lispm-ui-file-dialog--layout)))
        (unwind-protect
            (progn
              (lispm-ui-file-dialog--show frame dialog)
              (lispm-ui-popup-set-size frame (plist-get layout :width) (plist-get layout :height))
              (lispm-ui-popup-show frame
                                   (/ (- (frame-pixel-width parent) (plist-get layout :width)) 2)
                                   (max 0 (/ (- (frame-pixel-height parent) (plist-get layout :height)) 3))
                                   'alert)
              (when-let* ((chosen (lispm-ui-file-dialog--loop frame dialog)))
                (lispm-ui-file-dialog--remember chosen)
                chosen))
          (lispm-ui-popup-dispose frame))))))

(provide 'lispm-ui-file-dialog)
;;; lispm-ui-file-dialog.el ends here
