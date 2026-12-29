;;; lispm-ui-base.el --- Where LispM UI is, and what it draws on  -*- lexical-binding: t; -*-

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

;; What every part of LispM UI stands on: its directory, which holds its
;; catalogs and pictures; whether a frame is a text terminal, where
;; controls are drawn in text, cells for pixels; and lengths drawn in
;; pixels, counted in cells there.  It requires nothing, so that every
;; other part can require it.

;;; Code:

(defgroup lispm-ui nil
  "LispM's classic-style interface: its controls, forms and panels."
  :group 'convenience
  :prefix "lispm-ui-")

(define-error 'lispm-ui-error "LispM UI error")

(defun lispm-ui--resolve-directory (file)
  "Return the LispM UI root directory above FILE."
  (let* ((start (and file (file-name-directory file)))
         (dir start)
         (found nil))
    (dotimes (_ 4)
      (when (and (not found) dir)
        (if (or (file-exists-p (expand-file-name "lispm-ui.el" dir))
                (file-directory-p (expand-file-name "i18n" dir))
                (file-directory-p (expand-file-name "icons" dir)))
            (setq found dir)
          (let ((parent (file-name-directory (directory-file-name dir))))
            (setq dir (unless (equal parent dir) parent))))))
    (or found start)))

(defconst lispm-ui-directory
  (lispm-ui--resolve-directory (or load-file-name buffer-file-name))
  "LispM UI's directory, which holds its Lisp under src/, its catalogs,
i18n/, and its pictures, icons/.")

(defun lispm-ui-tty-p (&optional frame)
  "Return non-nil when FRAME, by default the selected one, draws in text.
Controls are then drawn in text, cells for pixels: on a text terminal,
or in an interactive graphical Emacs built without SVG support.  A batch
Emacs has no display to draw on and is not one: what it draws, as for
tests, is what a graphical display gets."
  (and (not noninteractive)
       (or (not (display-graphic-p frame))
           (and (fboundp 'image-type-available-p)
                (not (image-type-available-p 'svg))))))

(defun lispm-ui-px (pixels)
  "Return PIXELS, a length drawn in pixels, for the selected frame.
A text terminal counts a cell as a pixel, so there it is the cells as
many pixels of an 8-pixel-wide font would take: 4 to 11 pixels a cell,
a gap of fewer none."
  (if (lispm-ui-tty-p)
      (/ (+ pixels 4) 8)
    pixels))

(defvar lispm-ui-in-gui-action nil
  "Non-nil while a control, menu item or form button is running its action.")

(defmacro lispm-ui-without-gui-action (&rest body)
  "Run BODY without routing prompts through GUI dialog interception."
  (declare (indent 0) (debug t))
  `(let ((lispm-ui-in-gui-action nil)
         (lispm-ui--command-from-mouse nil))
     ,@body))

(defmacro lispm-ui-with-gui-action (active &rest body)
  "Run BODY with GUI action routing enabled when ACTIVE is non-nil.
When ACTIVE is nil, both `lispm-ui-in-gui-action' and the recorded mouse
command source are bound to nil; when ACTIVE is non-nil,
`lispm-ui-in-gui-action' is bound to t and the mouse command source is
preserved."
  (declare (indent 1) (debug (form body)))
  (let ((active-sym (make-symbol "active")))
    `(let* ((,active-sym ,active)
            (lispm-ui-in-gui-action (and ,active-sym t))
            (lispm-ui--command-from-mouse
             (and ,active-sym lispm-ui--command-from-mouse)))
       ,@body)))

(defvar lispm-ui-intercept-in-tests nil
  "Non-nil to let GUI interception hooks run even while ERT tests run.")

(defvar lispm-ui--command-from-mouse nil
  "Non-nil when `this-command' was started by a mouse event.")

(defun lispm-ui-command-from-mouse-p ()
  "Return non-nil when `this-command' was started by a mouse event."
  (and lispm-ui--command-from-mouse t))

(defun lispm-ui--record-command-source ()
  "Record whether `this-command' was started by the mouse or the keyboard."
  (setq lispm-ui--command-from-mouse
        (or (mouse-event-p last-command-event)
            (mouse-event-p last-input-event))))

(add-hook 'pre-command-hook #'lispm-ui--record-command-source)

(defun lispm-ui-gui-action-p ()
  "Return non-nil when the current operation comes from a GUI control or mouse.
Keyboard commands typed directly in a buffer return nil."
  (and (or (not noninteractive) lispm-ui-intercept-in-tests)
       (not executing-kbd-macro)
       (or lispm-ui-intercept-in-tests
           (not (bound-and-true-p ert--running-tests)))
       (or lispm-ui-in-gui-action
           lispm-ui--command-from-mouse
           (mouse-event-p last-input-event)
           (mouse-event-p last-command-event))))

(provide 'lispm-ui-base)
;;; lispm-ui-base.el ends here
