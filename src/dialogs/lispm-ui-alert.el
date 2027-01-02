;;; lispm-ui-alert.el --- Alerts, drawn as Mac OS 9 drew them  -*- lexical-binding: t; -*-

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

;; An alert is a panel popped up over the frame's upper middle, as Mac OS
;; 9's were: the caution, stop or note icon, the message, and push
;; buttons at the bottom right, the default one ringed.  It is modal:
;; Return presses the default button, Escape, C-g and Command-period
;; cancel, Tab and Shift-Tab take the keyboard from button to button and
;; Space presses the one it is on; a button held with the mouse is
;; pressed where it is let go.
;;
;; `lispm-ui-alert-default' shows one, as `lispm-ui-alert' asks it to;
;; on a text terminal it is text, see `lispm-ui-alert--text', and where
;; no popup can be shown it is asked in the minibuffer.  A look draws
;; alerts its own way with methods of `lispm-ui-draw-alert' and
;; `lispm-ui-alert-layout'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-base)
(require 'lispm-ui-palette)
(require 'lispm-ui-text)
(require 'lispm-ui-draw)
(require 'lispm-ui-look)
(require 'lispm-ui-window)
(require 'lispm-ui-raster)
(require 'lispm-ui-icons)
(require 'lispm-ui-controls)
(require 'lispm-ui-modal)
(require 'lispm-ui-ask)
(require 'lispm-ui-popup)
(require 'lispm-ui-alert-plan)

(defconst lispm-ui-alert-button-gap 10
  "Pixels between neighbouring buttons of an alert, ring to outline.")

(defun lispm-ui-alert--wrap-lines (text fits)
  "Wrap TEXT at word boundaries, splitting oversized words until FITS.
Keep an indivisible glyph intact so the plan can report its overflow."
  (cl-mapcan
   (lambda (line)
     (if (funcall fits line)
         (list line)
       (let (part lines)
         (dolist (glyph (string-glyph-split line))
           (let ((longer (concat part glyph)))
             (if (or (null part) (funcall fits longer))
                 (setq part longer)
               (push part lines)
               (setq part glyph))))
         (nreverse (cons part lines)))))
   (lispm-ui-text-wrap text fits)))

(defun lispm-ui-alert-wrap (text width &optional face)
  "Wrap TEXT at WIDTH pixels in FACE.
Prefer word breaks, then glyph boundaries for a word wider than WIDTH."
  (lispm-ui-alert--wrap-lines
   text (lambda (line) (<= (lispm-ui-text-width line face) width))))

(defalias 'lispm-ui-alert--wrap #'lispm-ui-alert-wrap)

(cl-defgeneric lispm-ui-alert-layout (message detail buttons)
  "Return where an alert of MESSAGE, DETAIL and BUTTONS draws its parts.
The value is a plist: :height of the alert inside its outline, and its
:width where it is not `lispm-ui-alert-width',
:message and :detail as lists of lines, and :buttons as (LABEL VALUE
ROLE X Y WIDTH).  Laid out as Mac OS 9 laid out its alerts: the caution,
stop or note icon at the top left, the message to its right in the
system font, the detail under it; the default button at the bottom
right, Cancel to its left, and a button such as Don't Save, which comes
before Cancel, standing apart at the left, under the message.  Where
the buttons' words are too long for Mac OS 9's width, as in a longer
language, the alert is just wide enough for those standing apart to
stay clear of the others."
  (let* ((layout (lispm-ui-alert--layout-at lispm-ui-alert-width message detail buttons))
         (overlap (plist-get layout :overlap)))
    (if (<= overlap 0)
        layout
      (append (list :width (+ lispm-ui-alert-width overlap))
              (lispm-ui-alert--layout-at (+ lispm-ui-alert-width overlap)
                                         message detail buttons)))))

(defun lispm-ui-alert--layout-at (w message detail buttons)
  "Return the layout of an alert W pixels wide, as
`lispm-ui-alert-layout' does, with :overlap, the pixels its
buttons standing apart come too close to the others, if any."
  (let* ((geometry (lispm-ui-alert-geometry w nil))
         (text-width (plist-get geometry :text-width))
         (lines (lispm-ui-alert--wrap message text-width 'lispm-ui-title))
         (details (and detail (lispm-ui-alert--wrap detail text-width 'lispm-ui-list)))
         (top (+ (lispm-ui-alert--body-bottom geometry lines details) 29))
         (cancel (seq-position buttons 'cancel (lambda (button role) (eq (nth 2 button) role))))
         (apart (lambda (index) (and cancel (< index cancel) (null (nth 2 (nth index buttons))))))
         (placed nil)
         (right-start w)
         (apart-end 0))
    ;; The buttons at the right, from the right: the default's ring three
    ;; pixels about it and twelve from the edge.
    (let ((right (- w 13)) (previous nil))
      (dolist (index (number-sequence (1- (length buttons)) 0 -1))
        (unless (funcall apart index)
          (pcase-let* ((`(,label ,value ,role) (nth index buttons))
                       (width (lispm-ui-push-button-width label))
                       (ring (if (eq role 'default) 3 0)))
            (when previous
              (setq right (- right lispm-ui-alert-button-gap 1)))
            (push (list label value role (- right ring width -1) top width) placed)
            (setq right-start (min right-start (- right ring width -1 ring)))
            (setq right (- right ring width -1 ring) previous t)))))
    ;; Those standing apart, from the message's left.
    (let ((left (- lispm-ui-alert-text-x 4)))
      (seq-do-indexed
       (lambda (button index)
         (when (funcall apart index)
           (pcase-let* ((`(,label ,value ,role) button)
                        (width (lispm-ui-push-button-width label)))
             (push (list label value role left top width) placed)
             (setq apart-end (+ left width)
                   left (+ left width lispm-ui-alert-button-gap)))))
       buttons))
    (list :height (+ top lispm-ui-button-height 15)
          ;; Those apart keep twice the gap between buttons from Cancel;
          ;; even without any, the right-hand buttons must not pass x=16.
          :overlap (if (> apart-end 0)
                       (- (+ apart-end (* 2 lispm-ui-alert-button-gap)) right-start)
                     (max 0 (- 16 right-start)))
          :message lines :detail details
          :buttons (seq-sort-by (lambda (button) (seq-position buttons (nth 1 button)
                                                               (lambda (b value) (equal (nth 1 b) value))))
                                #'< placed))))

(defun lispm-ui-alert--caption-geometry (width border)
  "Place the text and icon below a caption in WIDTH with BORDER pixels."
  (let ((y (+ border lispm-ui-title-bar-height 16)))
    (list :text-x lispm-ui-look-alert-text-x :text-y y
          :text-width (- width lispm-ui-look-alert-text-x 20)
          :icon-x (+ border 16) :icon-y y :icon-width 32 :icon-height 32)))

(defun lispm-ui-alert--centered-layout (message detail buttons border gap bottom)
  "Lay out MESSAGE, DETAIL and centered BUTTONS in a captioned alert.
BORDER surrounds the panel, GAP separates buttons, and BOTTOM is the
space between the last row and the border."
  (lispm-ui-alert-check-roles buttons)
  (let* ((ordered (lispm-ui-look-button-order buttons))
         (widths (mapcar (lambda (button) (lispm-ui-look-push-button-width (car button))) ordered))
         (total (+ (apply #'+ widths) (* gap (max 0 (1- (length ordered))))))
         (w (max lispm-ui-look-alert-width (+ total (* 2 (+ border 8)))))
         (geometry (lispm-ui-alert-geometry w nil))
         (text-width (plist-get geometry :text-width))
         (lines (lispm-ui-alert--wrap message text-width 'lispm-ui-title))
         (details (and detail (lispm-ui-alert--wrap detail text-width 'lispm-ui-list)))
         (top (+ (lispm-ui-alert--body-bottom geometry lines details) 16))
         (x (/ (- w total) 2))
         (placed nil))
    (cl-mapc (lambda (button width)
               (pcase-let ((`(,label ,value ,role) button))
                 (push (list label value role x top width) placed)
                 (setq x (+ x width gap))))
             ordered widths)
    (list :width w :height (+ top lispm-ui-button-height bottom border)
          :message lines :detail details
          :buttons (seq-sort-by (lambda (button)
                                  (seq-position buttons (nth 1 button)
                                                (lambda (b value) (equal (nth 1 b) value))))
                                #'< placed))))

(defun lispm-ui-svg-alert-contents (svg layout x y palette pressed focused &optional detail-color)
  "Draw on SVG what LAYOUT places, see `lispm-ui-alert-layout':
the message from X, Y in the system font, the detail six pixels under it
in the list's, in DETAIL-COLOR, by default PALETTE's text colour, and the
buttons.  PRESSED and FOCUSED are values of buttons, held down or
holding the keyboard."
  (dolist (line (plist-get layout :message))
    (lispm-ui-svg-content svg line x y lispm-ui-alert-line-height
                          (plist-get palette :text) 'lispm-ui-title)
    (cl-incf y lispm-ui-alert-line-height))
  (when (plist-get layout :detail)
    (cl-incf y lispm-ui-alert-detail-gap)
    (dolist (line (plist-get layout :detail))
      (lispm-ui-svg-content svg line x y lispm-ui-alert-line-height
                            (or detail-color (plist-get palette :text)) 'lispm-ui-list)
      (cl-incf y lispm-ui-alert-line-height)))
  (pcase-dolist (`(,label ,value ,role ,x ,top ,width) (plist-get layout :buttons))
    (lispm-ui-svg-push-button svg x top palette label width
                              :state (and pressed (equal pressed value) 'pressed)
                              :default (eq role 'default)
                              :focused (and focused (equal focused value)))))

(defvar *lispm-ui-alert--drawing* nil
  "A pair of alert inputs and the checked plan for one paint call.")

(defun lispm-ui-alert--input-text (text)
  "Snapshot TEXT along with the metrics of any named faces it uses."
  (when text
    (let (metrics)
      (dolist (interval (object-intervals text))
        (when-let* ((faces (plist-get (nth 2 interval) 'face)))
          (dolist (face (lispm-ui--face-list faces))
            (when-let* ((name (if (symbolp face) face (plist-get face :inherit)))
                        (font (lispm-ui-text-face-metrics name)))
              (push font metrics)))))
      (cons (lispm-ui-alert--copy-text text) metrics))))

(defun lispm-ui-alert--inputs (message detail buttons tty)
  "Snapshot MESSAGE, DETAIL, BUTTONS and font metrics, in cells if TTY.
Keep opaque button values by identity, separate from mutable labels."
  (cons
   (list (lispm-ui-alert--input-text message) (lispm-ui-alert--input-text detail)
         (mapcar (pcase-lambda (`(,label ,_ . ,attrs))
                   (cons (lispm-ui-alert--input-text label) (copy-sequence attrs)))
                 buttons)
         tty lispm-ui-look lispm-ui-palette-generation
         (if tty (copy-tree lispm-ui-text-cell)
           (list (frame-terminal) (frame-parameter nil 'font)
                 (bound-and-true-p text-scale-mode-amount)
                 (mapcar #'lispm-ui-text-face-metrics '(lispm-ui-title lispm-ui-list)))))
   (mapcar #'cadr buttons)))

(defun lispm-ui-alert--same-inputs-p (before after)
  "Return non-nil if BEFORE and AFTER allow reusing the same checked plan."
  (and (equal-including-properties (car before) (car after))
       (cl-every #'eq (cdr before) (cdr after))))

(defun lispm-ui-alert--drawing-layout (message detail buttons &optional tty)
  "Return the checked layout for MESSAGE, DETAIL and BUTTONS, in cells if TTY.
An independent drawing call must validate its own layout, even if another
alert is being drawn by the same look."
  (lispm-ui-alert-plan-layout
   (if (and *lispm-ui-alert--drawing*
            (lispm-ui-alert--same-inputs-p
             (car *lispm-ui-alert--drawing*) (lispm-ui-alert--inputs message detail buttons tty)))
       (cdr *lispm-ui-alert--drawing*)
     (lispm-ui-alert-plan (lispm-ui-alert--layout message detail buttons tty) tty))))

(cl-defgeneric lispm-ui-draw-alert (palette icon message detail buttons pressed focused)
  "Return an SVG of an alert of ICON, MESSAGE, DETAIL and BUTTONS, in PALETTE.
It is drawn as Mac OS 9 drew its alerts, inside the outline the alert's
frame draws: a light red ring lit along the top and left and darker along
the bottom and right, then a white line and a grey one, round a grey
body; the parts placed by `lispm-ui-alert-layout'.  PRESSED is the VALUE
of the button held down, FOCUSED that of the one the keyboard is on."
  (let* ((layout (lispm-ui-alert--drawing-layout message detail buttons))
         (w (or (plist-get layout :width) lispm-ui-alert-width))
         (h (plist-get layout :height))
         (svg (svg-create w h))
         (grey (lambda (level) (lispm-ui-grey palette level))))
    (lispm-ui-svg-fill svg 0 0 w h (plist-get palette :alert-dark))
    (lispm-ui-svg-fill svg 0 0 (1- w) (1- h) (plist-get palette :alert))
    (lispm-ui-svg-fill svg 1 1 (- w 2) (- h 2) (funcall grey #x99))
    (lispm-ui-svg-fill svg 1 1 (- w 3) (- h 3) (funcall grey #xFF))
    (lispm-ui-svg-fill svg 2 2 (- w 4) (- h 4) (funcall grey #xDD))
    (lispm-ui-svg-icon svg (lispm-ui-icon-file icon)
                       (plist-get layout :icon-x) (plist-get layout :icon-y)
                       (plist-get layout :icon-width))
    (lispm-ui-svg-alert-contents svg layout (plist-get layout :text-x)
                                 (plist-get layout :text-y) palette pressed focused)
    svg))

(defun lispm-ui-alert--text-button-width (label)
  "Return the width in cells of a push button reading LABEL on a text terminal."
  (string-width (lispm-ui-text-button (concat " " label " "))))

(defun lispm-ui-alert--text-layout (message detail buttons)
  "Return where an alert of MESSAGE, DETAIL and BUTTONS draws its parts on a
text terminal, in cells, as `lispm-ui-alert-layout' does:
the icon at the top left, the message beside it, the detail a line under
it, and the buttons on the last line but one, the default at the right,
Cancel to its left, and a button such as Don't Save, which comes before
Cancel, standing apart under the message.  The alert widens where the
buttons would not fit."
  (let* ((cancel (seq-position buttons 'cancel (lambda (button role) (eq (nth 2 button) role))))
         (apart (lambda (index) (and cancel (< index cancel) (null (nth 2 (nth index buttons))))))
         (x lispm-ui-alert--text-x)
         (widths (mapcar (lambda (button) (lispm-ui-alert--text-button-width (car button))) buttons))
         (needed (+ x (apply #'+ (mapcar (lambda (w) (+ w 2)) widths)) 2))
         (w (max lispm-ui-text-alert-width needed))
         (text-width (- w x 2))
         (fits (lambda (line) (<= (string-width line) text-width)))
         (lines (lispm-ui-alert--wrap-lines message fits))
         (details (and detail (lispm-ui-alert--wrap-lines detail fits)))
         ;; Under the message and the detail, and under the icon.
         (top (+ 1 (max (+ (length lines) (if details (1+ (length details)) 0))
                        (cdr (lispm-ui-text-size lispm-ui-alert--text-icon-size)))
                 1))
         (placed nil))
    (let ((right (- w 2)))
      (dolist (index (number-sequence (1- (length buttons)) 0 -1))
        (unless (funcall apart index)
          (pcase-let ((`(,label ,value ,role) (nth index buttons))
                      (width (nth index widths)))
            (setq right (- right width))
            (push (list label value role right top width) placed)
            (setq right (- right 2))))))
    (let ((left x))
      (seq-do-indexed (lambda (button index)
                        (when (funcall apart index)
                          (pcase-let ((`(,label ,value ,role) button))
                            (push (list label value role left top (nth index widths)) placed)
                            (setq left (+ left (nth index widths) 2)))))
                      buttons))
    (list :width w :height (+ top 2) :message lines :detail details
          :buttons (seq-sort-by (lambda (button) (seq-position buttons (nth 1 button)
                                                               (lambda (b value) (equal (nth 1 b) value))))
                                #'< placed))))

(defun lispm-ui-alert-text (icon message detail buttons pressed focused)
  "Return an alert of ICON, MESSAGE, DETAIL and BUTTONS on a text terminal.
Laid out by `lispm-ui-alert--text-layout'.  The icon is a mark in the
alert colour; the button the keyboard is on is underlined; PRESSED and
FOCUSED are as `lispm-ui-draw-alert' takes them."
  (let* ((layout (lispm-ui-alert--drawing-layout message detail buttons t))
         (w (plist-get layout :width))
         (x (plist-get layout :text-x))
         (icon-x (plist-get layout :icon-x))
         (icon-y (plist-get layout :icon-y))
         (rows (make-vector (plist-get layout :height) nil))
         (row (plist-get layout :text-y)))
    (cl-flet ((put (row column string)
                (aset rows row (cons (cons column string) (aref rows row)))))
      (if-let* ((picture (or (when lispm-ui-tty-image-function
                               (funcall lispm-ui-tty-image-function 'icon (symbol-name icon) nil
                                        (plist-get layout :icon-width) (plist-get layout :icon-height)))
                             (lispm-ui-icon-picture
                              (symbol-name icon) lispm-ui-alert--text-icon-size nil
                              (lispm-ui-color :chrome)))))
          (seq-do-indexed (lambda (line index) (put (+ icon-y index) icon-x line)) picture)
        (put icon-y icon-x
             (propertize (concat " " (pcase icon ('stop "×") ('note "i") (_ "!")) " ")
                         'face `(:foreground ,(lispm-ui-color :highlight-text)
                                             :background ,(lispm-ui-color :alert-dark)
                                             :weight bold))))
      (dolist (line (plist-get layout :message))
        (put row x (propertize line 'face 'lispm-ui-title))
        (setq row (1+ row)))
      (when (plist-get layout :detail)
        (setq row (1+ row))
        (dolist (line (plist-get layout :detail))
          (put row x line)
          (setq row (1+ row))))
      (pcase-dolist (`(,label ,value ,role ,left ,top ,_) (plist-get layout :buttons))
        (let ((button (lispm-ui-text-button
                       (concat " " label " ") (and pressed (equal pressed value) 'pressed) (eq role 'default))))
          (when (and focused (equal focused value))
            (add-face-text-property 0 (length button) '(:underline t) t button))
          (put top left button))))
    (mapconcat (lambda (parts)
                 (let ((line "") (column 0))
                   (pcase-dolist (`(,at . ,string) (sort parts (lambda (a b) (< (car a) (car b)))))
                     (setq line (concat line (make-string (max 0 (- at column)) ?\s) string)
                           column (+ (max at column) (string-width string))))
                   (concat line (make-string (max 0 (- w column)) ?\s))))
               rows "\n")))

(defalias 'lispm-ui-alert--text #'lispm-ui-alert-text)

(cl-defun lispm-ui-alert--layout (message detail buttons &optional (tty (lispm-ui-tty-p)))
  "Lay out MESSAGE, DETAIL and BUTTONS in pixels, or in cells if TTY."
  (if tty
      (lispm-ui-alert--text-layout message detail buttons)
    (lispm-ui-alert-layout message detail buttons)))

(defun lispm-ui-alert--draw (frame icon message detail buttons pressed focused)
  "Show the alert of ICON, MESSAGE, DETAIL and BUTTONS in popup FRAME.
PRESSED and FOCUSED are as `lispm-ui-draw-alert' takes them.
Use the plan installed on FRAME for all states of the same alert."
  (when (frame-live-p frame)
    (let* ((tty (lispm-ui-tty-p frame))
           (inputs (lispm-ui-alert--inputs message detail buttons tty))
           (old (frame-parameter frame 'lispm-ui-alert-plan))
           (plan (if (and (lispm-ui-alert-plan-p old)
                          (lispm-ui-alert--same-inputs-p
                           (frame-parameter frame 'lispm-ui-alert-inputs) inputs))
                     old
                   (lispm-ui-alert-plan (lispm-ui-alert--layout message detail buttons tty) tty))))
      (lispm-ui-popup-fill
       frame (let ((*lispm-ui-alert--drawing* (cons inputs plan)))
               (if tty
                   (lispm-ui-alert--text icon message detail buttons pressed focused)
                 (propertize " " 'display
                             (lispm-ui-svg-image
                              (lispm-ui-draw-alert lispm-ui-current-palette icon message
                                                   detail buttons pressed focused))))))
      (when (and tty lispm-ui-tty-image-show-function)
        (funcall lispm-ui-tty-image-show-function (frame-root-window frame)))
      (unless (eq old plan)
        (lispm-ui-alert--install frame plan inputs)))))

(defun lispm-ui-alert--install (frame plan inputs)
  "Set FRAME's size and hit targets from the checked PLAN for INPUTS."
  (let ((layout (lispm-ui-alert-plan-layout plan)))
    (lispm-ui-popup-set-size frame (or (plist-get layout :width) lispm-ui-alert-width)
                             (plist-get layout :height))
    (set-frame-parameter frame 'lispm-ui-alert-plan plan)
    (set-frame-parameter frame 'lispm-ui-alert-inputs inputs)
    (set-frame-parameter frame 'lispm-ui-popup-buttons
                         (mapcar #'copy-sequence (plist-get layout :buttons)))))

(defun lispm-ui-alert--button-at (event frame)
  "Return the value of the alert button under EVENT in FRAME, or nil."
  (when-let* ((position (lispm-ui-modal-over event frame))
              (xy (posn-x-y position)))
    (let ((plan (frame-parameter frame 'lispm-ui-alert-plan)))
      (if (lispm-ui-alert-plan-p plan)
          (lispm-ui-alert-plan-hit plan (car xy) (cdr xy))
        ;; Popups opened before a live upgrade only carry button positions.
        (lispm-ui-modal-hit
         (mapcar (pcase-lambda (`(,_ ,value ,_ ,left ,top ,width))
                   (list value left top width (if (lispm-ui-tty-p frame) 1 lispm-ui-button-height)))
                 (frame-parameter frame 'lispm-ui-popup-buttons))
         (car xy) (cdr xy))))))

(defun lispm-ui-alert-open (icon message buttons &optional detail)
  "Show an alert of ICON, MESSAGE, BUTTONS and DETAIL.
See `lispm-ui-alert-default'.  It sits over the upper middle of the
selected frame, as Mac OS 9's alerts did, outlined and casting a black
shadow.  Return its frame; nothing is read from the user."
  (let* ((parent (let ((f (selected-frame)))
                   (while (and (framep f) (frame-live-p f) (frame-parent f))
                     (setq f (frame-parent f)))
                   f))
         (tty (lispm-ui-tty-p parent))
         (inputs (lispm-ui-alert--inputs message detail buttons tty))
         (plan (lispm-ui-alert-plan (lispm-ui-alert--layout message detail buttons tty) tty))
         (layout (lispm-ui-alert-plan-layout plan))
         (width (or (plist-get layout :width) lispm-ui-alert-width))
         (popup (lispm-ui-popup-make-frame parent width (plist-get layout :height)))
         (shown nil))
    (unwind-protect
        (progn
          (lispm-ui-alert--install popup plan inputs)
          (lispm-ui-alert--draw popup icon message detail buttons nil nil)
          (lispm-ui-popup-show popup (/ (- (frame-pixel-width parent) width) 2)
                               (/ (frame-pixel-height parent) 5) 'alert)
          (setq shown popup))
      (unless shown (lispm-ui-popup-dispose popup)))))

(cl-defstruct (lispm-ui-alert--state
               (:constructor lispm-ui-alert--make-state)
               (:copier lispm-ui-alert--copy-state))
  "Immutable interactive state of a modal alert."
  pressed held focused)

(defun lispm-ui-alert--step (state event buttons default cancel button-at-fn)
  "Pure state transition for a modal alert.
Given STATE, EVENT, BUTTONS, DEFAULT, CANCEL and BUTTON-AT-FN, return
`(NEXT-STATE . ACTIONS)' where each action is `(:redraw)',
`(:flash-press VALUE)', or `(:return VALUE)'."
  (let* ((role (lispm-ui-modal-role event))
         (step (lispm-ui-modal-step event))
         (values (mapcar #'cadr buttons))
         (key-button (seq-find (lambda (button) (memql event (nthcdr 3 button))) buttons))
         (pressed (lispm-ui-alert--state-pressed state))
         (held (lispm-ui-alert--state-held state))
         (focused (lispm-ui-alert--state-focused state)))
    (cond
     (key-button
      (cons state (list (list :flash-press (nth 1 key-button)))))
     ((and (eq event 'lispm-ui-touch-cancel) (or held pressed))
      (let ((next (lispm-ui-alert--copy-state state)))
        (setf (lispm-ui-alert--state-held next) nil
              (lispm-ui-alert--state-pressed next) nil)
        (cons next '((:redraw)))))
     ((and (eq role 'cancel) (or cancel default))
      (cons state (list (list :return (or cancel default)))))
     ((and (eq role 'confirm) default)
      (cons state (list (list :flash-press default))))
     (step
      (let ((next-focus (nth (lispm-ui-modal-cycle (seq-position values focused)
                                                   step (length values))
                             values))
            (next (lispm-ui-alert--copy-state state)))
        (setf (lispm-ui-alert--state-focused next) next-focus)
        (cons next nil)))
     ((and focused (eq role 'press))
      (cons state (list (list :flash-press focused))))
     ((lispm-ui-modal-mouse-down-p event)
      (if-let* ((target (funcall button-at-fn event)))
          (let ((next (lispm-ui-alert--copy-state state)))
            (setf (lispm-ui-alert--state-held next) target
                  (lispm-ui-alert--state-pressed next) target)
            (cons next nil))
        (cons state nil)))
     ((and held (mouse-movement-p event))
      (let ((over (equal (funcall button-at-fn event) held)))
        (if (eq over (and pressed t))
            (cons state nil)
          (let ((next (lispm-ui-alert--copy-state state)))
            (setf (lispm-ui-alert--state-pressed next) (and over held))
            (cons next nil)))))
     ((lispm-ui-modal-mouse-up-p event)
      (if (and held (equal (funcall button-at-fn event) held))
          (cons state (list (list :return held)))
        (let ((next (lispm-ui-alert--copy-state state)))
          (setf (lispm-ui-alert--state-held next) nil
                (lispm-ui-alert--state-pressed next) nil)
          (cons next '((:redraw))))))
     (t
      (cons state nil)))))

(defun lispm-ui-alert-default (icon message buttons &optional detail)
  "Show a Mac OS 9 alert and return the value of the button chosen.
ICON is `caution', `stop' or `note'; MESSAGE is the question, DETAIL a
line or two under it.  BUTTONS is a list of (LABEL VALUE ROLE KEYS...):
ROLE `default' marks the button Return presses, `cancel' the one Escape
does, and without one Escape dismisses the alert by its default; KEYS
are events pressing a button too, as Command-D pressed Don't Save.
Where no popup can be drawn, see `lispm-ui-popup-available-p', it is
asked in the minibuffer, a letter a button.  This is how
`lispm-ui-alert' shows an alert, unless `lispm-ui-alert-function' says
otherwise."
  ;; An answer may be nil or shared by several buttons.  Give each
  ;; control a distinct non-nil identity for focus, press and hit testing.
  (let* ((controls (cl-loop for button in buttons for index from 0
                            collect (cons (car button) (cons index (cddr button)))))
         (by-role (lambda (role)
                    (cadr (seq-find (lambda (button) (eq (nth 2 button) role)) controls))))
         (default (funcall by-role 'default))
         (cancel (funcall by-role 'cancel)))
    (if (lispm-ui-popup-available-p)
        (when-let* ((index (lispm-ui-alert--run icon message controls detail default cancel)))
          (cadr (nth index buttons)))
      (lispm-ui--alert-in-minibuffer message buttons detail
                                     (and cancel (cadr (nth cancel buttons)))))))

(defun lispm-ui-alert--run (icon message buttons detail default cancel)
  "Read a popup with ICON, MESSAGE, indexed BUTTONS and DETAIL.
DEFAULT and CANCEL are button indices or nil when their role is absent."
  (let ((popup (lispm-ui-alert-open icon message buttons detail)))
    (unwind-protect
        (cl-flet ((draw-state (st)
                    (lispm-ui-alert--draw
                     popup icon message detail buttons
                     (lispm-ui-alert--state-pressed st)
                     (lispm-ui-alert--state-focused st))
                    (redisplay t)))
          (lispm-ui-modal-run
           :frame popup
           :initial (lispm-ui-alert--make-state)
           :step (lambda (st event)
                   (lispm-ui-alert--step
                    st event buttons default cancel
                    (lambda (ev) (lispm-ui-alert--button-at ev popup))))
           :render #'draw-state
           :effect (lambda (st action)
                     (pcase action
                       (`(:flash-press ,value)
                        (lispm-ui-modal-flash
                         'button
                         (lambda ()
                           (let ((flashed (lispm-ui-alert--copy-state st)))
                             (setf (lispm-ui-alert--state-pressed flashed) value)
                             (draw-state flashed))))
                        (throw 'lispm-ui-modal-done value))))))
      (lispm-ui-popup-dispose popup))))

(provide 'lispm-ui-alert)
;;; lispm-ui-alert.el ends here
