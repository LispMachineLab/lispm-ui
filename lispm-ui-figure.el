;;; lispm-ui-figure.el --- Place interactive figures beside text  -*- lexical-binding: t; -*-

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

;; A figure occupies successive display rows in a single buffer.  Each
;; slice displays the same image object so Emacs reports a point in its
;; original coordinate system.  The accompanying text remains buffer
;; text, including faces, buttons and keyboard traversal.

;;; Code:

(require 'cl-lib)
(require 'lispm-ui-base)
(require 'lispm-ui-text)

(defun lispm-ui-figure--image-p (value)
  "Return non-nil for an image display spec VALUE, even in a text build."
  (and (eq (car-safe value) 'image) (proper-list-p value)))

(defun lispm-ui-figure--line-p (text)
  "Return non-nil if TEXT is a single display line."
  (and (stringp text) (not (string-search "\n" text))))

(defun lispm-ui-figure--row (line default)
  "Return a height and string pair for LINE with DEFAULT pixel height."
  (pcase-let ((`(,height . ,text) (if (consp line) line (cons default line))))
    (cl-check-type height (integer 1 *))
    (cl-check-type text (satisfies lispm-ui-figure--line-p))
    (cons height text)))

(defun lispm-ui-figure--centered (image)
  "Center IMAGE on each slice's baseline without changing the caller's spec.
Reuse an already centered spec.  Otherwise copy only the property list,
sharing the image data and mouse map across all slices."
  (let ((properties (cdr image)))
    (if (eq (plist-get properties :ascent) 'center)
        image
      (cons 'image (plist-put (copy-sequence properties) :ascent 'center)))))

(defun lispm-ui-figure--graphic-display-p (display)
  "Return non-nil for a graphical DISPLAY produced by LispM UI.
Text controls use replacement strings.  A space with a numeric width
or alignment uses terminal columns, unlike a pixel specification."
  (pcase display
    (`(image . ,_) t)
    (`((slice . ,_) (image . ,_)) t)
    (`(space . ,spec)
     (or (consp (plist-get spec :width))
         (consp (plist-get spec :align-to))
         (consp (plist-get spec :height))))))

(defun lispm-ui-figure--fallback (alt rows indent)
  "Render ALT and ROWS with INDENT columns of plain spacing.
Strip graphics only on terminals, keeping controls and text properties."
  (let* ((prefix (make-string indent ?\s))
         (lines (mapcar #'cdr rows))
         (body (if (and lines (equal alt "")) lines (cons alt lines)))
         (text (mapconcat (lambda (line) (concat prefix line "\n")) body)))
    (when (lispm-ui-tty-p)
      (remove-list-of-text-properties 0 (length text) '(line-height) text)
      (pcase-dolist (`(,start ,end ,props) (object-intervals text))
        (when (lispm-ui-figure--graphic-display-p (plist-get props 'display))
          (remove-list-of-text-properties start end '(display) text))))
    text))

(defun lispm-ui-figure--strut (height)
  "Return a zero-width space reserving at least HEIGHT pixels."
  (propertize " " 'display `(space :width (0) :height (,height))))

(cl-defun lispm-ui-figure (image lines &key width height (row-height 24)
                                 (gap 12) (indent 0) stacked caption (alt ""))
  "Return IMAGE and styled LINES as one newline-terminated string.
Supply the displayed WIDTH and HEIGHT of IMAGE in positive integer
pixels.  A line is a prewrapped string or a pair (PIXELS . STRING).
PIXELS overrides ROW-HEIGHT for one row.  Both must be positive
integers.  Empty strings reserve space.

INDENT sets the left inset of the figure.  Text starts GAP pixels
beyond the image and stays aligned below it.  With STACKED non-nil,
text starts below the image at INDENT, ignoring GAP.  An optional
single-line CAPTION fits under the image, beside the first overflow
row or before the text when stacked.  A row taller than the remaining
image starts below it.  Slices use centered ascent and share the image
map without changing IMAGE.  Use zero line spacing, choose row heights
that accommodate the tallest glyph on each row and fit each line to
the available width.  See `lispm-ui-text-wrap-pixels'.

On a terminal or with nil IMAGE, place the single line ALT above the
text and count INDENT in columns.  Keep text controls on terminals and
inline graphics on graphical displays even when IMAGE is nil."
  (cl-check-type image (or null (satisfies lispm-ui-figure--image-p)))
  (cl-check-type lines (satisfies proper-list-p))
  (cl-check-type row-height (integer 1 *))
  (cl-check-type indent (integer 0 *))
  (cl-check-type gap (integer 0 *))
  (cl-check-type stacked boolean)
  (when caption (cl-check-type caption (satisfies lispm-ui-figure--line-p)))
  (cl-check-type alt (satisfies lispm-ui-figure--line-p))
  (when (or width (and image (not (lispm-ui-tty-p))))
    (cl-check-type width (integer 1 *)))
  (when (or height (and image (not (lispm-ui-tty-p))))
    (cl-check-type height (integer 1 *)))
  (let ((rows (mapcar (lambda (line) (lispm-ui-figure--row line row-height))
                      lines)))
    (if (or (null image) (lispm-ui-tty-p))
        (lispm-ui-figure--fallback
         alt (if caption (cons (cons row-height caption) rows) rows) indent)
      (let* ((centered (lispm-ui-figure--centered image))
             (left (when (> indent 0) (lispm-ui-text-space indent)))
             ;; A font-height indent can push a short final slice down.
             (inset (when left
                      (propertize " " 'display
                                  `(space :width (,indent) :height (1) :ascent 100))))
             (column (if stacked left (lispm-ui-text-to (+ indent width gap))))
             (end (propertize "\n" 'line-height t))
             (y 0))
        (concat
         (mapconcat
          #'identity
          (cl-loop while (< y height)
                   for row = (unless stacked (car rows))
                   for pixels = (or (car row) row-height)
                   for band = (min pixels (- height y))
                   for slice = (list (list 'slice 0 y width band) centered)
                   collect (concat inset
                                   (propertize " " 'display slice 'rear-nonsticky t)
                                   ;; An empty row needs no alignment space.
                                   ;; Its font height could exceed the band.
                                   (when (and row (= band pixels))
                                     (let ((text (cdr (pop rows))))
                                       (unless (equal text "")
                                         (concat column text))))
                                   end)
                   do (cl-incf y band)))
         (when caption
           (let ((row (unless stacked (pop rows))))
             (concat left (lispm-ui-figure--strut (max row-height (or (car row) 0)))
                     caption (when row column) (cdr row) end)))
         (mapconcat (lambda (row)
                      (concat column (lispm-ui-figure--strut (car row))
                              (cdr row) end))
                    rows))))))

(provide 'lispm-ui-figure)
;;; lispm-ui-figure.el ends here
