;;; lispm-ui-look-presets.el --- Built-in OS look colour palettes and activation  -*- lexical-binding: t; -*-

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

;; Built-in authentic colour palette presets for LispM UI's OS looks:
;;
;;   classic   Mac OS 9 default greys, black on white, Lavender accent
;;   win3      Windows 3.2 VGA light grey, navy captions, black on white
;;   os2       OS/2 2.0 Workplace Shell pale grey, teal captions, pale yellow border
;;   genera    Symbolics Genera 1-bit monochrome paper white and pitch black
;;   phosphor  Green phosphor on black glass
;;   neon      Cyan, magenta and violet neon on night purple
;;
;; Standalone LispM UI applications can call `(lispm-ui-look-apply 'classic)'
;; (or `'win3', `'os2', `'genera', `'phosphor', `'neon') in plain `emacs -Q'
;; without loading any external Emacs colour theme.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-ui-frp)
(require 'lispm-ui-look)
(require 'lispm-ui-palette)

(defconst lispm-ui-look-palettes
  '((classic
     :content "#FFFFFF" :text "#000000" :dim "#777777"
     :chrome "#DDDDDD" :header "#EEEEEE"
     :light "#FFFFFF" :shade "#888888" :frame "#555555"
     :muted "#999999" :accent "#6363CE" :outline "#000000"
     :highlight "#333399" :highlight-dark "#000088" :highlight-text "#FFFFFF"
     :thumb "#9999FF" :thumb-light "#CCCCFF" :thumb-dark "#6666CC"
     :focus "#6666CC"
     :alert "#FF9999" :alert-dark "#FF6666"
     :strip "#C0C0C0" :strip-light "#FFFFFF"
     :strip-shade "#A0A0A0" :strip-dark "#808080"
     :title "#333399" :title-text "#FFFFFF"
     :title-inactive "#DDDDDD" :title-inactive-text "#999999"
     :border "#DDDDDD" :border-inactive "#DDDDDD"
     :menu "#FFFFFF" :menu-text "#000000"
     :desktop "#6666AA")
    (win3
     :content "#FFFFFF" :text "#000000" :dim "#808080"
     :chrome "#C0C0C0" :header "#C0C0C0" :light "#FFFFFF"
     :shade "#808080" :frame "#808080" :muted "#808080"
     :accent "#000080" :outline "#000000"
     :highlight "#000080" :highlight-dark "#000080" :highlight-text "#FFFFFF"
     :thumb "#C0C0C0" :thumb-light "#FFFFFF" :thumb-dark "#808080"
     :focus "#000000"
     :alert "#C0C0C0" :alert-dark "#808080"
     :strip "#C0C0C0" :strip-light "#FFFFFF"
     :strip-shade "#808080" :strip-dark "#808080"
     :title "#000080" :title-text "#FFFFFF"
     :title-inactive "#FFFFFF" :title-inactive-text "#000000"
     :border "#C0C0C0" :border-inactive "#C0C0C0"
     :menu "#FFFFFF" :menu-text "#000000"
     :desktop "#C0C0C0")
    (os2
     :content "#FFFFFF" :text "#000000" :dim "#808080"
     :chrome "#CCCCCC" :header "#CCCCCC" :light "#FFFFFF"
     :shade "#808080" :frame "#808080" :muted "#808080"
     :accent "#008080" :outline "#000000"
     :highlight "#808080" :highlight-dark "#000000" :highlight-text "#FFFFFF"
     :thumb "#CCCCCC" :thumb-light "#FFFFFF" :thumb-dark "#808080"
     :focus "#000000"
     :alert "#CCCCCC" :alert-dark "#808080"
     :strip "#CCCCCC" :strip-light "#FFFFFF"
     :strip-shade "#808080" :strip-dark "#808080"
     :title "#408080" :title-text "#FFFFFF"
     :title-inactive "#CCCCCC" :title-inactive-text "#808080"
     :border "#FFFF80" :border-inactive "#CCCCCC"
     :menu "#CCCCCC" :menu-text "#000000"
     :desktop "#CCCCCC")
    (genera
     :content "#FFFFFF" :text "#000000" :dim "#555555"
     :chrome "#FFFFFF" :header "#FFFFFF" :light "#FFFFFF"
     :shade "#333333" :frame "#000000" :muted "#555555"
     :accent "#000000" :outline "#000000"
     :highlight "#000000" :highlight-dark "#000000" :highlight-text "#FFFFFF"
     :thumb "#000000" :thumb-light "#000000" :thumb-dark "#000000"
     :focus "#000000"
     :alert "#FFFFFF" :alert-dark "#000000"
     :strip "#FFFFFF" :strip-light "#FFFFFF"
     :strip-shade "#333333" :strip-dark "#000000"
     :title "#FFFFFF" :title-text "#000000"
     :title-inactive "#FFFFFF" :title-inactive-text "#555555"
     :border "#FFFFFF" :border-inactive "#FFFFFF"
     :menu "#FFFFFF" :menu-text "#000000"
     :desktop "#FFFFFF")
    (phosphor
     :content "#041E0F" :text "#00FF41" :dim "#0F7A2E"
     :chrome "#041E0F" :header "#062A12" :light "#00C834"
     :shade "#0B4A1D" :frame "#0B4A1D" :muted "#0F7A2E"
     :accent "#00FF41" :outline "#00FF41"
     :highlight "#00FF41" :highlight-dark "#00C834" :highlight-text "#000000"
     :thumb "#00FF41" :thumb-light "#D4FFE0" :thumb-dark "#00C834"
     :focus "#D4FFE0"
     :alert "#00FF41" :alert-dark "#0F7A2E"
     :strip "#041E0F" :strip-light "#00C834"
     :strip-shade "#0B4A1D" :strip-dark "#0F7A2E"
     :title "#07301A" :title-text "#00FF41"
     :title-inactive "#041E0F" :title-inactive-text "#0F7A2E"
     :border "#00FF41" :border-inactive "#0B4A1D"
     :menu "#07301A" :menu-text "#00FF41"
     :desktop "#000000"
     :glow "#00FF41" :hot "#D4FFE0" :title-end "#00FF41"
     :bar "#000000" :bar-text "#00FF41" :bar-line "#00FF41"
     :track "#020A05" :pressed "#00C834" :pressed-text "#000000"
     :danger "#00FF41")
    (neon
     :content "#1A0B3A" :text "#ECEAFF" :dim "#8A7FB8"
     :chrome "#1A0B3A" :header "#241050" :light "#8A7FB8"
     :shade "#3A2F5C" :frame "#3A2F5C" :muted "#8A7FB8"
     :accent "#00F0FF" :outline "#00F0FF"
     :highlight "#FF2A6D" :highlight-dark "#C81E55" :highlight-text "#FFFFFF"
     :thumb "#00F0FF" :thumb-light "#9FF8FF" :thumb-dark "#00B8C4"
     :focus "#00F0FF"
     :alert "#FF2A6D" :alert-dark "#9D4DFF"
     :strip "#1A0B3A" :strip-light "#8A7FB8"
     :strip-shade "#3A2F5C" :strip-dark "#241050"
     :title "#FF2A6D" :title-text "#FFFFFF"
     :title-inactive "#1A0B3A" :title-inactive-text "#8A7FB8"
     :border "#00F0FF" :border-inactive "#3A2F5C"
     :menu "#1E0E45" :menu-text "#ECEAFF"
     :desktop "#120424"
     :glow "#00F0FF" :hot "#FF2A6D" :title-end "#9D4DFF"
     :bar "#0B0220" :bar-text "#00F0FF" :bar-line "#FF2A6D"
     :track "#0B0620" :pressed "#FF2A6D" :pressed-text "#FFFFFF"
     :danger "#FF003C"))
  "Alist mapping built-in OS look symbols to their named palette plists.")

(defun lispm-ui-look-palette (&optional look)
  "Return the built-in colour palette plist for LOOK, or `lispm-ui-look'.
Checks LOOK's `:palette' property first, then `lispm-ui-look-palettes',
falling back to `classic' when LOOK has no named preset."
  (let ((name (or look lispm-ui-look)))
    (or (lispm-ui-look-get :palette name)
        (alist-get name lispm-ui-look-palettes)
        (alist-get 'classic lispm-ui-look-palettes))))

(defun lispm-ui-look-apply (look &optional palette)
  "Activate LOOK in LispM UI, applying its built-in colour palette by default.
When PALETTE is nil or t, apply LOOK's built-in palette from
`lispm-ui-look-palette' via `lispm-ui-palette-apply-preset'.
When PALETTE is a plist, apply that custom palette preset instead.
When PALETTE is `keep', switch only the look geometry and keep the
current palette.  Return LOOK."
  (interactive
   (list (intern (completing-read
                  "Look: "
                  (mapcar #'symbol-name (lispm-ui-look-available))
                  nil t))))
  (unless (or (eq look 'classic) (assq look lispm-ui-looks))
    (user-error "Unknown LispM UI look: %s" look))
  (lispm-ui-frp-batch
    (lispm-ui-look-set look)
    (unless (eq palette 'keep)
      (when-let* ((preset (or (and (listp palette) palette)
                              (lispm-ui-look-palette look))))
        (lispm-ui-palette-apply-preset preset))))
  look)

(provide 'lispm-ui-look-presets)
;;; lispm-ui-look-presets.el ends here
