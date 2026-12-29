;;; lispm-ui-look-genera.el --- Symbolics Genera 1-bit monochrome look  -*- lexical-binding: t; -*-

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

;; The standalone `genera' look: high-contrast 1-bit monochrome Dynamic
;; Windows controls, menus, notification alerts, list headers, and
;; 45-degree diagonal-hatched scroll bars for LispM UI.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-look)
(require 'lispm-ui-look-presets)
(require 'lispm-ui-palette)
(require 'lispm-ui-text)
(require 'lispm-ui-draw)
(require 'lispm-ui-controls)
(require 'lispm-ui-list)
(require 'lispm-ui-scroll)
(require 'lispm-ui-window)
(require 'lispm-ui-tabs)
(require 'lispm-ui-alert)
(require 'lispm-ui-menu)

;;;; Constants and look definition

(defconst lispm-ui-genera-scroll-button 16
  "Size in pixels of a Genera scroll bar's square end-box.")

(defconst lispm-ui-genera-alert-border 6
  "Depth in pixels of a Genera notification dialog's double-rule border.")

(defconst lispm-ui-genera-families
  '("JetBrains Mono" "SF Mono" "Menlo" "Monaco" "DejaVu Sans Mono" "Courier")
  "Font families of Genera's label bars, Command Menus and controls.")

(lispm-ui-look-define
 'genera
 :title "Symbolics Genera"
 :description "Symbolics Genera's monochrome Dynamic Windows: inverse-video labels, Who-Line and Command Menus"
 :system-families lispm-ui-genera-families
 :list-families lispm-ui-genera-families
 :palette (alist-get 'genera lispm-ui-look-palettes))

(defun lispm-ui-genera--look-p (&optional look)
  "Return `genera' when LOOK is `genera' or inherits from `genera'."
  (let ((name (or look lispm-ui-look)))
    (and (or (eq name 'genera)
             (eq (lispm-ui-look-get :parent name) 'genera)
             (eq (lispm-ui-look-family name) 'genera))
         'genera)))

(cl-generic-define-generalizer lispm-ui-genera--generalizer
  50 (lambda (look &rest _) `(lispm-ui-genera--look-p ,look))
  (lambda (tag &rest _) (and (eq tag 'genera) '((lispm-ui-genera-look genera)))))

(cl-defmethod cl-generic-generalizers ((_specializer (head lispm-ui-genera-look)))
  "Support for (lispm-ui-genera-look genera) specializers."
  (list lispm-ui-genera--generalizer))

;;;; Shared drawing helpers

(defun lispm-ui-genera-ink-label (label ink)
  "Return LABEL coloured in INK, keeping its own faces under it."
  (let ((copy (copy-sequence label)))
    (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
    copy))

(defun lispm-ui-genera-draw-caption (palette width &optional active label label-x)
  "Return an SVG of a Genera Dynamic Windows pane header WIDTH pixels wide."
  (let* ((h lispm-ui-title-bar-height)
         (svg (svg-create width h))
         (outline (plist-get palette :outline))
         (ground (plist-get palette :content))
         (ink (plist-get palette (if active :outline :muted))))
    (lispm-ui-svg-paint svg 0 0 width (1- h) ground)
    (lispm-ui-svg-paint svg 0 (1- h) width 1 outline)
    (when label
      (let ((copy (copy-sequence label)))
        (add-face-text-property 0 (length copy)
                                `(:foreground ,ink :slant italic
                                              :weight ,(if active 'bold 'normal))
                                nil copy)
        (lispm-ui-svg-content
         svg copy (or label-x 6) 0 (1- h) ink
         (if active 'lispm-ui-title 'lispm-ui-title-inactive))))
    svg))

;;;; Title layout

(cl-defmethod lispm-ui-title-layout (width title-width
                                           &context (lispm-ui-look (lispm-ui-genera-look genera))
                                           &optional _controls margins)
  "Lay a Genera Dynamic Windows pane header WIDTH pixels wide out."
  (pcase-let* ((`(,lead . ,trail) (or margins '(0 . 0)))
               (lead (lispm-ui-look-box-margin lead))
               (trail (lispm-ui-look-box-margin trail))
               (start lead)
               (end (- width trail))
               (title (max 0 (min title-width (- end start 12))))
               (label-x (+ start 6)))
    (list :start start :end end :title title :label-x label-x :margins (cons lead trail)
          :ridges nil)))

(cl-defmethod lispm-ui-draw-title-bar (palette width title
                                               &context (lispm-ui-look (lispm-ui-genera-look genera))
                                               &optional active)
  "Return a Genera 1-bit pane header WIDTH pixels wide reading TITLE."
  (let* ((active (if (null active) t active))
         (face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
         (tw (lispm-ui-text-width title face))
         (layout (lispm-ui-title-layout width tw '(nil nil nil) '(0 . 0)))
         (fitted (lispm-ui-text-fit title (plist-get layout :title) face)))
    (lispm-ui-genera-draw-caption palette width active fitted (plist-get layout :label-x))))

(cl-defmethod lispm-ui-draw-tab (palette label width
                                         &context (lispm-ui-look (lispm-ui-genera-look genera))
                                         &key front face close focused)
  "Return a 1-bit Genera tab WIDTH pixels wide reading LABEL."
  (ignore close focused)
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-ui-tab-height)
         (w width)
         (svg (svg-create w (+ h 3)))
         (outline (plist-get palette :outline))
         (bg (if front outline (plist-get palette :content)))
         (fg (if front (plist-get palette :content) outline)))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 (1+ h) w 2 (plist-get palette :content))
    (lispm-ui-svg-paint svg 0 h w 1 outline)
    (lispm-ui-svg-paint svg 1 1 (- w 2) h bg)
    (lispm-ui-svg-outline svg 1 1 (- w 2) (1+ h) outline)
    (lispm-ui-svg-content
     svg (lispm-ui-genera-ink-label label fg)
     (/ (- w (lispm-ui-text-width label face)) 2) 1 h fg face)
    svg))

(cl-defmethod lispm-ui-draw-tab-edge (palette width
                                              &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return the pane's top edge WIDTH pixels wide beside Genera tabs."
  (let* ((h lispm-ui-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (plist-get palette :outline))
    (lispm-ui-svg-paint svg 0 (1+ h) width 2 (plist-get palette :content))
    svg))

;;;; 1-bit Command Menus and Notification Alerts

(cl-defmethod lispm-ui-draw-menu (palette items width highlight
                                          &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return a 1-bit Genera Command Menu of ITEMS WIDTH pixels wide, in PALETTE."
  (pcase-let* ((`(,tops . ,height) (lispm-ui-menu--rows items))
               (svg (svg-create width height))
               (icons (lispm-ui-menu--icon-room items))
               (outline (plist-get palette :outline))
               (ground (plist-get palette :content))
               (muted (plist-get palette :muted))
               (inset 2))
    (lispm-ui-svg-paint svg 0 0 width height ground)
    (lispm-ui-svg-outline svg 0 0 width height outline)
    (lispm-ui-svg-paint svg 1 (1- height) (1- width) 1 outline)
    (lispm-ui-svg-paint svg (1- width) 1 1 (1- height) outline)
    (seq-do-indexed
     (lambda (item index)
       (let ((top (nth index tops)))
         (if (lispm-ui-menu--separator-p item)
             (lispm-ui-svg-paint svg 2 (+ top (/ lispm-ui-menu-separator-height 2))
                                 (- width 4) 1 outline)
           (let* ((h (lispm-ui-menu--item-height))
                  (lit (eql index highlight))
                  (enabled (lispm-ui-menu--enabled-p item))
                  (ink (cond (lit ground)
                             (enabled outline)
                             (t muted)))
                  (face (lispm-ui-menu--face (or lit enabled)))
                  (key (and (not (plist-get item :submenu)) (lispm-ui-menu--key item)))
                  (label (lispm-ui-genera-ink-label (plist-get item :label) ink)))
             (when lit
               (lispm-ui-svg-paint svg inset top (- width inset inset) h outline))
             (when (plist-get item :checked)
               (lispm-ui-svg-content svg (propertize "✓" 'face `(:foreground ,ink))
                                     (if lispm-ui-menu-small 3 5) top h ink face))
             (when-let* ((icon (plist-get item :icon))
                         (size (min lispm-ui-menu-icon-size h)))
               (lispm-ui-svg-emacs-image svg icon (lispm-ui-menu--label-x)
                                         (+ top (/ (- h size) 2)) size size))
             (lispm-ui-svg-content svg label (+ (lispm-ui-menu--label-x) icons) top h ink face)
             (cond ((plist-get item :submenu)
                    (lispm-ui-svg-arrow svg (- width 10) (+ top (/ (- h 7) 2)) 4 'right ink))
                   (key
                    (lispm-ui-svg-content
                     svg (propertize key 'face `(:foreground ,ink))
                     (- width (lispm-ui-menu--key-margin) (lispm-ui-menu--label-width key))
                     top h ink face)))))))
     items)
    svg))

(defun lispm-ui-genera--svg-alert-icon (svg icon x y)
  "Draw a 1-bit monochrome Genera notification glyph for ICON at X, Y on SVG."
  (let ((s 32))
    (lispm-ui-svg-paint svg x y s s "#FFFFFF")
    (lispm-ui-svg-outline svg x y s s "#000000")
    (lispm-ui-svg-outline svg (+ x 2) (+ y 2) (- s 4) (- s 4) "#000000")
    (svg-text svg (pcase icon ('stop "ABORT") ('caution "WARN") (_ "LISP"))
              :x (+ x 16) :y (+ y 19) :text-anchor "middle" :fill "#000000"
              :font-family "monospace" :font-size 8 :font-weight "bold")))

(cl-defmethod lispm-ui-alert-layout (message detail buttons
                                             &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Lay a 1-bit Genera notification box of MESSAGE, DETAIL and BUTTONS out."
  (let* ((w lispm-ui-look-alert-width)
         (border lispm-ui-genera-alert-border)
         (gap 10)
         (caption lispm-ui-title-bar-height)
         (text-width (- w lispm-ui-look-alert-text-x 20))
         (lines (lispm-ui-alert--wrap message text-width 'lispm-ui-title))
         (details (and detail (lispm-ui-alert--wrap detail text-width 'lispm-ui-list)))
         (body (+ border caption 16))
         (text-bottom (+ body (* 16 (length lines))
                         (if details (+ 6 (* 16 (length details))) 0)))
         (top (+ (max text-bottom (+ body 32)) 16))
         (ordered (lispm-ui-look-button-order buttons))
         (widths (mapcar (lambda (button) (lispm-ui-look-push-button-width (car button))) ordered))
         (total (+ (apply #'+ widths) (* gap (max 0 (1- (length ordered))))))
         (x (/ (- w total) 2))
         (placed nil))
    (cl-mapc (lambda (button width)
               (pcase-let ((`(,label ,value ,role) button))
                 (push (list label value role x top width) placed)
                 (setq x (+ x width gap))))
             ordered widths)
    (list :width w
          :height (+ top lispm-ui-button-height 14 border)
          :message lines :detail details
          :buttons (seq-sort-by (lambda (button)
                                  (seq-position buttons (nth 1 button)
                                                (lambda (b value) (equal (nth 1 b) value))))
                                #'< placed))))

(cl-defmethod lispm-ui-draw-alert (palette icon message detail buttons pressed focused
                                           &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return a 1-bit Genera notification dialog of ICON, MESSAGE, DETAIL and BUTTONS."
  (let* ((layout (lispm-ui-alert-layout message detail buttons))
         (w (plist-get layout :width))
         (h (plist-get layout :height))
         (b lispm-ui-genera-alert-border)
         (caption lispm-ui-title-bar-height)
         (svg (svg-create w h))
         (outline (plist-get palette :outline))
         (ground (plist-get palette :content))
         (y (+ b caption 16))
         (title lispm-ui-look-alert-title)
         (header (lispm-ui-genera-draw-caption palette (- w b b) t title 8)))
    (lispm-ui-svg-paint svg 0 0 w h ground)
    (lispm-ui-svg-outline svg 0 0 w h outline)
    (lispm-ui-svg-outline svg 1 1 (- w 2) (- h 2) outline)
    (lispm-ui-svg-outline svg 4 4 (- w 8) (- h 8) outline)
    (dom-set-attribute header 'x b)
    (dom-set-attribute header 'y b)
    (dom-append-child svg header)
    (lispm-ui-genera--svg-alert-icon svg icon (+ b 16) y)
    (lispm-ui-svg-alert-contents svg layout lispm-ui-look-alert-text-x y palette
                                 pressed focused)
    svg))

;;;; 1-bit Controls and Scroll Bars

(cl-defmethod lispm-ui-svg-focus-ring (svg x y width height _radius palette
                                           &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Mark on SVG the control in X, Y, WIDTH, HEIGHT with a 1-bit dotted ring."
  (lispm-ui-svg-dotted svg (+ x 2) (+ y 2) (- width 4) (- height 4)
                       (plist-get palette :outline)))

(cl-defmethod lispm-ui-svg-push-button (svg x y palette label width
                                            &context (lispm-ui-look (lispm-ui-genera-look genera))
                                            &key state default focused font)
  "Draw on SVG at X, Y a 1-bit Genera command button WIDTH pixels wide."
  (let* ((h lispm-ui-button-height)
         (outline (plist-get palette :outline))
         (pressed (eq state 'pressed))
         (disabled (eq state 'disabled))
         (bg (if pressed outline (plist-get palette :content)))
         (fg (cond (pressed (plist-get palette :content))
                   (disabled (plist-get palette :muted))
                   (t outline)))
         (font (or font (lispm-ui-svg-font))))
    (lispm-ui-svg-paint svg x y width h bg)
    (lispm-ui-svg-outline svg x y width h (if disabled fg outline))
    (when (and default (not pressed))
      (lispm-ui-svg-outline svg (1+ x) (1+ y) (- width 2) (- h 2) (if disabled fg outline)))
    (unless (or pressed disabled)
      (lispm-ui-svg-paint svg (+ x 2) (- (+ y h) 2) (- width 2) 2 outline)
      (lispm-ui-svg-paint svg (- (+ x width) 2) (+ y 2) 2 (- h 2) outline))
    (when focused
      (lispm-ui-svg-dotted svg (+ x 3) (+ y 3) (- width 6) (- h 6) fg))
    (lispm-ui-svg-label svg label (+ x (/ width 2.0)) (+ y 14) fg font)))

(cl-defmethod lispm-ui-svg-bevel-button (svg x y palette width height
                                             &context (lispm-ui-look (lispm-ui-genera-look genera))
                                             &key state label face)
  "Draw on SVG at X, Y a 1-bit Genera button WIDTH by HEIGHT pixels."
  (let* ((face (or face 'lispm-ui-list))
         (outline (plist-get palette :outline))
         (pressed (eq state 'pressed))
         (disabled (eq state 'disabled))
         (bg (if pressed outline (plist-get palette :content)))
         (fg (cond (pressed (plist-get palette :content))
                   (disabled (plist-get palette :muted))
                   (t outline))))
    (lispm-ui-svg-paint svg x y width height bg)
    (lispm-ui-svg-outline svg x y width height (if disabled fg outline))
    (unless (or pressed disabled)
      (lispm-ui-svg-paint svg (1+ x) (+ y height -1) (1- width) 1 outline)
      (lispm-ui-svg-paint svg (+ x width -1) (1+ y) 1 (1- height) outline))
    (when label
      (lispm-ui-svg-content
       svg (lispm-ui-genera-ink-label label fg)
       (+ x (/ (- width (lispm-ui-text-width label face)) 2)) y height
       fg face))))

(cl-defmethod lispm-ui-draw-group-side (palette height
                                                &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return a side of a 1-bit Genera group box: a 1px black line and pane."
  (let ((svg (svg-create 2 height)))
    (lispm-ui-svg-paint svg 0 0 1 height (plist-get palette :outline))
    (lispm-ui-svg-paint svg 1 0 1 height (plist-get palette :content))
    svg))

(cl-defmethod lispm-ui-draw-check-box (palette on
                                               &context (lispm-ui-look (lispm-ui-genera-look genera))
                                               &key state focused pad)
  "Return a 1-bit Genera check box: filled black square when ON."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (svg (svg-create (+ 14 (* 2 pad)) (+ 14 (* 2 pad))))
         (x pad)
         (y (+ pad 1))
         (ink (if (eq state 'disabled) (plist-get palette :muted) (plist-get palette :outline))))
    (when focused
      (lispm-ui-svg-dotted svg (- x 2) (- y 2) 17 17 ink))
    (lispm-ui-svg-paint svg x y 13 13 ink)
    (lispm-ui-svg-paint svg (1+ x) (1+ y) 11 11 (plist-get palette :content))
    (when on
      (lispm-ui-svg-paint svg (+ x 3) (+ y 3) 7 7 ink))
    svg))

(cl-defmethod lispm-ui-draw-radio (palette on
                                           &context (lispm-ui-look (lispm-ui-genera-look genera))
                                           &key state focused pad)
  "Return a 1-bit Genera option circle: black dot when ON."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (size (+ 12 (* 2 pad)))
         (middle (/ size 2.0))
         (svg (svg-create size size))
         (ink (if (eq state 'disabled) (plist-get palette :muted) (plist-get palette :outline))))
    (when focused
      (svg-circle svg middle middle 7 :fill "none" :stroke ink
                  :stroke-width 1 :stroke-dasharray "1,1"))
    (svg-circle svg middle middle 5.5 :stroke ink :stroke-width 1
                :fill (plist-get palette :content))
    (when on
      (svg-circle svg middle middle 3.0 :fill ink))
    svg))

(cl-defmethod lispm-ui-draw-triangle (palette open
                                              &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return a 1-bit Genera tree disclosure box, twelve pixels square."
  (let ((svg (svg-create 12 12))
        (ink (plist-get palette :outline)))
    (lispm-ui-svg-paint svg 1 1 9 9 (plist-get palette :content))
    (lispm-ui-svg-outline svg 1 1 9 9 ink)
    (lispm-ui-svg-paint svg 3 5 5 1 ink)
    (unless open
      (lispm-ui-svg-paint svg 5 3 1 5 ink))
    svg))

(cl-defmethod lispm-ui-draw-list-header (palette columns
                                                 &context (lispm-ui-look (lispm-ui-genera-look genera))
                                                 &optional label-x)
  "Return a 1-bit Genera list column header row in PALETTE."
  (let* ((h lispm-ui-list-header-height)
         (width (+ 16 (apply #'+ (mapcar #'cadr columns))))
         (svg (svg-create width h))
         (outline (plist-get palette :outline))
         (content (plist-get palette :content))
         (x 0))
    (lispm-ui-svg-paint svg 0 0 width h content)
    (lispm-ui-svg-paint svg 0 0 width 1 outline)
    (lispm-ui-svg-paint svg 0 (1- h) width 1 outline)
    (pcase-dolist (`(,label ,w ,sorted ,x-in) (append columns '((nil 16 nil))))
      (when (> x 0)
        (lispm-ui-svg-paint svg x 0 1 h outline))
      (when sorted
        (lispm-ui-svg-paint svg x (- h 2) w 2 outline))
      (when label
        (let ((styled (copy-sequence label)))
          (when sorted
            (add-face-text-property 0 (length styled) '(:weight bold) nil styled))
          (lispm-ui-svg-content svg styled (+ x (or x-in label-x 8)) 0 h
                                outline 'lispm-ui-list)))
      (setq x (+ x w)))
    (lispm-ui-svg-arrow svg (- width 12) 8 4 'down outline)
    svg))

(defun lispm-ui-genera--svg-hatch (svg x y width height color)
  "Draw Genera's 1-bit 45-degree hatch in X, Y, WIDTH, HEIGHT, COLOR."
  (let ((step 3)
        (limit (+ width height)))
    (lispm-ui-svg-outline svg x y width height color)
    (let ((d 2))
      (while (< d limit)
        (let ((x1 (+ x (max 1 (- d height -1))))
              (y1 (+ y (min (1- height) d)))
              (x2 (+ x (min (1- width) d)))
              (y2 (+ y (max 1 (- d width -1)))))
          (when (and (< x1 (+ x width)) (< y2 (+ y height)))
            (svg-line svg x1 y1 x2 y2 :stroke color :stroke-width 1)))
        (setq d (+ d step))))))

(cl-defmethod lispm-ui-scroll-layout (height &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Lay a Genera 1-bit scroll bar HEIGHT pixels tall out."
  (let ((b lispm-ui-genera-scroll-button))
    (list :track b :track-length (max 0 (- height b b)) :up 0 :down (- height b) :arrow b)))

(cl-defmethod lispm-ui-scroll-thumb (height start end min max
                                            &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return the thumb of a Genera 1-bit scroll bar HEIGHT pixels tall."
  (let* ((layout (lispm-ui-scroll-layout height))
         (track (plist-get layout :track-length))
         (size (- max min))
         (shown (- end start)))
    (when (and (> size 0) (> track 32) (or (> start min) (< end max)))
      (let* ((length (max 16 (min track (round (* track (/ (float shown) size))))))
             (fraction (/ (float (- start min)) (max 1 (- size shown)))))
        (cons (+ (plist-get layout :track) (round (* (- track length) (min 1.0 fraction))))
              length)))))

(cl-defmethod lispm-ui-draw-scroll-bar (palette height thumb active
                                                &context (lispm-ui-look (lispm-ui-genera-look genera)))
  "Return a Genera 1-bit scroll bar HEIGHT pixels tall, in PALETTE."
  (let* ((w lispm-ui-scroll-width)
         (svg (svg-create w height))
         (layout (lispm-ui-scroll-layout height))
         (outline (plist-get palette :outline))
         (ink (if (and active thumb) outline (plist-get palette :muted)))
         (btn lispm-ui-genera-scroll-button))
    (lispm-ui-svg-paint svg 0 0 w height (plist-get palette :content))
    (lispm-ui-svg-outline svg 0 0 w height outline)
    (dolist (y (list (plist-get layout :up) (plist-get layout :down)))
      (lispm-ui-svg-outline svg 0 y w btn outline)
      (lispm-ui-svg-outline svg 3 (+ y 3) (- w 6) (- btn 6) ink))
    (when thumb
      (lispm-ui-genera--svg-hatch svg 1 (car thumb) (- w 2) (cdr thumb) ink))
    svg))

(provide 'lispm-ui-look-genera)
;;; lispm-ui-look-genera.el ends here
