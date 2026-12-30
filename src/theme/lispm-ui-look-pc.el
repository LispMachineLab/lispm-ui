;;; lispm-ui-look-pc.el --- PC family looks: Windows 3.2 and OS/2 2.0  -*- lexical-binding: t; -*-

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

;; The `pc' look family and its two built-in looks: Windows 3.2 (`win3')
;; and OS/2 2.0 Workplace Shell (`os2').  Draws PC-style controls, menus,
;; message boxes, group boxes, list headers and scroll bars for LispM UI.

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

;;;; Shared constants and definitions

(defconst lispm-ui-pc-win3-button-width 18
  "Width in pixels of a Windows 3.2 caption button and control-menu box.")

(defconst lispm-ui-pc-os2-button-width 18
  "Width in pixels of an OS/2 2.0 title bar button.")

(defconst lispm-ui-pc-alert-border 4
  "Depth in pixels of a PC message box's border, inside its outline.")

(defconst lispm-ui-pc-scroll-button 16
  "Height in pixels of a PC scroll bar's arrow button, its outline included.")

(lispm-ui-look-define
 'win3
 :title "Windows 3.2"
 :description "Windows 3.2's look: navy captions, the control-menu box, sizing borders"
 :system-families '("Microsoft Sans Serif" "MS Sans Serif" "Arial" "Helvetica")
 :list-families '("Microsoft Sans Serif" "MS Sans Serif" "Arial" "Helvetica")
 :family 'pc
 :palette (alist-get 'win3 lispm-ui-look-palettes)
 :metrics `(:box-width ,(1+ lispm-ui-pc-win3-button-width)
            :bevels (:raised ((:outline :light) (:outline :shadow))
                     :pushed ((:outline :shadow) (:outline))
                     :button ((:light) (:shadow :shadow))
                     :button-pushed ((:shadow) ())
                     :tab ((:outline) (:outline))
                     :dialog ((:outline) (:outline)))
            :button-cut t :button-focus 3 :popup-focus-outset 0
            :alert-gap 10 :alert-bottom 14
            :dialog-ground :border :dialog-inset 3 :dialog-body :content
            :strip-lines (:outline) :strip-ink :outline :tree-box :shadow
            :group-side (:text :content)
            :radio-dot 2.5 :child-frame-border :outline
            :dividers (:border :outline :outline)
            :menu-inset 0 :menu-separator (1 :menu-text)))

(lispm-ui-look-define
 'os2
 :title "OS/2 2.0"
 :description "OS/2 2.0's Workplace Shell: teal title bars, pale yellow borders"
 :system-families '("Helvetica" "Helv" "Arial")
 :list-families '("Helvetica" "Helv" "Arial")
 :family 'pc
 :palette (alist-get 'os2 lispm-ui-look-palettes)
 :metrics `(:box-width ,lispm-ui-pc-os2-button-width :system-icon t
            :bevels (:raised ((:light) (:shadow))
                     :pushed ((:shadow) (:light))
                     :button ((:light :light) (:shadow :shadow))
                     :button-pushed ((:shadow :shadow) (:light))
                     :tab ((:light) (:shadow))
                     :dialog ((:light) (:shadow))
                     :menu ((:light) (:shadow)))
            :button-focus 4 :popup-focus-outset 0
            :alert-gap 8 :alert-bottom 12
            :dialog-ground :border-inactive :dialog-inset 0 :dialog-body :chrome
            :strip-lines (:shadow :light) :strip-ink :text :tree-box :text
            :group-side (:shadow :light)
            :radio-sunk t :radio-dot 2 :child-frame-border :shadow
            :dividers (:border-inactive :shadow :light)
            :menu-inset 2 :menu-separator (3 :shadow :light) :submenu-button t))

;;;; Colours and bevels

(defun lispm-ui-pc-shadow (palette)
  "Return the shadow of PALETTE's raised parts: Windows' and OS/2's dark grey."
  (or (plist-get palette :shade) (plist-get palette :outline)))

(defun lispm-ui-pc-color (palette key)
  "Return the colour KEY of PALETTE; `:shadow' is `lispm-ui-pc-shadow'."
  (if (eq key :shadow) (lispm-ui-pc-shadow palette) (plist-get palette key)))

(defun lispm-ui-pc-colors (palette keys)
  "Return the colours of PALETTE that KEYS name, see `lispm-ui-pc-color'."
  (mapcar (lambda (key) (lispm-ui-pc-color palette key)) keys))

(defun lispm-ui-pc-svg-bevel (svg x y width height palette bevel)
  "Frame the WIDTH by HEIGHT rectangle at X, Y of SVG in BEVEL, in PALETTE."
  (pcase-let ((`(,lit ,shaded) (plist-get (lispm-ui-look-metric :bevels) bevel)))
    (lispm-ui-svg-edges svg x y width height
                        (lispm-ui-pc-colors palette lit)
                        (lispm-ui-pc-colors palette shaded))))

(defun lispm-ui-pc-svg-raise (svg x y width height palette &optional bevel)
  "Draw on SVG the WIDTH by HEIGHT rectangle at X, Y in PALETTE's chrome,
framed in BEVEL (default `:raised')."
  (lispm-ui-svg-paint svg x y width height (plist-get palette :chrome))
  (lispm-ui-pc-svg-bevel svg x y width height palette (or bevel :raised)))

(defun lispm-ui-pc-caption-colors (palette active)
  "Return (GROUND . TEXT) for a PC title bar in PALETTE, ACTIVE or not."
  (if active
      (cons (plist-get palette :title) (plist-get palette :title-text))
    (cons (plist-get palette :title-inactive) (plist-get palette :title-inactive-text))))

;;;; PC family generics for captions, menus, and alert icons

(cl-defgeneric lispm-ui-pc-draw-caption (palette width &optional active label label-x)
  "Return an SVG of a PC caption stretch WIDTH pixels wide, in PALETTE.")

(cl-defgeneric lispm-ui-pc-draw-system-box (palette &optional pressed icon)
  "Return an SVG of a PC system menu box in PALETTE.")

(cl-defgeneric lispm-ui-pc-menu-label (label ink)
  "Return a PC menu item's LABEL coloured in INK."
  (let ((copy (copy-sequence label)))
    (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
    copy))

(cl-defgeneric lispm-ui-pc-svg-alert-icon (svg icon x y)
  "Draw the PC look's message box ICON on SVG at X, Y (32x32).")

;;;; Title layout

(cl-defmethod lispm-ui-title-layout (width title-width
                                           &context (lispm-ui-look (lispm-ui-look-family pc))
                                           &optional controls margins)
  "Lay a PC title bar WIDTH pixels wide out for a title TITLE-WIDTH wide."
  (pcase-let* ((`(,close ,zoom ,collapse) (or controls '(on on on)))
               (b (lispm-ui-look-metric :box-width))
               (`(,lead . ,trail) (or margins '(0 . 0)))
               (lead (lispm-ui-look-box-margin lead))
               (trail (lispm-ui-look-box-margin trail))
               (start (+ lead (if close b 0)))
               (end (- width trail (if zoom b 0) (if collapse b 0)))
               (title (max 0 (min title-width (- end start 8))))
               (label-x (+ start (max 4 (/ (- end start title) 2)))))
    (list :start start :end end :title title :label-x label-x :margins (cons lead trail)
          :ridges nil)))

(cl-defmethod lispm-ui-draw-title-bar (palette width title
                                               &context (lispm-ui-look (lispm-ui-look-family pc))
                                               &optional active)
  "Return a PC caption bar WIDTH pixels wide reading TITLE, in PALETTE."
  (let* ((active (if (null active) t active))
         (face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
         (tw (lispm-ui-text-width title face))
         (layout (lispm-ui-title-layout width tw '(nil nil nil) '(0 . 0)))
         (fitted (lispm-ui-text-fit title (plist-get layout :title) face)))
    (lispm-ui-pc-draw-caption palette width active fitted (plist-get layout :label-x))))

(cl-defmethod lispm-ui-draw-tab-edge (palette width
                                              &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Return the pane's edge WIDTH pixels wide beside PC tabs."
  (let* ((h lispm-ui-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (plist-get palette :light))
    (lispm-ui-svg-paint svg 0 (1+ h) width 2 (plist-get palette :content))
    svg))

;;;; Menus

(cl-defmethod lispm-ui-draw-menu (palette items width highlight
                                          &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Return a PC menu of ITEMS WIDTH pixels wide, in PALETTE."
  (pcase-let* ((`(,tops . ,height) (lispm-ui-menu--rows items))
               (svg (svg-create width height))
               (icons (lispm-ui-menu--icon-room items))
               (shadow (lispm-ui-pc-shadow palette))
               (inset (lispm-ui-look-metric :menu-inset))
               (`(,line-inset . ,lines) (lispm-ui-look-metric :menu-separator)))
    (lispm-ui-svg-paint svg 0 0 width height (plist-get palette :menu))
    (lispm-ui-pc-svg-bevel svg 0 0 width height palette :menu)
    (seq-do-indexed
     (lambda (item index)
       (let ((top (nth index tops)))
         (if (lispm-ui-menu--separator-p item)
             (seq-do-indexed (lambda (color i)
                               (lispm-ui-svg-paint
                                svg line-inset
                                (+ top (/ lispm-ui-menu-separator-height 2) (- 1 (length lines)) i)
                                (- width line-inset line-inset) 1 color))
                             (lispm-ui-pc-colors palette lines))
           (let* ((h (lispm-ui-menu--item-height))
                  (lit (eql index highlight))
                  (enabled (lispm-ui-menu--enabled-p item))
                  (ink (cond (lit (plist-get palette :highlight-text))
                             (enabled (plist-get palette :menu-text))
                             (t shadow)))
                  (face (lispm-ui-menu--face (or lit enabled)))
                  (key (and (not (plist-get item :submenu)) (lispm-ui-menu--key item))))
             (when lit
               (lispm-ui-svg-paint svg inset top (- width inset inset) h
                                   (plist-get palette :highlight)))
             (when (plist-get item :checked)
               (lispm-ui-svg-content svg (propertize "✓" 'face `(:foreground ,ink))
                                     (if lispm-ui-menu-small 3 5) top h ink face))
             (when-let* ((icon (plist-get item :icon))
                         (size (min lispm-ui-menu-icon-size h)))
               (lispm-ui-svg-emacs-image svg icon (lispm-ui-menu--label-x)
                                         (+ top (/ (- h size) 2)) size size))
             (lispm-ui-svg-content svg (lispm-ui-pc-menu-label (plist-get item :label) ink)
                                   (+ (lispm-ui-menu--label-x) icons) top h ink face)
             (cond ((and (plist-get item :submenu) (lispm-ui-look-metric :submenu-button))
                    (let ((s (- h 4)))
                      (lispm-ui-pc-svg-raise svg (- width s 4) (+ top 2) s s palette)
                      (lispm-ui-svg-arrow svg (- width s -1) (+ top 2 (/ (- s 7) 2)) 4 'right
                                          (plist-get palette :text))))
                   ((plist-get item :submenu)
                    (lispm-ui-svg-arrow svg (- width 10) (+ top (/ (- h 7) 2)) 4 'right ink))
                   (key
                    (lispm-ui-svg-content
                     svg (propertize key 'face `(:foreground ,ink))
                     (- width (lispm-ui-menu--key-margin) (lispm-ui-menu--label-width key))
                     top h ink face)))))))
     items)
    svg))

;;;; Message boxes

(cl-defmethod lispm-ui-alert-layout (message detail buttons
                                             &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Lay a PC message box of MESSAGE, DETAIL and BUTTONS out."
  (let* ((w lispm-ui-look-alert-width)
         (border lispm-ui-pc-alert-border)
         (gap (lispm-ui-look-metric :alert-gap))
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
          :height (+ top lispm-ui-button-height (lispm-ui-look-metric :alert-bottom) border)
          :message lines :detail details
          :buttons (seq-sort-by (lambda (button)
                                  (seq-position buttons (nth 1 button)
                                                (lambda (b value) (equal (nth 1 b) value))))
                                #'< placed))))

(cl-defmethod lispm-ui-draw-alert (palette icon message detail buttons pressed focused
                                           &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Return a PC message box of ICON, MESSAGE, DETAIL and BUTTONS."
  (let* ((layout (lispm-ui-alert-layout message detail buttons))
         (w (plist-get layout :width))
         (h (plist-get layout :height))
         (b lispm-ui-pc-alert-border)
         (box (lispm-ui-look-metric :box-width))
         (inset (lispm-ui-look-metric :dialog-inset))
         (caption lispm-ui-title-bar-height)
         (svg (svg-create w h))
         (y (+ b caption 16))
         (title lispm-ui-look-alert-title))
    (lispm-ui-svg-paint svg 0 0 w h (plist-get palette (lispm-ui-look-metric :dialog-ground)))
    (lispm-ui-pc-svg-bevel svg inset inset (- w inset inset) (- h inset inset) palette :dialog)
    (lispm-ui-svg-paint svg b (+ b caption) (- w b b) (- h b b caption)
                        (lispm-ui-pc-color palette (lispm-ui-look-metric :dialog-body)))
    (dolist (part (list (cons b (lispm-ui-pc-draw-system-box palette))
                        (cons (+ b box)
                              (lispm-ui-pc-draw-caption
                               palette (- w b b box) t title
                               (/ (- (- w b b box)
                                     (lispm-ui-text-width title 'lispm-ui-title))
                                  2)))))
      (dom-set-attribute (cdr part) 'x (car part))
      (dom-set-attribute (cdr part) 'y b)
      (dom-append-child svg (cdr part)))
    (lispm-ui-pc-svg-alert-icon svg icon (+ b 16) y)
    (lispm-ui-svg-alert-contents svg layout lispm-ui-look-alert-text-x y palette
                                 pressed focused)
    svg))

;;;; PC family controls

(cl-defmethod lispm-ui-svg-focus-ring (svg x y width height _radius palette
                                           &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Draw a PC dotted keyboard focus rectangle inside X, Y, WIDTH, HEIGHT."
  (lispm-ui-svg-dotted svg (+ x 3) (+ y 3) (- width 6) (- height 6)
                       (plist-get palette :text)))

(cl-defmethod lispm-ui-svg-push-button (svg x y palette label width
                                            &context (lispm-ui-look (lispm-ui-look-family pc))
                                            &key state default focused font)
  "Draw on SVG at X, Y a PC push button WIDTH pixels wide."
  (let* ((h lispm-ui-button-height)
         (outline (plist-get palette :outline))
         (shadow (lispm-ui-pc-shadow palette))
         (pressed (eq state 'pressed))
         (in (if default 2 1))
         (shift (if pressed 1 0))
         (inset (lispm-ui-look-metric :button-focus)))
    (if (lispm-ui-look-metric :button-cut)
        (progn
          (lispm-ui-svg-paint svg (1+ x) y (- width 2) h outline)
          (lispm-ui-svg-paint svg x (1+ y) width (- h 2) outline)
          (when default
            (lispm-ui-svg-outline svg (1+ x) (1+ y) (- width 2) (- h 2) outline)))
      (lispm-ui-svg-paint svg x y width h outline))
    (lispm-ui-pc-svg-raise svg (+ x in) (+ y in) (- width in in) (- h in in) palette
                           (if pressed :button-pushed :button))
    (let ((font (or font (lispm-ui-svg-font))))
      (lispm-ui-svg-label svg label (+ x (/ width 2.0) shift) (+ y 14 shift)
                          (if (eq state 'disabled) shadow (plist-get palette :text))
                          font)
      (when focused
        (let ((text (min (- width 8) (+ 6 (string-pixel-width
                                           (propertize label 'face 'lispm-ui-title))))))
          (lispm-ui-svg-dotted svg (+ x (/ (- width text) 2) shift) (+ y inset shift)
                               text (- h inset inset) (plist-get palette :text)))))))

(cl-defmethod lispm-ui-svg-popup-frame (svg x y palette width state focused
                                            &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Draw a PC pop-up frame on SVG at X, Y in PALETTE.
The frame spans WIDTH pixels.  STATE sets the bevel and label colour.
When FOCUSED, ring the label area at LISPM-UI-LOOK's focus inset."
  (let ((inset (lispm-ui-look-metric :button-focus))
        (ink (plist-get palette :text))
        (shadow (lispm-ui-pc-shadow palette))
        (disabled (eq state 'disabled)))
    (lispm-ui-svg-push-button svg x y palette "" width :state state)
    ;; The label starts at 10.  Leave the last 24 pixels for the divider
    ;; and arrows, even when the menu is wider than the selected label.
    (when (and focused (not disabled) (> width 30))
      (lispm-ui-svg-dotted svg (+ x 6) (+ y inset) (- width 30)
                           (- lispm-ui-button-height inset inset) ink))
    (list :label (if disabled shadow ink) :shade shadow)))

(cl-defmethod lispm-ui-svg-bevel-button (svg x y palette width height
                                             &context (lispm-ui-look (lispm-ui-look-family pc))
                                             &key state label face)
  "Draw on SVG at X, Y a PC toolbar button WIDTH by HEIGHT pixels."
  (let* ((face (or face 'lispm-ui-list))
         (pressed (eq state 'pressed))
         (shift (if pressed 1 0)))
    (lispm-ui-pc-svg-raise svg x y width height palette (and pressed :pushed))
    (when label
      (let ((ink (if (eq state 'disabled) (lispm-ui-pc-shadow palette) (plist-get palette :text))))
        (lispm-ui-svg-content
         svg (if (eq state 'disabled)
                 (let ((copy (copy-sequence label)))
                   (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
                   copy)
               label)
         (+ x shift (/ (- width (lispm-ui-text-width label face)) 2)) (+ y shift) height
         ink face)))))

(cl-defmethod lispm-ui-draw-group-side (palette height
                                                &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Return a side of a PC group box: the lines of the look's `:group-side'."
  (pcase-let ((svg (svg-create 2 height))
              (`(,line ,pane) (lispm-ui-pc-colors palette (lispm-ui-look-metric :group-side))))
    (lispm-ui-svg-paint svg 0 0 1 height line)
    (lispm-ui-svg-paint svg 1 0 1 height pane)
    svg))

(cl-defmethod lispm-ui-draw-radio (palette on
                                           &context (lispm-ui-look (lispm-ui-look-family pc))
                                           &key state focused pad)
  "Return a PC option button in PALETTE."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (size (+ 12 (* 2 pad)))
         (middle (/ size 2.0))
         (svg (svg-create size size))
         (sunk (lispm-ui-look-metric :radio-sunk))
         (ink (if (eq state 'disabled) (lispm-ui-pc-shadow palette) (plist-get palette :outline))))
    (when focused
      (svg-circle svg middle middle 7 :fill "none" :stroke (plist-get palette :text)
                  :stroke-width 1 :stroke-dasharray "1,1"))
    (svg-circle svg middle middle 5.5 :stroke (if sunk (lispm-ui-pc-shadow palette) ink)
                :stroke-width 1
                :fill (if (eq state 'pressed)
                          (plist-get palette :chrome)
                        (plist-get palette :content)))
    (when sunk
      (svg-circle svg middle middle 4.5 :stroke ink :stroke-width 1 :fill "none"))
    (when on
      (svg-circle svg middle middle (lispm-ui-look-metric :radio-dot) :fill ink))
    svg))

(cl-defmethod lispm-ui-draw-triangle (palette open
                                              &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Return a PC tree disclosure box in PALETTE, twelve pixels square."
  (let ((svg (svg-create 12 12))
        (ink (plist-get palette :text)))
    (lispm-ui-svg-paint svg 1 1 9 9 (plist-get palette :content))
    (lispm-ui-svg-outline svg 1 1 9 9 (lispm-ui-pc-color palette (lispm-ui-look-metric :tree-box)))
    (lispm-ui-svg-paint svg 3 5 5 1 ink)
    (unless open
      (lispm-ui-svg-paint svg 5 3 1 5 ink))
    svg))

(defun lispm-ui-pc--scroll-layout (height arrow)
  "Lay out a PC scroll bar HEIGHT pixels tall with an ARROW at each end."
  (list :track arrow :track-length (max 0 (- height arrow arrow))
        :up 0 :down (- height arrow) :arrow arrow))

(cl-defmethod lispm-ui-scroll-layout (height &context (lispm-ui-look (lispm-ui-look-family pc)))
  "Lay out a PC scroll bar HEIGHT pixels tall with arrows at either end."
  (lispm-ui-pc--scroll-layout height lispm-ui-pc-scroll-button))

;;;; Windows 3.2 (`win3') specifics

(cl-defmethod lispm-ui-pc-draw-caption (palette width &context (lispm-ui-look (eql win3))
                                                &optional active label label-x)
  "Return an SVG of a Windows 3.2 caption stretch WIDTH pixels wide."
  (pcase-let* ((h lispm-ui-title-bar-height)
               (svg (svg-create width h))
               (`(,ground . ,ink) (lispm-ui-pc-caption-colors palette active)))
    (lispm-ui-svg-paint svg 0 0 width (1- h) ground)
    (lispm-ui-svg-paint svg 0 (1- h) width 1 (plist-get palette :outline))
    (when label
      (let ((copy (copy-sequence label)))
        (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
        (lispm-ui-svg-content
         svg copy label-x 0 (1- h) ink
         (if active 'lispm-ui-title 'lispm-ui-title-inactive))))
    svg))

(cl-defmethod lispm-ui-pc-draw-system-box (palette &context (lispm-ui-look (eql win3))
                                                   &optional pressed _icon)
  "Return an SVG of Windows 3.2's control-menu box."
  (let* ((w lispm-ui-pc-win3-button-width)
         (h lispm-ui-title-bar-height)
         (svg (svg-create (1+ w) h))
         (y (/ (- h 4) 2))
         (outline (plist-get palette :outline))
         (shadow (lispm-ui-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 w (1- h) (if pressed shadow (plist-get palette :chrome)))
    (lispm-ui-svg-paint svg w 0 1 h outline)
    (lispm-ui-svg-paint svg 0 (1- h) w 1 outline)
    (lispm-ui-svg-paint svg 3 (+ y 3) 13 1 (if pressed (plist-get palette :chrome) shadow))
    (lispm-ui-svg-paint svg 15 (1+ y) 1 3 (if pressed (plist-get palette :chrome) shadow))
    (lispm-ui-svg-paint svg 2 y 13 3 outline)
    (lispm-ui-svg-paint svg 3 (1+ y) 11 1 (plist-get palette :light))
    svg))

(cl-defmethod lispm-ui-pc-menu-label (label ink &context (lispm-ui-look (eql win3)))
  "Return a Windows 3.2 menu item's LABEL in INK alone."
  (propertize label 'face `(:foreground ,ink)))

(cl-defmethod lispm-ui-pc-svg-alert-icon (svg icon x y &context (lispm-ui-look (eql win3)))
  "Draw Windows 3.2's message box ICON on SVG at X, Y."
  (pcase icon
    ('stop
     (svg-polygon svg (mapcar (pcase-lambda (`(,dx . ,dy)) (cons (+ x dx) (+ y dy)))
                              '((9.5 . 0.5) (22.5 . 0.5) (31.5 . 9.5) (31.5 . 22.5)
                                (22.5 . 31.5) (9.5 . 31.5) (0.5 . 22.5) (0.5 . 9.5)))
                  :fill "#FF0000" :stroke "#000000" :stroke-width 1)
     (svg-polygon svg (mapcar (pcase-lambda (`(,dx . ,dy)) (cons (+ x dx) (+ y dy)))
                              '((10.5 . 2.5) (21.5 . 2.5) (29.5 . 10.5) (29.5 . 21.5)
                                (21.5 . 29.5) (10.5 . 29.5) (2.5 . 21.5) (2.5 . 10.5)))
                  :fill "none" :stroke "#FFFFFF" :stroke-width 1)
     (svg-text svg "STOP" :x (+ x 16) :y (+ y 20) :text-anchor "middle" :fill "#FFFFFF"
               :font-family "Arial, Helvetica, sans-serif" :font-size 9 :font-weight "bold"))
    (_
     (svg-path svg `((moveto ((,(+ x 4.5) . ,(+ y 2.5))))
                     (lineto ((,(+ x 27.5) . ,(+ y 2.5)) (,(+ x 30.5) . ,(+ y 5.5))
                              (,(+ x 30.5) . ,(+ y 20.5)) (,(+ x 27.5) . ,(+ y 23.5))
                              (,(+ x 14.5) . ,(+ y 23.5)) (,(+ x 6.5) . ,(+ y 30.5))
                              (,(+ x 8.5) . ,(+ y 23.5)) (,(+ x 4.5) . ,(+ y 23.5))
                              (,(+ x 1.5) . ,(+ y 20.5)) (,(+ x 1.5) . ,(+ y 5.5))))
                     (closepath))
               :fill "#FFFFFF" :stroke "#000000" :stroke-width 1)
     (svg-text svg (if (eq icon 'note) "i" "!") :x (+ x 16) :y (+ y 20) :text-anchor "middle"
               :fill (if (eq icon 'note) "#0000FF" "#000000")
               :font-family "Times New Roman, Times, serif" :font-size 20 :font-weight "bold"))))

(cl-defmethod lispm-ui-draw-group-edge (palette width
                                                &context (lispm-ui-look (eql win3))
                                                &optional title bottom)
  "Return an edge of Windows 3.2's group box WIDTH pixels wide."
  (let* ((h (if bottom (default-line-height) lispm-ui-group-title-height))
         (y (if bottom 1 (/ h 2)))
         (svg (svg-create width h))
         (ink (plist-get palette :text)))
    (if bottom
        (progn (lispm-ui-svg-paint svg 0 0 1 (1+ y) ink)
               (lispm-ui-svg-paint svg (1- width) 0 1 (1+ y) ink))
      (lispm-ui-svg-paint svg 0 y 1 (- h y) ink)
      (lispm-ui-svg-paint svg (1- width) y 1 (- h y) ink))
    (lispm-ui-svg-paint svg 0 y width 1 ink)
    (when title
      (let ((title-width (lispm-ui-text-width title 'lispm-ui-title)))
        (lispm-ui-svg-paint svg 6 0 (+ title-width 8) h (plist-get palette :content))
        (lispm-ui-svg-content svg title 10 0 h ink 'lispm-ui-title)))
    svg))

(cl-defmethod lispm-ui-draw-tab (palette label width
                                         &context (lispm-ui-look (eql win3))
                                         &key front face close focused)
  "Return a Windows 3.2 tab WIDTH pixels wide reading LABEL."
  (ignore close)
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-ui-tab-height)
         (w width)
         (svg (svg-create w (+ h 3)))
         (pane (plist-get palette :content))
         (light (plist-get palette :light))
         (shadow (lispm-ui-pc-shadow palette))
         (outline (plist-get palette :outline))
         (top (if front 0 2))
         (bottom (if front (+ h 2) (1- h))))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (if front
        (lispm-ui-svg-paint svg 1 (1+ top) (- w 2) (- bottom top) pane)
      (lispm-ui-svg-paint svg 0 h w 1 light)
      (lispm-ui-svg-paint svg 0 (1+ h) w 2 pane))
    (lispm-ui-svg-paint svg 2 top (- w 4) 1 light)
    (lispm-ui-svg-paint svg 1 (1+ top) 1 (- bottom top) light)
    (lispm-ui-svg-paint svg (- w 2) (1+ top) 1 (- bottom top) outline)
    (lispm-ui-svg-paint svg (- w 3) (1+ top) 1 (- bottom top) shadow)
    (when front
      (lispm-ui-svg-paint svg 0 h 1 1 light)
      (lispm-ui-svg-paint svg (1- w) h 1 1 light))
    (lispm-ui-svg-content
     svg label (/ (- w (lispm-ui-text-width label face)) 2) top (- h top)
     (plist-get palette :text) face)
    (when (and focused (> w 9))
      (lispm-ui-svg-dotted svg 4 (+ top 2) (- w 9) (- h top 4)
                           (plist-get palette :text)))
    svg))

(cl-defmethod lispm-ui-draw-check-box (palette on
                                               &context (lispm-ui-look (eql win3))
                                               &key state focused pad)
  "Return Windows 3.2's check box: a square outlined in black, crossed when ON."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (svg (svg-create (+ 14 (* 2 pad)) (+ 14 (* 2 pad))))
         (x pad)
         (y (+ pad 1))
         (ink (if (eq state 'disabled) (lispm-ui-pc-shadow palette) (plist-get palette :outline))))
    (when focused
      (lispm-ui-svg-dotted svg (- x 2) (- y 2) 17 17 (plist-get palette :text)))
    (lispm-ui-svg-paint svg x y 13 13 ink)
    (lispm-ui-svg-paint svg (1+ x) (1+ y) 11 11
                        (if (eq state 'pressed)
                            (plist-get palette :chrome)
                          (plist-get palette :content)))
    (when on
      (svg-line svg (+ x 1.5) (+ y 1.5) (+ x 11.5) (+ y 11.5) :stroke ink :stroke-width 1)
      (svg-line svg (+ x 11.5) (+ y 1.5) (+ x 1.5) (+ y 11.5) :stroke ink :stroke-width 1))
    svg))

(cl-defmethod lispm-ui-draw-list-check-box (palette state
                                                    &context (lispm-ui-look (eql win3)))
  "Return a list's twelve-pixel check box in Windows 3.2's form."
  (let ((svg (svg-create 12 12))
        (ink (plist-get palette :outline)))
    (lispm-ui-svg-paint svg 0 0 12 12 ink)
    (lispm-ui-svg-paint svg 1 1 10 10 (plist-get palette :content))
    (pcase state
      ('on (svg-line svg 1.5 1.5 10.5 10.5 :stroke ink :stroke-width 1)
           (svg-line svg 10.5 1.5 1.5 10.5 :stroke ink :stroke-width 1))
      ('mixed (lispm-ui-svg-paint svg 3 5 6 2 ink)))
    svg))

(cl-defmethod lispm-ui-draw-list-header (palette columns
                                                 &context (lispm-ui-look (eql win3))
                                                 &optional label-x)
  "Return a list's column headings as buttons in a row, in PALETTE."
  (let* ((h lispm-ui-list-header-height)
         (width (+ 16 (apply #'+ (mapcar #'cadr columns))))
         (svg (svg-create width h))
         (x 0))
    (pcase-dolist (`(,label ,w ,sorted ,x-in) (append columns '((nil 16 nil))))
      (lispm-ui-svg-bevel-button svg x 0 palette w h :state (and sorted 'pressed))
      (when label
        (lispm-ui-svg-content svg label (+ x (or x-in label-x 8) (if sorted 1 0)) 0 h
                              (plist-get palette :text) 'lispm-ui-list))
      (setq x (+ x w)))
    (lispm-ui-svg-arrow svg (- width 12) 8 4 'down (plist-get palette :text))
    svg))

(cl-defmethod lispm-ui-scroll-layout (height &context (lispm-ui-look (eql win3)))
  "Lay out a Windows scroll bar of HEIGHT pixels.
Keep at least a third for the track.  An arrow needs two rows to
show direction and four for its bevel.  If it cannot fit, the track
fills the bar inside its outline and both arrow targets disappear."
  (let ((arrow (min lispm-ui-pc-scroll-button (/ height 3))))
    (if (>= arrow 6)
        (lispm-ui-pc--scroll-layout height arrow)
      (list :track 1 :track-length (max 0 (- height 2)) :up 0 :down height :arrow 0))))

(cl-defmethod lispm-ui-scroll-thumb (height start end min max
                                            &context (lispm-ui-look (eql win3)))
  "Size and place the thumb in a Windows bar of HEIGHT pixels.
START and END delimit the visible part of the range from MIN to MAX.
With LISPM-UI-LOOK set to Windows, shorten the square thumb if needed
to leave half of the track available for dragging."
  (let* ((layout (lispm-ui-scroll-layout height))
         (track (plist-get layout :track-length))
         (size (- max min))
         (shown (- end start))
         (length (min lispm-ui-scroll-width (/ track 2))))
    (when (and (> size 0) (>= length 3) (or (> start min) (< end max)))
      (let ((fraction (/ (float (- start min)) (max 1 (- size shown)))))
        (cons (+ (plist-get layout :track) (round (* (- track length) (min 1.0 fraction))))
              length)))))

(defun lispm-ui-pc--win3-scroll-button (svg y height palette direction enabled)
  "Draw a Windows scroll arrow button of HEIGHT pixels on SVG at row Y.
Use PALETTE to colour the arrow pointing in DIRECTION, dim unless ENABLED."
  (lispm-ui-pc-svg-raise svg 0 y lispm-ui-scroll-width height palette)
  (let ((size (min 4 (max 0 (- height 4)))))
    (lispm-ui-svg-arrow svg (- (/ lispm-ui-scroll-width 2) size)
                        (+ y (/ (- height size) 2)) size direction
                        (if enabled (plist-get palette :outline) (lispm-ui-pc-shadow palette)))))

(cl-defmethod lispm-ui-draw-scroll-bar (palette height thumb active
                                                &context (lispm-ui-look (eql win3)))
  "Return Windows 3.2's scroll bar HEIGHT pixels tall, in PALETTE."
  (let* ((w lispm-ui-scroll-width)
         (svg (svg-create w height))
         (layout (lispm-ui-scroll-layout height))
         (arrow (plist-get layout :arrow))
         (live (and active thumb)))
    (lispm-ui-svg-paint svg 0 0 w height (plist-get palette :chrome))
    (lispm-ui-svg-outline svg 0 0 w height (plist-get palette :outline))
    (when (> arrow 0)
      (lispm-ui-pc--win3-scroll-button svg (plist-get layout :up) arrow palette 'up live)
      (lispm-ui-pc--win3-scroll-button svg (plist-get layout :down) arrow palette 'down live))
    (when live
      (lispm-ui-pc-svg-bevel svg 0 (car thumb) w (cdr thumb) palette :raised))
    svg))

;;;; OS/2 2.0 (`os2') specifics

(defun lispm-ui-pc--os2-stipple (svg palette)
  "Define on SVG the stipple of an OS/2 scroll bar track and return its fill."
  (let ((defs (or (car (dom-by-tag svg 'defs))
                  (let ((defs (dom-node 'defs)))
                    (dom-add-child-before svg defs)
                    defs))))
    (dom-append-child
     defs
     (dom-node 'pattern '((id . "stipple") (width . 2) (height . 2)
                          (patternUnits . "userSpaceOnUse"))
               (dom-node 'rect `((width . 2) (height . 2)
                                 (fill . ,(plist-get palette :light))))
               (dom-node 'rect `((width . 1) (height . 1)
                                 (fill . ,(lispm-ui-pc-shadow palette))))
               (dom-node 'rect `((x . 1) (y . 1) (width . 1) (height . 1)
                                 (fill . ,(lispm-ui-pc-shadow palette))))))
    "url(#stipple)"))

(cl-defmethod lispm-ui-pc-draw-caption (palette width &context (lispm-ui-look (eql os2))
                                                &optional active label label-x)
  "Return an SVG of an OS/2 2.0 title bar stretch WIDTH pixels wide."
  (pcase-let* ((h lispm-ui-title-bar-height)
               (svg (svg-create width h))
               (`(,ground . ,ink) (lispm-ui-pc-caption-colors palette active))
               (shadow (lispm-ui-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 width h ground)
    (lispm-ui-svg-paint svg 0 0 width 1 shadow)
    (lispm-ui-svg-paint svg 0 (1- h) width 1 shadow)
    (when label
      (let ((copy (copy-sequence label)))
        (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
        (lispm-ui-svg-content
         svg copy label-x 1 (- h 2) ink
         (if active 'lispm-ui-title 'lispm-ui-title-inactive))))
    svg))

(cl-defmethod lispm-ui-pc-draw-system-box (palette &context (lispm-ui-look (eql os2))
                                                   &optional pressed icon)
  "Return an SVG of OS/2 2.0's system menu button."
  (let* ((w lispm-ui-pc-os2-button-width)
         (h lispm-ui-title-bar-height)
         (svg (svg-create w h))
         (shadow (lispm-ui-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 w h shadow)
    (lispm-ui-pc-svg-raise svg 0 1 w (- h 2) palette (and pressed :pushed))
    (if icon
        (lispm-ui-svg-content svg icon 1 2 (- h 4) (plist-get palette :text) 'lispm-ui-list)
      (lispm-ui-svg-paint svg 4 9 10 2 (plist-get palette :text)))
    svg))

(cl-defmethod lispm-ui-pc-svg-alert-icon (svg icon x y &context (lispm-ui-look (eql os2)))
  "Draw OS/2 2.0's message box ICON on SVG at X, Y."
  (pcase icon
    ('note
     (svg-circle svg (+ x 16) (+ y 16) 14.5 :fill "#0000FF" :stroke "#000080" :stroke-width 1)
     (svg-text svg "i" :x (+ x 16) :y (+ y 24) :text-anchor "middle" :fill "#FFFFFF"
               :font-family "Times New Roman, Times, serif" :font-size 22 :font-weight "bold"))
    ('stop
     (svg-circle svg (+ x 16) (+ y 16) 14.5 :fill "#FF0000" :stroke "#800000" :stroke-width 1)
     (svg-line svg (+ x 10) (+ y 10) (+ x 22) (+ y 22) :stroke "#FFFFFF" :stroke-width 4)
     (svg-line svg (+ x 22) (+ y 10) (+ x 10) (+ y 22) :stroke "#FFFFFF" :stroke-width 4))
    (_
     (svg-polygon svg (list (cons (+ x 16) (+ y 1.5)) (cons (+ x 31) (+ y 29.5))
                            (cons (+ x 1) (+ y 29.5)))
                  :fill "#FFFF00" :stroke "#000000" :stroke-width 1)
     (svg-text svg "!" :x (+ x 16) :y (+ y 26) :text-anchor "middle" :fill "#000000"
               :font-family "Helvetica, Arial, sans-serif" :font-size 18 :font-weight "bold"))))

(cl-defmethod lispm-ui-draw-group-edge (palette width
                                                &context (lispm-ui-look (eql os2))
                                                &optional title bottom)
  "Return a grooved edge of OS/2 2.0's group box WIDTH pixels wide."
  (let* ((h (if bottom (default-line-height) lispm-ui-group-title-height))
         (y (if bottom 1 (/ h 2)))
         (svg (svg-create width h))
         (shadow (lispm-ui-pc-shadow palette))
         (light (plist-get palette :light)))
    (if bottom
        (progn (lispm-ui-svg-paint svg 0 0 1 (1+ y) shadow)
               (lispm-ui-svg-paint svg 1 0 1 y light)
               (lispm-ui-svg-paint svg (- width 2) 0 1 (1+ y) shadow)
               (lispm-ui-svg-paint svg (1- width) 0 1 (+ 2 y) light))
      (lispm-ui-svg-paint svg 0 y 1 (- h y) shadow)
      (lispm-ui-svg-paint svg 1 (1+ y) 1 (- h y 1) light)
      (lispm-ui-svg-paint svg (- width 2) y 1 (- h y) shadow)
      (lispm-ui-svg-paint svg (1- width) y 1 (- h y) light))
    (lispm-ui-svg-paint svg 0 y (1- width) 1 shadow)
    (lispm-ui-svg-paint svg 1 (1+ y) (1- width) 1 light)
    (when title
      (let ((title-width (lispm-ui-text-width title 'lispm-ui-title)))
        (lispm-ui-svg-paint svg 6 0 (+ title-width 8) h (plist-get palette :content))
        (lispm-ui-svg-content svg title 10 0 h (plist-get palette :text) 'lispm-ui-title)))
    svg))

(cl-defmethod lispm-ui-draw-tab (palette label width
                                         &context (lispm-ui-look (eql os2))
                                         &key front face close focused)
  "Return an OS/2 2.0 notebook tab WIDTH pixels wide reading LABEL."
  (ignore close focused)
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-ui-tab-height)
         (w width)
         (svg (svg-create w (+ h 3)))
         (page (plist-get palette :content))
         (light (plist-get palette :light))
         (shadow (lispm-ui-pc-shadow palette))
         (top (if front 0 2))
         (bottom (if front (+ h 2) (1- h))))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (unless front
      (lispm-ui-svg-paint svg 0 h w 1 light)
      (lispm-ui-svg-paint svg 0 (1+ h) w 2 page))
    (lispm-ui-svg-paint svg 1 (1+ top) (- w 2) (- bottom top)
                        (if front page (plist-get palette :chrome)))
    (lispm-ui-svg-paint svg 3 top (- w 6) 1 light)
    (lispm-ui-svg-paint svg 2 (1+ top) 1 1 light)
    (lispm-ui-svg-paint svg 1 (+ top 2) 1 (- bottom top 1) light)
    (lispm-ui-svg-paint svg (- w 3) (1+ top) 1 1 shadow)
    (lispm-ui-svg-paint svg (- w 2) (+ top 2) 1 (- bottom top 1) shadow)
    (lispm-ui-svg-content
     svg label (/ (- w (lispm-ui-text-width label face)) 2) top (- h top)
     (plist-get palette :text) face)
    svg))

(cl-defmethod lispm-ui-draw-check-box (palette on
                                               &context (lispm-ui-look (eql os2))
                                               &key state focused pad)
  "Return OS/2 2.0's check box: a sunken square, ticked when ON."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (svg (svg-create (+ 14 (* 2 pad)) (+ 14 (* 2 pad))))
         (x pad)
         (y (+ pad 1))
         (ink (if (eq state 'disabled) (lispm-ui-pc-shadow palette) (plist-get palette :outline))))
    (when focused
      (lispm-ui-svg-dotted svg (- x 2) (- y 2) 17 17 (plist-get palette :text)))
    (lispm-ui-svg-paint svg x y 13 13
                        (if (eq state 'pressed)
                            (plist-get palette :chrome)
                          (plist-get palette :content)))
    (lispm-ui-svg-edges svg x y 13 13 (list (lispm-ui-pc-shadow palette) ink)
                        (list (plist-get palette :light)))
    (when on
      (svg-polyline svg (list (cons (+ x 3) (+ y 6.5)) (cons (+ x 5.5) (+ y 9.5))
                              (cons (+ x 10) (+ y 3)))
                    :fill "none" :stroke ink :stroke-width 2))
    svg))

(cl-defmethod lispm-ui-draw-list-check-box (palette state
                                                    &context (lispm-ui-look (eql os2)))
  "Return a list's twelve-pixel check box in OS/2 2.0's form."
  (let ((svg (svg-create 12 12))
        (ink (plist-get palette :outline)))
    (lispm-ui-svg-paint svg 0 0 12 12 (plist-get palette :content))
    (lispm-ui-svg-edges svg 0 0 12 12 (list (lispm-ui-pc-shadow palette) ink)
                        (list (plist-get palette :light)))
    (pcase state
      ('on (svg-polyline svg '((2.5 . 6) (4.5 . 8.5) (9 . 3))
                         :fill "none" :stroke ink :stroke-width 2))
      ('mixed (lispm-ui-svg-paint svg 3 5 6 2 ink)))
    svg))

(cl-defmethod lispm-ui-draw-list-header (palette columns
                                                 &context (lispm-ui-look (eql os2))
                                                 &optional label-x)
  "Return a details view's column titles in PALETTE, as OS/2 2.0 drew them."
  (ignore label-x)
  (let* ((h lispm-ui-list-header-height)
         (width (+ 16 (apply #'+ (mapcar #'cadr columns))))
         (svg (svg-create width h))
         (x 0))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :content))
    (pcase-dolist (`(,label ,w ,sorted) columns)
      (lispm-ui-svg-paint svg (+ x 4) (- h 3) (- w 8) 1 (lispm-ui-pc-shadow palette))
      (when label
        (let ((styled (if sorted (propertize label 'face 'bold) label)))
          (lispm-ui-svg-content
           svg styled (+ x (/ (- w (lispm-ui-text-width styled 'lispm-ui-list)) 2))
           0 (- h 3) (plist-get palette :text) 'lispm-ui-list)))
      (lispm-ui-svg-paint svg (+ x w -1) 2 1 (- h 4) (lispm-ui-pc-shadow palette))
      (setq x (+ x w)))
    svg))

(cl-defmethod lispm-ui-scroll-thumb (height start end min max
                                            &context (lispm-ui-look (eql os2)))
  "Return the proportional thumb of an OS/2 2.0 scroll bar HEIGHT pixels tall."
  (let* ((layout (lispm-ui-scroll-layout height))
         (track (plist-get layout :track-length))
         (size (- max min))
         (shown (- end start)))
    (when (and (> size 0) (> track 24) (or (> start min) (< end max)))
      (let* ((length (min track (max 12 (round (* track (/ (float shown) size))))))
             (fraction (/ (float (- start min)) (max 1 (- size shown)))))
        (cons (+ (plist-get layout :track) (round (* (- track length) (min 1.0 fraction))))
              length)))))

(cl-defmethod lispm-ui-draw-scroll-bar (palette height thumb active
                                                &context (lispm-ui-look (eql os2)))
  "Return OS/2 2.0's scroll bar HEIGHT pixels tall, in PALETTE."
  (let* ((w lispm-ui-scroll-width)
         (svg (svg-create w height))
         (layout (lispm-ui-scroll-layout height))
         (b lispm-ui-pc-scroll-button)
         (live (and active thumb))
         (shadow (lispm-ui-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 w height (lispm-ui-pc--os2-stipple svg palette))
    (dolist (button (list (cons (plist-get layout :up) 'up)
                          (cons (plist-get layout :down) 'down)))
      (lispm-ui-pc-svg-raise svg 0 (car button) w b palette)
      (lispm-ui-svg-arrow svg 4 (+ (car button) 6) 4 (cdr button)
                          (if live (plist-get palette :text) shadow)))
    (when live
      (lispm-ui-pc-svg-raise svg 0 (car thumb) w (cdr thumb) palette))
    svg))

(provide 'lispm-ui-look-pc)
;;; lispm-ui-look-pc.el ends here
