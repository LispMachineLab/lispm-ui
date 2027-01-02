;;; lispm-ui-look-glow.el --- Glowing family looks: phosphor and neon  -*- lexical-binding: t; -*-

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

;; The `glow' look family and its two built-in looks: `phosphor' (green
;; phosphor on dark glass) and `neon' (cyan, magenta and violet neon on
;; night purple).  Draws chamfered glowing controls, menus, alerts,
;; group boxes, list headers and scroll bars for LispM UI.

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

;;;; Constants and look definitions

(defconst lispm-ui-glow-families
  '("JetBrains Mono" "SF Mono" "Roboto Mono" "Menlo" "Monaco" "DejaVu Sans Mono")
  "Font families of the glowing looks' titles, menus and lists.")

(defconst lispm-ui-glow-cut 8
  "Pixels cut off a glowing window's top left and bottom right corners.")

(defconst lispm-ui-glow-box-width 20
  "Width in pixels of a glowing title bar's boxes, gaps included.")

(defconst lispm-ui-glow-scroll-arrow 16
  "Height in pixels of a glowing scroll bar's arrow box.")

(lispm-ui-look-define
 'phosphor
 :title "Phosphor"
 :description "Green phosphor on black glass"
 :system-families lispm-ui-glow-families
 :list-families lispm-ui-glow-families
 :family 'glow
 :palette (alist-get 'phosphor lispm-ui-look-palettes)
 :metrics '(:title-style scan))

(lispm-ui-look-define
 'neon
 :title "Neon"
 :description "Cyan, magenta and violet neon over a city at night"
 :system-families lispm-ui-glow-families
 :list-families lispm-ui-glow-families
 :family 'glow
 :palette (alist-get 'neon lispm-ui-look-palettes)
 :metrics '(:title-style gradient :glitch t :solid-thumb t))

;;;; Colours and SVG helpers

(defun lispm-ui-glow-p ()
  "Return non-nil while the active look belongs to family `glow'."
  (eq (lispm-ui-look-family) 'glow))

(defun lispm-ui-glow-color (palette key)
  "Return the colour KEY of PALETTE, falling back to base palette keys."
  (or (plist-get palette key)
      (pcase key
        (:glow (plist-get palette :accent))
        (:hot (plist-get palette :highlight))
        (:title-end (plist-get palette :title))
        (:bar (plist-get palette :desktop))
        (:bar-text (plist-get palette :menu-text))
        (:bar-line (lispm-ui-glow-color palette :glow))
        (:track (plist-get palette :chrome))
        (:pressed (plist-get palette :highlight-dark))
        (:pressed-text (plist-get palette :highlight-text))
        (:danger (lispm-ui-glow-color palette :hot)))
      (plist-get palette :text)))

(defun lispm-ui-glow--on (color)
  "Return black or white, whichever stands out most on COLOR."
  (lispm-ui-legible color "#000000" "#FFFFFF"))

(defun lispm-ui-glow--ink-label (label ink)
  "Return LABEL coloured in INK, keeping its own faces under it."
  (let ((copy (copy-sequence label)))
    (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
    copy))

(defun lispm-ui-glow--node (parent tag &rest attributes)
  "Append a TAG element of ATTRIBUTES, a plist, to PARENT and return it."
  (let ((node (dom-node tag (cl-loop for (key value) on attributes by #'cddr
                                     collect (cons (intern (substring (symbol-name key) 1))
                                                   value)))))
    (dom-append-child parent node)
    node))

(defun lispm-ui-glow--defs (svg)
  "Give SVG the glow filter `glow', which its glowing parts refer to."
  (let* ((defs (lispm-ui-glow--node svg 'defs))
         (filter (lispm-ui-glow--node defs 'filter :id "glow" :x "-50%" :y "-50%"
                                      :width "200%" :height "200%"))
         (merge (progn (lispm-ui-glow--node filter 'feGaussianBlur
                                            :stdDeviation "1.2" :result "b")
                       (lispm-ui-glow--node filter 'feMerge))))
    (lispm-ui-glow--node merge 'feMergeNode :in "b")
    (lispm-ui-glow--node merge 'feMergeNode :in "SourceGraphic")
    svg))

(defun lispm-ui-glow--create (width height)
  "Return an SVG WIDTH by HEIGHT pixels with the glow filter in it."
  (lispm-ui-glow--defs (svg-create width height)))

(defun lispm-ui-glow--glowing (svg)
  "Return a group of SVG whose parts glow."
  (lispm-ui-glow--node svg 'g :filter "url(#glow)"))

(defun lispm-ui-glow-chamfer (x y width height cut &optional corners)
  "Return the SVG path of WIDTH by HEIGHT box at X, Y with CORNERS cut by CUT."
  (let ((tl (memq 'tl corners)) (tr (memq 'tr corners))
        (br (memq 'br corners)) (bl (memq 'bl corners))
        (r (+ x width)) (b (+ y height)))
    (concat (format "M%s,%s " (if tl (+ x cut) x) y)
            (format "L%s,%s " (if tr (- r cut) r) y)
            (if tr (format "L%s,%s " r (+ y cut)) "")
            (format "L%s,%s " r (if br (- b cut) b))
            (if br (format "L%s,%s " (- r cut) b) "")
            (format "L%s,%s " (if bl (+ x cut) x) b)
            (if bl (format "L%s,%s " x (- b cut)) "")
            (format "L%s,%s Z" x (if tl (+ y cut) y)))))

(defun lispm-ui-glow--path (svg d &rest attributes)
  "Draw the path D on SVG with ATTRIBUTES."
  (apply #'lispm-ui-glow--node svg 'path :d d attributes))

(defun lispm-ui-glow--line (svg x1 y1 x2 y2 color &optional width dash)
  "Draw a line on SVG from X1, Y1 to X2, Y2 in COLOR, WIDTH pixels, DASH."
  (apply #'lispm-ui-glow--node svg 'line :x1 x1 :y1 y1 :x2 x2 :y2 y2
         :stroke color :stroke-width (or width 1)
         (and dash (list :stroke-dasharray dash))))

;;;; Title layout

(cl-defmethod lispm-ui-title-layout (width title-width
                                           &context (lispm-ui-look (lispm-ui-look-family glow))
                                           &optional controls margins)
  "Lay a glowing title bar WIDTH pixels wide out for TITLE-WIDTH."
  (pcase-let* ((`(,close ,zoom ,collapse) (or controls '(on on on)))
               (b lispm-ui-glow-box-width)
               (`(,lead . ,trail) (or margins '(0 . 0)))
               (lead (lispm-ui-look-box-margin lead))
               (trail (lispm-ui-look-box-margin trail))
               (start (+ lead (if close b (+ lispm-ui-glow-cut 4))))
               (end (- width trail (if zoom b 0) (if collapse b 0)))
               (room (- end start 8 (if (eq (lispm-ui-look-metric :title-style) 'gradient) 64 0)))
               (title (max 0 (min title-width room)))
               (label-x (if (eq (lispm-ui-look-metric :title-style) 'gradient)
                            (+ start 6)
                          (+ start (max 4 (/ (- end start title) 2))))))
    (list :start start :end end :title title :label-x label-x :margins (cons lead trail)
          :ridges nil)))

(cl-defmethod lispm-ui-draw-title-bar (palette width title
                                               &context (lispm-ui-look (lispm-ui-look-family glow))
                                               &optional active)
  "Return a glowing title bar WIDTH pixels wide reading TITLE, in PALETTE."
  (let* ((active (if (null active) t active))
         (h lispm-ui-title-bar-height)
         (svg (lispm-ui-glow--create width h))
         (face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
         (ink (plist-get palette (if active :title-text :title-inactive-text)))
         (glow (lispm-ui-glow-color palette :glow))
         (tw (lispm-ui-text-width title face))
         (layout (lispm-ui-title-layout width tw '(nil nil nil) '(0 . 0)))
         (fitted (lispm-ui-text-fit title (plist-get layout :title) face))
         (label-x (plist-get layout :label-x)))
    (if (not active)
        (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :title-inactive))
      (pcase (lispm-ui-look-metric :title-style)
        ('gradient
         (let* ((defs (lispm-ui-glow--node svg 'defs))
                (grad (lispm-ui-glow--node defs 'linearGradient :id "title"
                                           :gradientUnits "userSpaceOnUse"
                                           :x1 0 :y1 0 :x2 width :y2 0)))
           (lispm-ui-glow--node grad 'stop :offset 0 :stop-color (plist-get palette :title))
           (lispm-ui-glow--node grad 'stop :offset 1
                                :stop-color (lispm-ui-glow-color palette :title-end))
           (lispm-ui-glow--node svg 'rect :x 0 :y 0 :width width :height h
                                :fill "url(#title)")))
        (_
         (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :title))
         (cl-loop for y from 1 below (- h 2) by 3
                  do (lispm-ui-glow--node svg 'rect :x 0 :y y :width width :height 1
                                          :fill glow :fill-opacity 0.18)))))
    (lispm-ui-svg-paint svg 0 (- h (if active 2 1)) width (if active 2 1)
                        (if active glow (plist-get palette :border-inactive)))
    (lispm-ui-svg-content
     (if active (lispm-ui-glow--glowing svg) svg)
     (lispm-ui-glow--ink-label fitted ink) label-x 0 (1- h) ink face)
    svg))

(cl-defmethod lispm-ui-draw-tab (palette label width
                                         &context (lispm-ui-look (lispm-ui-look-family glow))
                                         &key front face close focused)
  "Return a glowing tab WIDTH pixels wide reading LABEL."
  (ignore close focused)
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-ui-tab-height)
         (w width)
         (svg (lispm-ui-glow--create w (+ h 3)))
         (glow (lispm-ui-glow-color palette :glow))
         (line (plist-get palette :border-inactive))
         (top (if front 0 2)))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (unless front
      (lispm-ui-svg-paint svg 0 h w 1 glow))
    (lispm-ui-glow--path svg (format "M0.5,%s V%s L%s,%s H%s V%s"
                                     (+ h (if front 3 0)) (+ top 6)
                                     6.5 (+ top 0.5) (- w 0.5) (+ h (if front 3 0)))
                         :fill (if front (plist-get palette :chrome) (plist-get palette :header))
                         :stroke (if front glow line))
    (lispm-ui-svg-content
     (if front (lispm-ui-glow--glowing svg) svg)
     label (/ (- w (lispm-ui-text-width label face)) 2) top (- h top)
     (if front glow (plist-get palette :muted)) face)
    svg))

(cl-defmethod lispm-ui-draw-tab-edge (palette width
                                              &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return the pane's edge WIDTH pixels wide beside glowing tabs."
  (let* ((h lispm-ui-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width (+ h 3) (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (lispm-ui-glow-color palette :glow))
    svg))

;;;; Menus

(cl-defmethod lispm-ui-draw-menu (palette items width highlight
                                          &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a glowing menu of ITEMS WIDTH pixels wide, in PALETTE."
  (pcase-let* ((`(,tops . ,height) (lispm-ui-menu--rows items))
               (svg (lispm-ui-glow--create width height))
               (icons (lispm-ui-menu--icon-room items))
               (glow (lispm-ui-glow-color palette :glow)))
    (lispm-ui-svg-paint svg 0 0 width height (plist-get palette :menu))
    (lispm-ui-svg-paint svg 0 0 3 height (lispm-ui-glow-color palette :title-end))
    (seq-do-indexed
     (lambda (item index)
       (let ((top (nth index tops)))
         (if (lispm-ui-menu--separator-p item)
             (lispm-ui-glow--line svg 10 (+ top (/ lispm-ui-menu-separator-height 2) 0.5)
                                  (- width 10) (+ top (/ lispm-ui-menu-separator-height 2) 0.5)
                                  (plist-get palette :border-inactive) 1 "2,3")
           (let* ((h (lispm-ui-menu--item-height))
                  (lit (eql index highlight))
                  (enabled (lispm-ui-menu--enabled-p item))
                  (ink (cond (lit (plist-get palette :highlight-text))
                             (enabled (plist-get palette :menu-text))
                             (t (plist-get palette :border-inactive))))
                  (face (lispm-ui-menu--face (or lit enabled)))
                  (key (and (not (plist-get item :submenu)) (lispm-ui-menu--key item)))
                  (label (lispm-ui-glow--ink-label (plist-get item :label) ink)))
             (when lit
               (lispm-ui-glow--path svg (lispm-ui-glow-chamfer 5 top (- width 10) h 4 '(tl br))
                                    :fill (plist-get palette :highlight)))
             (when (plist-get item :checked)
               (lispm-ui-svg-content svg (propertize "✓" 'face `(:foreground ,ink))
                                     (if lispm-ui-menu-small 5 7) top h ink face))
             (when-let* ((icon (plist-get item :icon))
                         (size (min lispm-ui-menu-icon-size h)))
               (lispm-ui-svg-emacs-image svg icon (lispm-ui-menu--label-x)
                                         (+ top (/ (- h size) 2)) size size))
             (lispm-ui-svg-content svg label (+ (lispm-ui-menu--label-x) icons)
                                   top h ink face)
             (cond ((plist-get item :submenu)
                    (lispm-ui-svg-arrow svg (- width 12) (+ top (/ (- h 7) 2)) 4 'right ink))
                   (key
                    (let ((key-ink (cond (lit ink) (enabled glow) (t ink))))
                      (lispm-ui-svg-content
                       svg (propertize key 'face `(:foreground ,key-ink))
                       (- width (lispm-ui-menu--key-margin) (lispm-ui-menu--label-width key))
                       top h key-ink face))))))))
     items)
    svg))

;;;; Alerts

(defun lispm-ui-glow--svg-alert-icon (svg icon x y palette)
  "Draw the glowing alert ICON on SVG at X, Y, thirty-two pixels square."
  (let ((glow (lispm-ui-glow-color palette :glow))
        (hot (lispm-ui-glow-color palette :hot))
        (group (lispm-ui-glow--glowing svg))
        (font "sans-serif"))
    (pcase icon
      ('stop
       (lispm-ui-glow--path group (lispm-ui-glow-chamfer (+ x 1) (+ y 1) 30 30 9 '(tl tr br bl))
                            :fill (lispm-ui-glow-color palette :danger))
       (svg-text svg "×" :x (+ x 16) :y (+ y 23) :text-anchor "middle" :fill "#FFFFFF"
                 :font-family font :font-size 22 :font-weight "bold"))
      ('note
       (lispm-ui-glow--path group (lispm-ui-glow-chamfer (+ x 2) (+ y 2) 28 28 7 '(tl tr br bl))
                            :fill "none" :stroke glow :stroke-width 2)
       (svg-text svg "i" :x (+ x 16) :y (+ y 22) :text-anchor "middle" :fill glow
                 :font-family font :font-size 17 :font-weight "bold"))
      (_
       (lispm-ui-glow--path group (format "M%s,%s L%s,%s L%s,%s Z"
                                          (+ x 16) (+ y 1) (+ x 31) (+ y 29) (+ x 1) (+ y 29))
                            :fill hot)
       (svg-text svg "!" :x (+ x 16) :y (+ y 26) :text-anchor "middle"
                 :fill (lispm-ui-glow--on hot)
                 :font-family font :font-size 18 :font-weight "bold")))))

(cl-defmethod lispm-ui-draw-alert (palette icon message detail buttons pressed focused
                                           &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a glowing alert of ICON, MESSAGE, DETAIL and BUTTONS, in PALETTE."
  (let* ((layout (lispm-ui-alert--drawing-layout message detail buttons))
         (w (or (plist-get layout :width) lispm-ui-alert-width))
         (h (plist-get layout :height))
         (svg (lispm-ui-glow--create w h))
         (c 10)
         (hot (lispm-ui-glow-color palette :hot))
         (glow (lispm-ui-glow-color palette :glow)))
    (lispm-ui-svg-paint svg 0 0 w h "#000000")
    (lispm-ui-glow--path svg (lispm-ui-glow-chamfer 0 0 w h c '(tl br))
                         :fill (plist-get palette :menu))
    (when (lispm-ui-look-metric :glitch)
      (lispm-ui-glow--path svg (lispm-ui-glow-chamfer 2.5 1.5 (- w 5) (- h 4) c '(tl br))
                           :fill "none" :stroke glow :stroke-opacity 0.6)
      (lispm-ui-glow--path svg (lispm-ui-glow-chamfer 1.5 2.5 (- w 5) (- h 4) c '(tl br))
                           :fill "none" :stroke (lispm-ui-glow-color palette :title-end)
                           :stroke-opacity 0.6))
    (lispm-ui-glow--path (lispm-ui-glow--glowing svg)
                         (lispm-ui-glow-chamfer 0.75 0.75 (- w 1.5) (- h 1.5) c '(tl br))
                         :fill "none" :stroke hot :stroke-width 1.5)
    (let ((stripes (lispm-ui-glow--node svg 'g :fill hot :fill-opacity 0.7)))
      (cl-loop for x from (+ c 4) below (- w 8) by 8
               do (lispm-ui-glow--path stripes (format "M%s,4 h4 l-3,5 h-4 Z" (+ x 3)))))
    (lispm-ui-glow--svg-alert-icon svg icon (plist-get layout :icon-x)
                                   (plist-get layout :icon-y) palette)
    (lispm-ui-svg-alert-contents svg layout (plist-get layout :text-x)
                                 (plist-get layout :text-y) palette pressed focused
                                 (plist-get palette :muted))
    svg))

;;;; Controls

(cl-defmethod lispm-ui-svg-focus-ring (svg x y width height _radius palette
                                           &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Mark on SVG the control in X, Y, WIDTH, HEIGHT with a glowing chamfered ring."
  (lispm-ui-glow--path svg (lispm-ui-glow-chamfer (- x 2.5) (- y 2.5)
                                                  (+ width 5) (+ height 5) 6 '(tl br))
                       :fill "none" :stroke (plist-get palette :focus) :stroke-width 1.5))

(cl-defmethod lispm-ui-svg-push-button (svg x y palette label width
                                            &context (lispm-ui-look (lispm-ui-look-family glow))
                                            &key state default focused font)
  "Draw on SVG at X, Y a glowing push button WIDTH pixels wide."
  (let* ((h lispm-ui-button-height)
         (glow (lispm-ui-glow-color palette :glow))
         (pressed (eq state 'pressed))
         (disabled (eq state 'disabled))
         (shift (if pressed 1 0))
         (box (lambda (dx)
                (lispm-ui-glow-chamfer (+ x dx 0.5) (+ y dx 0.5)
                                       (1- width) (1- h) 5 '(tl br))))
         (ink (cond (pressed (lispm-ui-glow-color palette :pressed-text))
                    (default (lispm-ui-glow--on glow))
                    (disabled (plist-get palette :border-inactive))
                    (t glow))))
    (cond
     (pressed
      (lispm-ui-glow--path svg (funcall box shift) :fill (lispm-ui-glow-color palette :pressed)))
     (default
      (if (lispm-ui-look-metric :glitch)
          (lispm-ui-glow--path svg (funcall box 3) :fill (lispm-ui-glow-color palette :hot))
        (lispm-ui-glow--path svg (lispm-ui-glow-chamfer (- x 2.5) (- y 2.5)
                                                        (+ width 5) (+ h 5) 7 '(tl br))
                             :fill "none" :stroke glow :stroke-opacity 0.7))
      (lispm-ui-glow--path (lispm-ui-glow--glowing svg) (funcall box 0) :fill glow))
     (disabled
      (lispm-ui-glow--path svg (funcall box 0) :fill (plist-get palette :menu)
                           :stroke (plist-get palette :border-inactive)
                           :stroke-dasharray "3,2"))
     (t
      (lispm-ui-glow--path svg (funcall box 0) :fill (plist-get palette :menu))
      (lispm-ui-glow--path (lispm-ui-glow--glowing svg) (funcall box 0)
                           :fill "none" :stroke glow :stroke-width 1.2)))
    (lispm-ui-svg-label svg label (+ x (/ width 2.0) shift) (+ y 14 shift) ink
                        (or font (lispm-ui-svg-font)))
    (when focused
      (lispm-ui-svg-focus-ring svg x y width h 0 palette))))

(cl-defmethod lispm-ui-svg-bevel-button (svg x y palette width height
                                             &context (lispm-ui-look (lispm-ui-look-family glow))
                                             &key state label face)
  "Draw on SVG at X, Y a glowing toolbar button WIDTH by HEIGHT pixels."
  (let* ((face (or face 'lispm-ui-list))
         (pressed (eq state 'pressed))
         (glow (lispm-ui-glow-color palette :glow))
         (ink (cond (pressed (lispm-ui-glow--on glow))
                    ((eq state 'disabled) (plist-get palette :border-inactive))
                    (t (plist-get palette :text)))))
    (lispm-ui-glow--path svg (lispm-ui-glow-chamfer (+ x 0.5) (+ y 0.5)
                                                    (1- width) (1- height) 3 '(tl br))
                         :fill (if pressed glow (plist-get palette :header))
                         :stroke (if pressed glow (plist-get palette :border-inactive)))
    (when label
      (lispm-ui-svg-content
       svg (lispm-ui-glow--ink-label label ink)
       (+ x (/ (- width (lispm-ui-text-width label face)) 2)) y height ink face))))

(cl-defmethod lispm-ui-draw-group-edge (palette width
                                                &context (lispm-ui-look (lispm-ui-look-family glow))
                                                &optional title bottom)
  "Return an edge of a glowing group box WIDTH pixels wide."
  (let* ((h (if bottom (default-line-height) lispm-ui-group-title-height))
         (y (if bottom 1 (/ h 2)))
         (svg (svg-create width h))
         (line (plist-get palette :border-inactive)))
    (if bottom
        (progn (lispm-ui-svg-paint svg 0 0 1 (1+ y) line)
               (lispm-ui-svg-paint svg (1- width) 0 1 (1+ y) line))
      (lispm-ui-svg-paint svg 0 y 1 (- h y) line)
      (lispm-ui-svg-paint svg (1- width) y 1 (- h y) line))
    (lispm-ui-svg-paint svg 0 y width 1 line)
    (when title
      (let ((title-width (lispm-ui-text-width title 'lispm-ui-title)))
        (lispm-ui-svg-paint svg 6 0 (+ title-width 8) h (plist-get palette :chrome))
        (lispm-ui-svg-content svg title 10 0 h (lispm-ui-glow-color palette :glow)
                              'lispm-ui-title)))
    svg))

(cl-defmethod lispm-ui-draw-group-side (palette height
                                                &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a side of a glowing group box: a dim line, then the pane."
  (let ((svg (svg-create 2 height)))
    (lispm-ui-svg-paint svg 0 0 1 height (plist-get palette :border-inactive))
    (lispm-ui-svg-paint svg 1 0 1 height (plist-get palette :chrome))
    svg))

(cl-defmethod lispm-ui-draw-radio (palette on
                                           &context (lispm-ui-look (lispm-ui-look-family glow))
                                           &key state focused pad)
  "Return a glowing radio button in PALETTE."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (size (+ 12 (* 2 pad)))
         (middle (/ size 2.0))
         (svg (lispm-ui-glow--create size size))
         (ink (if (eq state 'disabled)
                  (plist-get palette :border-inactive)
                (lispm-ui-glow-color palette :glow))))
    (when focused
      (svg-circle svg middle middle 7.5 :fill "none" :stroke (plist-get palette :focus)
                  :stroke-width 1))
    (svg-circle svg middle middle 5.25 :stroke ink :stroke-width 1.5
                :fill (if (eq state 'pressed)
                          (lispm-ui-glow-color palette :pressed)
                        (plist-get palette :menu)))
    (when on
      (svg-circle (lispm-ui-glow--glowing svg) middle middle 2.5 :fill ink))
    svg))

(cl-defmethod lispm-ui-draw-check-box (palette on
                                               &context (lispm-ui-look (lispm-ui-look-family glow))
                                               &key state focused pad)
  "Return a glowing check box in PALETTE."
  (let* ((pad (max (or pad 0) (if focused 2 0)))
         (svg (lispm-ui-glow--create (+ 14 (* 2 pad)) (+ 14 (* 2 pad))))
         (x pad)
         (y (+ pad 1))
         (ink (if (eq state 'disabled)
                  (plist-get palette :border-inactive)
                (lispm-ui-glow-color palette :glow))))
    (when focused
      (lispm-ui-glow--path svg (lispm-ui-glow-chamfer (- x 1.5) (- y 1.5) 15 15 4 '(tl br))
                           :fill "none" :stroke (plist-get palette :focus)))
    (lispm-ui-glow--path svg (lispm-ui-glow-chamfer (+ x 0.75) (+ y 0.75) 11.5 11.5 3 '(tl br))
                         :fill (if (eq state 'pressed)
                                   (lispm-ui-glow-color palette :pressed)
                                 (plist-get palette :menu))
                         :stroke ink :stroke-width 1.5)
    (when on
      (lispm-ui-glow--path (lispm-ui-glow--glowing svg)
                           (format "M%s,%s L%s,%s L%s,%s"
                                   (+ x 3) (+ y 6.5) (+ x 5.5) (+ y 9) (+ x 10) (+ y 3.5))
                           :fill "none" :stroke ink :stroke-width 2))
    svg))

(cl-defmethod lispm-ui-draw-list-check-box (palette state
                                                    &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a list's twelve-pixel glowing check box."
  (let ((svg (svg-create 12 12))
        (ink (lispm-ui-glow-color palette :glow)))
    (lispm-ui-glow--path svg (lispm-ui-glow-chamfer 0.5 0.5 11 11 3 '(tl br))
                         :fill (plist-get palette :menu) :stroke ink)
    (pcase state
      ('on (lispm-ui-glow--path svg "M2.5,6 L5,8.5 L9.5,3"
                                :fill "none" :stroke ink :stroke-width 1.5))
      ('mixed (lispm-ui-svg-paint svg 3 5 6 2 ink)))
    svg))

(cl-defmethod lispm-ui-draw-triangle (palette open
                                              &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a glowing disclosure chevron, twelve pixels square."
  (let ((svg (svg-create 12 12)))
    (lispm-ui-glow--path svg (if open "M3,4.5 L6,7.5 L9,4.5" "M4.5,3 L7.5,6 L4.5,9")
                         :fill "none" :stroke (lispm-ui-glow-color palette :glow)
                         :stroke-width 1.5)
    svg))

(cl-defmethod lispm-ui-draw-list-header (palette columns
                                                 &context (lispm-ui-look (lispm-ui-look-family glow))
                                                 &optional label-x)
  "Return a list's column headings in a glowing row."
  (let* ((h lispm-ui-list-header-height)
         (width (+ 16 (apply #'+ (mapcar #'cadr columns))))
         (svg (svg-create width h))
         (glow (lispm-ui-glow-color palette :glow))
         (x 0))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :header))
    (lispm-ui-svg-paint svg 0 (1- h) width 1 (plist-get palette :border-inactive))
    (pcase-dolist (`(,label ,w ,sorted ,x-in) columns)
      (when (> x 0)
        (lispm-ui-svg-paint svg x 4 1 (- h 8) (plist-get palette :border-inactive)))
      (when sorted
        (lispm-ui-svg-paint svg x (- h 2) w 2 glow))
      (when label
        (lispm-ui-svg-content svg label (+ x (or x-in label-x 8)) 0 h
                              (if sorted glow (plist-get palette :muted))
                              'lispm-ui-list))
      (setq x (+ x w)))
    (lispm-ui-svg-arrow svg (- width 12) 8 4 'down glow)
    svg))

;;;; Scroll bars

(cl-defmethod lispm-ui-scroll-layout (height &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Lay a glowing scroll bar HEIGHT pixels tall out."
  (let ((a lispm-ui-glow-scroll-arrow))
    (list :track a :track-length (max 0 (- height a a)) :up 0 :down (- height a) :arrow a)))

(cl-defmethod lispm-ui-scroll-thumb (height start end min max
                                            &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return the thumb of a glowing scroll bar HEIGHT pixels tall."
  (let* ((layout (lispm-ui-scroll-layout height))
         (track (plist-get layout :track-length))
         (size (- max min))
         (shown (- end start)))
    (when (and (> size 0) (> track 40) (or (> start min) (< end max)))
      (let* ((length (max 20 (min track (round (* track (/ (float shown) size))))))
             (fraction (/ (float (- start min)) (max 1 (- size shown)))))
        (cons (+ (plist-get layout :track) (round (* (- track length) (min 1.0 fraction))))
              length)))))

(defun lispm-ui-glow--svg-arrow-box (svg y palette direction live)
  "Draw on SVG from row Y a glowing scroll bar arrow box."
  (let ((ink (if live (lispm-ui-glow-color palette :glow)
               (plist-get palette :border-inactive))))
    (lispm-ui-glow--node svg 'rect :x 0.5 :y (+ y 0.5) :width 15 :height 15
                         :fill (lispm-ui-glow-color palette :track) :stroke ink)
    (lispm-ui-glow--path svg (if (eq direction 'up)
                                 (format "M4,%s L8,%s L12,%s" (+ y 10) (+ y 6) (+ y 10))
                               (format "M4,%s L8,%s L12,%s" (+ y 6) (+ y 10) (+ y 6)))
                         :fill "none" :stroke ink :stroke-width 1.6)))

(cl-defmethod lispm-ui-draw-scroll-bar (palette height thumb active
                                                &context (lispm-ui-look (lispm-ui-look-family glow)))
  "Return a glowing scroll bar HEIGHT pixels tall, in PALETTE."
  (let* ((w lispm-ui-scroll-width)
         (svg (lispm-ui-glow--create w height))
         (layout (lispm-ui-scroll-layout height))
         (live (and active thumb))
         (glow (lispm-ui-glow-color palette :glow))
         (line (plist-get palette :border-inactive)))
    (lispm-ui-svg-paint svg 0 0 w height (lispm-ui-glow-color palette :track))
    (lispm-ui-svg-paint svg 0 0 1 height line)
    (cl-loop for ty from (+ (plist-get layout :track) 4) below (plist-get layout :down) by 8
             do (lispm-ui-svg-paint svg 2 ty 3 1 line))
    (lispm-ui-glow--svg-arrow-box svg (plist-get layout :up) palette 'up live)
    (lispm-ui-glow--svg-arrow-box svg (plist-get layout :down) palette 'down live)
    (when live
      (let* ((top (car thumb)) (length (cdr thumb))
             (solid (lispm-ui-look-metric :solid-thumb))
             (grip (if solid (lispm-ui-glow--on glow) glow)))
        (lispm-ui-glow--path (lispm-ui-glow--glowing svg)
                             (lispm-ui-glow-chamfer 2.5 (+ top 1.5) 11 (- length 3) 3 '(tl br))
                             :fill glow :fill-opacity (if solid 1 0.22) :stroke glow)
        (dolist (d '(-3 0 3))
          (lispm-ui-svg-paint svg 5 (+ top (/ length 2) d) 6 1 grip))))
    svg))

(provide 'lispm-ui-look-glow)
;;; lispm-ui-look-glow.el ends here
