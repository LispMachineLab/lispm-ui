;;; lispm-ui-alert-plan.el --- Checked geometry for Alert  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; An alert is a canvas with an icon, two columns of text and buttons.
;; Lower a look's proposed placement to a single checked tree.  The
;; renderer can keep using the familiar plist.  Hit testing uses the
;; tree, including on terminals where the same numbers count cells.

;;; Code:

(require 'cl-lib)
(require 'lispm-ui-algebra)
(require 'lispm-ui-look)
(require 'lispm-ui-controls)
(require 'lispm-ui-raster)
(require 'lispm-ui-draw)
(require 'lispm-ui-text)

(defconst lispm-ui-alert-width 364 "Default width in pixels inside the outline.")
(defconst lispm-ui-alert-text-x 79 "Pixel offset to the message.")
(defconst lispm-ui-text-alert-width 64 "Default inner width in cells.")
(defconst lispm-ui-alert--text-icon-size 16 "Terminal icon size in pixels.")
(defconst lispm-ui-alert--text-x 13 "Offset to the message in cells.")

(defconst lispm-ui-alert-line-height 16 "Height in pixels of each line of text.")
(defconst lispm-ui-alert-detail-gap 6 "Space in pixels before the detail.")

(defun lispm-ui-alert--detail-top (geometry lines tty)
  "Return the top of the detail after LINES in GEOMETRY, in cells for TTY."
  (+ (plist-get geometry :text-y)
     (* (length lines) (if tty 1 lispm-ui-alert-line-height))
     (if tty 1 lispm-ui-alert-detail-gap)))

(defun lispm-ui-alert--body-bottom (geometry lines details)
  "Return the lower edge of the icon and LINES plus DETAILS in GEOMETRY."
  (max (+ (plist-get geometry :icon-y) (plist-get geometry :icon-height))
       (if details
           (+ (lispm-ui-alert--detail-top geometry lines nil)
              (* lispm-ui-alert-line-height (length details)))
         (+ (plist-get geometry :text-y) (* lispm-ui-alert-line-height (length lines))))))

(cl-defgeneric lispm-ui-alert-geometry (width tty)
  "Return text and icon slots inside WIDTH, in cells when TTY is non-nil."
  (if tty
      (let ((size (lispm-ui-text-size lispm-ui-alert--text-icon-size)))
        (list :text-x lispm-ui-alert--text-x :text-y 1
              :text-width (- width lispm-ui-alert--text-x 2)
              :icon-x 3 :icon-y 1 :icon-width (car size) :icon-height (cdr size)))
    (list :text-x lispm-ui-alert-text-x :text-y 15
          :text-width (- width lispm-ui-alert-text-x 20)
          :icon-x 25 :icon-y 15 :icon-width 32 :icon-height 32)))

(cl-defstruct (lispm-ui-alert-plan (:constructor lispm-ui-alert--checked))
  "An alert's checked TREE and corresponding drawing LAYOUT."
  (tree nil :read-only t) (layout nil :read-only t))

(defun lispm-ui-alert-plan-hit (plan x y)
  "Return the value of the button at X, Y of PLAN, or nil."
  (pcase (lispm-ui-algebra-hit (lispm-ui-alert-plan-tree plan) x y)
    (`(button ,i)
     (cadr (nth i (plist-get (lispm-ui-alert-plan-layout plan) :buttons))))))

(defun lispm-ui-alert--lines (id lines face geometry y unit)
  "Make column ID from LINES in FACE at GEOMETRY and Y, measured in UNIT."
  (let ((width (plist-get geometry :text-width)))
    `(column :id ,id :x (,unit ,(plist-get geometry :text-x)) :y (,unit ,y)
             :width (exact (,unit ,width))
             :children
             ,(cl-loop for line in lines collect
                       `(text :value ,line :face ,face
                              :width (at-most (,unit ,width))
                              :height (exact (,unit ,(if (eq unit 'cell) 1 lispm-ui-alert-line-height))))))))

(defun lispm-ui-alert--outset (role tty)
  "Return the largest ring a button of ROLE can draw, in cells if TTY."
  (cond ((or tty (eq lispm-ui-look 'genera) (eq (lispm-ui-look-family) 'pc)) 0)
        ((eq (lispm-ui-look-family) 'glow) 3)
        ((eq role 'default) 5)
        (t 2)))

(defun lispm-ui-alert-check-roles (buttons)
  "Check BUTTONS before any look can reorder or omit a role."
  (let (roles)
    (cl-loop for button in buttons for i from 0
             for path = (list 'alert (list 'button i))
             do (unless (and (proper-list-p button) (>= (length button) 2))
                  (lispm-ui-algebra-reject path 'structure 'button button))
             do (let ((role (nth 2 button)))
                  (unless (memq role '(nil default cancel))
                    (lispm-ui-algebra-reject path 'role '(nil default cancel) role))
                  (when role
                    (when (memq role roles)
                      (lispm-ui-algebra-reject path 'duplicate-role 'unique role))
                    (push role roles))))))

(defun lispm-ui-alert--targets (buttons unit)
  "Build button nodes for BUTTONS in UNIT, retaining their logical order."
  (lispm-ui-alert-check-roles buttons)
  (let ((tty (eq unit 'cell)))
    (cl-loop for button in buttons for i from 0
             for id = (list 'button i)
             collect
             (pcase button
               (`(,label ,_ ,role ,x ,y ,width)
                `(button :id ,id :value ,(if (stringp label) (substring-no-properties label) label)
                         :face lispm-ui-title
                         :x (,unit ,x) :y (,unit ,y)
                         :inset (,unit ,(if tty 2 12))
                         :outset (,unit ,(lispm-ui-alert--outset role tty))
                         :width (exact (,unit ,width))
                         :height (exact (,unit ,(if tty 1 lispm-ui-button-height)))))
               (_ (lispm-ui-algebra-reject (list 'alert id) 'structure 'button button))))))

(defun lispm-ui-alert--measure (text face)
  "Measure TEXT in FACE using the same units as SVG labels."
  (if (and (null (text-properties-at 0 text)) (null (next-property-change 0 text)))
      (cons (lispm-ui-text-width text face) (ceiling (lispm-ui-svg-run-size nil face)))
    ;; The SVG renderer advances separately for each styled run.  A
    ;; single enlarged word or embedded image can exceed the line box.
    (let ((s (copy-sequence text)) (start 0) (start-x 0) (right 0) (height 1))
      (add-face-text-property 0 (length s) face t s)
      (while (< start (length s))
        (let* ((end (or (next-property-change start s) (length s)))
               (run (substring s start end))
               (width (string-pixel-width run))
               (display (get-text-property start 'display s)))
          (if (eq (car-safe display) 'image)
              (pcase-let ((`(,w . ,h) (lispm-ui-svg-image-run-size display width)))
                (setq right (max right (+ start-x w)) height (max height h)))
            (setq height (max height (ceiling (lispm-ui-svg-run-size
                                                (get-text-property start 'face s) face)))))
          (setq start end start-x (+ start-x width)
                right (max right start-x))))
      (cons right height))))

(defun lispm-ui-alert--copy-text (text)
  "Copy TEXT and the mutable face specifications held by its intervals."
  (when text
    (let ((copy (copy-sequence text)))
      (pcase-dolist (`(,start ,end ,props) (object-intervals text))
        (when-let* ((faces (plist-get props 'face))
                    ((consp faces)))
          (put-text-property start end 'face (copy-tree faces) copy)))
      copy)))

(defun lispm-ui-alert--snapshot (layout geometry width)
  "Copy drawing fields of LAYOUT, preserving each answer's identity.
Always replace previously computed GEOMETRY and WIDTH on revalidation."
  (append geometry
          (list :width width :height (plist-get layout :height)
                :message (mapcar #'lispm-ui-alert--copy-text (plist-get layout :message))
                :detail (mapcar #'lispm-ui-alert--copy-text (plist-get layout :detail))
                :buttons (mapcar (lambda (button)
                                   (cons (lispm-ui-alert--copy-text (car button))
                                         (copy-sequence (cdr button))))
                                 (plist-get layout :buttons)))))

(defun lispm-ui-alert-plan (layout tty)
  "Check LAYOUT before publishing any pixels or hit targets.
When TTY is non-nil measure in cells.  Signal `lispm-ui-constraint-error'
on invalid content, conflicting roles, overflow, overlap or misalignment."
  (let* ((unit (if tty 'cell 'px))
         (width (if (plist-member layout :width) (plist-get layout :width)
                  (if tty lispm-ui-text-alert-width lispm-ui-alert-width)))
         (height (plist-get layout :height))
         (lines (plist-get layout :message))
         (detail (plist-get layout :detail))
         (buttons (plist-get layout :buttons)))
    (unless (and (natnump width) (natnump height) (proper-list-p lines)
                 (proper-list-p detail) (proper-list-p buttons))
      (lispm-ui-algebra-reject '(alert) 'structure 'layout layout))
    (let* ((geometry (lispm-ui-alert-geometry width tty))
           (y (plist-get geometry :text-y))
           (below (lispm-ui-alert--detail-top geometry lines tty))
           (icon `(icon :id icon
                        :x (,unit ,(plist-get geometry :icon-x))
                        :y (,unit ,(plist-get geometry :icon-y))
                        :width (exact (,unit ,(plist-get geometry :icon-width)))
                        :height (exact (,unit ,(plist-get geometry :icon-height)))))
           (body (append
                  (list icon (lispm-ui-alert--lines 'message lines 'lispm-ui-title geometry y unit))
                  (when detail
                    (list (lispm-ui-alert--lines 'detail detail 'lispm-ui-list geometry below unit)))
                  (lispm-ui-alert--targets buttons unit)))
           (tree (lispm-ui-algebra-plan
                  `(canvas :id alert :width (exact (,unit ,width))
                           :height (exact (,unit ,height)) :children ,body)
                  :unit unit :measure (if tty (lambda (s _) (cons (string-width s) 1))
                                        #'lispm-ui-alert--measure))))
      (cl-loop for button in (cdr buttons) for i from 1
               unless (equal (nth 4 button) (nth 4 (car buttons)))
               do (lispm-ui-algebra-reject
                   (list 'alert (list 'button i)) 'alignment (nth 4 (car buttons)) (nth 4 button)))
      (lispm-ui-alert--checked
       :tree tree :layout (lispm-ui-alert--snapshot layout geometry width)))))

(provide 'lispm-ui-alert-plan)
;;; lispm-ui-alert-plan.el ends here
