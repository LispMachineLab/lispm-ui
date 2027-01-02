;;; lispm-ui-alert-plan.el --- Checked geometry for Alert  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A look supplies style metrics.  Alert expands into rows, columns, an
;; icon, paragraphs, buttons and an optional flexible spacer.  The generic
;; algebra assigns every coordinate.  The old layout API is a projection
;; for callers that need it.  Renderers consume the checked plan directly.

;;; Code:

(require 'cl-lib)
(require 'lispm-ui-algebra)
(require 'lispm-ui-look)
(require 'lispm-ui-controls)
(require 'lispm-ui-raster)
(require 'lispm-ui-draw)
(require 'lispm-ui-text)
(require 'lispm-ui-window)

(defconst lispm-ui-alert-width 364 "Default width in pixels inside the outline.")
(defconst lispm-ui-alert-text-x 79 "Pixel offset to the message.")
(defconst lispm-ui-text-alert-width 64 "Default inner width in cells.")
(defconst lispm-ui-alert--text-icon-size 16 "Terminal icon size in pixels.")
(defconst lispm-ui-alert--text-x 13 "Offset to the message in cells.")

(defconst lispm-ui-alert-line-height 16 "Height in pixels of each line of text.")
(defconst lispm-ui-alert-detail-gap 6 "Space in pixels before the detail.")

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

(cl-defstruct (lispm-ui-alert-plan (:constructor lispm-ui-alert--checked))
  "An alert's checked TREE and corresponding drawing LAYOUT."
  (kind nil :read-only t) (look nil :read-only t)
  (tree nil :read-only t) (layout nil :read-only t))

(defun lispm-ui-alert-plan-hit (plan x y)
  "Return the value of the button at X, Y of PLAN, or nil."
  (pcase (lispm-ui-algebra-hit (lispm-ui-alert-plan-tree plan) x y)
    (`(button ,i)
     (cadr (nth i (plist-get (lispm-ui-alert-plan-layout plan) :buttons))))))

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

;;;; The declaration

(cl-defgeneric lispm-ui-alert-style (tty)
  "Return the current look's Alert constraints, in cells if TTY."
  (if tty
      (let ((size (lispm-ui-text-size lispm-ui-alert--text-icon-size)))
        (list :kind 'terminal :minimum lispm-ui-text-alert-width
              :body '(1 2 0 3) :icon size :gap (- lispm-ui-alert--text-x 3 (car size))
              :actions '(1 2 1 15) :apart lispm-ui-alert--text-x :button-gap 2))
    (list :kind 'classic :minimum lispm-ui-alert-width
          :body '(15 20 0 25) :icon '(32 . 32) :gap (- lispm-ui-alert-text-x 25 32)
          :actions '(29 12 15 16) :apart (- lispm-ui-alert-text-x 4)
          :button-gap lispm-ui-alert-button-gap :glow (eq (lispm-ui-look-family) 'glow))))

(defun lispm-ui-alert-caption-style (border gap bottom)
  "Return the constraints for a captioned look with BORDER, GAP and BOTTOM."
  (let ((inset (+ border 16)) (side (+ border 8)))
    (list :kind 'caption :minimum lispm-ui-look-alert-width
          :body (list (+ inset lispm-ui-title-bar-height) 20 0 inset)
          :icon '(32 . 32) :gap (- lispm-ui-look-alert-text-x inset 32)
          :actions (list 16 side (+ bottom border) side) :button-gap gap)))

(defun lispm-ui-alert--padding (unit insets)
  "Express the four INSETS in UNIT."
  (mapcar (lambda (n) (list unit n)) insets))

(defun lispm-ui-alert--paragraph (id text face unit)
  "Declare a paragraph with ID, TEXT and FACE in UNIT."
  `(paragraph :id ,id :width fill :face ,face :value ,(lispm-ui-algebra-copy-text text)
              :line-height (,unit ,(if (eq unit 'cell) 1 lispm-ui-alert-line-height))))

(defun lispm-ui-alert--body (icon message detail style unit)
  "Compose ICON, MESSAGE and optional DETAIL according to STYLE in UNIT."
  (let ((size (plist-get style :icon)))
    `(row :id body :width fill
          :padding ,(lispm-ui-alert--padding unit (plist-get style :body))
          :gap (,unit ,(plist-get style :gap))
          :children
          ((icon :id icon :value ,icon
                 :width (exact (,unit ,(car size))) :height (exact (,unit ,(cdr size))))
           (column :id copy :width fill
                   :gap (,unit ,(if (eq unit 'cell) 1 lispm-ui-alert-detail-gap))
                   :children
                   (,(lispm-ui-alert--paragraph 'message message 'lispm-ui-title unit)
                    ,@(when detail
                        (list (lispm-ui-alert--paragraph 'detail detail 'lispm-ui-list unit)))))))))

(defun lispm-ui-alert--button-face (kind)
  "Return the label metric token for Alert KIND."
  (pcase kind ('classic 'lispm-ui-alert-button)
         ('caption 'lispm-ui-alert-caption-button) (_ 'lispm-ui-title)))

(defun lispm-ui-alert--button (button style unit)
  "Turn an indexed BUTTON into a control in STYLE and UNIT."
  (pcase-let* ((`(,index ,label ,value ,role) button)
               (tty (eq unit 'cell))
               (classic (eq (plist-get style :kind) 'classic))
               (default (eq role 'default))
               (outset (cond ((not classic) 0) ((plist-get style :glow) 3)
                             (default 5) (t 2))))
    `(button :id (button ,index) :action ,value :role ,role
             :value ,(lispm-ui-algebra-copy-text label)
             :face ,(lispm-ui-alert--button-face (plist-get style :kind))
             :width (at-least (,unit ,(cond (tty 0) (classic 60) (t 72))))
             :height (exact (,unit ,(if tty 1 lispm-ui-button-height)))
             :inset (,unit ,(if tty 2 12))
             :margin-x (,unit ,(if (and classic default) 3 0))
             :outset (,unit ,outset))))

(defun lispm-ui-alert--actions (buttons style unit)
  "Declare the action row of BUTTONS in STYLE and UNIT, without coordinates."
  (let* ((center (eq (plist-get style :kind) 'caption))
         (indexed (cl-loop for (label _ role) in buttons for index from 0
                           collect (list label index role)))
         (cancel (and (not center) (cl-position 'cancel indexed :key #'caddr)))
         (apart (lambda (b) (and cancel (< (cadr b) cancel) (null (caddr b)))))
         (left (cl-remove-if-not apart indexed))
         (right (if center (lispm-ui-look-button-order indexed)
                  (cl-remove-if apart indexed)))
         (insets (copy-sequence (plist-get style :actions)))
         (control (lambda (b)
                    (let ((index (cadr b)))
                      (lispm-ui-alert--button
                       (list index (car b) (cadr (nth index buttons)) (caddr b)) style unit)))))
    (when left (setf (nth 3 insets) (plist-get style :apart)))
    `(row :id actions :width fill :justify ,(if center 'center 'end)
          :padding ,(lispm-ui-alert--padding unit insets)
          :gap (,unit ,(plist-get style :button-gap))
          :children
          (,@(mapcar control left)
           ,@(when left '((spacer :id split :width fill)))
           ,@(mapcar control right)
           ,@(unless buttons
               `((spacer :height (exact (,unit ,(if (eq unit 'cell) 1 lispm-ui-button-height))))))))))

(defun lispm-ui-alert-spec (icon message detail buttons &optional tty)
  "Declare an alert of ICON, MESSAGE, DETAIL and BUTTONS, in cells for TTY.
The result is data.  No text measurement or placement occurs here."
  (lispm-ui-alert-check-roles buttons)
  (let* ((style (lispm-ui-alert-style tty))
         (unit (if tty 'cell 'px)))
    `(alert ,unit ,(plist-get style :kind) ,lispm-ui-look
            (column :id alert :width (at-least (,unit ,(plist-get style :minimum)))
                    :children (,(lispm-ui-alert--body icon message detail style unit)
                               ,(lispm-ui-alert--actions buttons style unit))))))

;;;; The checked plan

(defun lispm-ui-alert--metrics (text face)
  "Measure TEXT in FACE, honoring the look's intrinsic button minimum."
  (pcase face
    ('lispm-ui-alert-button
     (let* ((label (substring-no-properties text))
            (size (lispm-ui-alert--measure label 'lispm-ui-title)))
       (cons (max (car size) (- (lispm-ui-push-button-width label) 24)) (cdr size))))
    ('lispm-ui-alert-caption-button
     (lispm-ui-alert--measure (substring-no-properties text) 'lispm-ui-title))
    (_ (lispm-ui-alert--measure text face))))

(defun lispm-ui-alert--check-control (node kind)
  "Require the allocated NODE to match the fixed control renderer for KIND."
  (let* ((path (list 'alert 'actions (lispm-ui-algebra-node-id node)))
         (tty (eq kind 'terminal))
         (height (if tty 1 lispm-ui-button-height))
         (inset (if tty 2 12))
         (face (lispm-ui-alert--button-face kind)))
    (unless (= height (lispm-ui-algebra-node-height node))
      (lispm-ui-algebra-reject path 'control-height height (lispm-ui-algebra-node-height node)))
    (unless (= inset (lispm-ui-algebra-node-inset node))
      (lispm-ui-algebra-reject path 'inset inset (lispm-ui-algebra-node-inset node)))
    (unless (eq face (lispm-ui-algebra-node-face node))
      (lispm-ui-algebra-reject path 'face face (lispm-ui-algebra-node-face node)))
    (when (eq kind 'classic)
      (let ((outset (if (eq (lispm-ui-algebra-node-role node) 'default) 3 2)))
        (when (< (lispm-ui-algebra-node-outset node) outset)
          (lispm-ui-algebra-reject path 'outset outset (lispm-ui-algebra-node-outset node)))))
    (when tty
      (let ((width (+ 4 (string-width (lispm-ui-algebra-node-value node)))))
        (unless (= width (lispm-ui-algebra-node-width node))
          (lispm-ui-algebra-reject path 'control-width width (lispm-ui-algebra-node-width node)))))))

(defun lispm-ui-alert--project (tree style)
  "Project absolute paint commands and logical button order from TREE for STYLE."
  (let ((width (lispm-ui-algebra-node-width tree)) (height (lispm-ui-algebra-node-height tree))
        message detail lines buttons kind icon text split actions)
    (lispm-ui-algebra-walk
     tree
     (lambda (node x y)
       (let ((id (lispm-ui-algebra-node-id node))
             (value (lispm-ui-algebra-node-value node))
             (w (lispm-ui-algebra-node-width node))
             (h (lispm-ui-algebra-node-height node)))
         (unless (or (eq (lispm-ui-algebra-node-tag node) 'button)
                     (eq (lispm-ui-algebra-node-pointer node) 'pass))
           (lispm-ui-algebra-reject (lispm-ui-algebra-node-path node) 'pointer 'pass
                                    (lispm-ui-algebra-node-pointer node)))
         (pcase (lispm-ui-algebra-node-tag node)
           ('icon (setq icon (list :icon value :icon-x x :icon-y y :icon-width w :icon-height h)))
           ('row (when (eq id 'actions) (setq actions node)))
           ('column (when (eq id 'copy) (setq text (list :text-x x :text-y y :text-width w))))
           ('spacer (when (eq id 'split) (setq split w)))
           ('paragraph
            (setq kind id)
            (let ((face (pcase kind ('message 'lispm-ui-title) ('detail 'lispm-ui-list))))
              (unless (and face (eq face (lispm-ui-algebra-node-face node)))
                (lispm-ui-algebra-reject (lispm-ui-algebra-node-path node) 'face face
                                         (lispm-ui-algebra-node-face node)))))
           ('text
            (push (list kind value x y h) lines)
            (if (eq kind 'message) (push value message) (push value detail)))
           ('button
            (unless (and (eq (car-safe id) 'button) (natnump (cadr id))
                         (length= id 2) (eq (lispm-ui-algebra-node-pointer node) 'capture))
              (lispm-ui-algebra-reject (list 'alert id) 'target 'button id))
            (push (list (cadr id) value (lispm-ui-algebra-node-action node)
                        (lispm-ui-algebra-node-role node) x y w) buttons))))))
    (unless (and icon text actions)
      (lispm-ui-algebra-reject '(alert) 'structure '(icon copy actions) nil))
    (setq buttons (sort buttons (lambda (a b) (< (car a) (car b)))))
    (cl-loop for button in buttons for i from 0
             unless (= i (car button))
             do (lispm-ui-algebra-reject '(alert actions) 'index i (car button))
             unless (= (nth 5 button) (nth 5 (car buttons)))
             do (lispm-ui-algebra-reject
                 (list 'alert (list 'button i)) 'alignment (nth 5 (car buttons)) (nth 5 button)))
    (dolist (child (lispm-ui-algebra-node-children actions))
      (pcase (lispm-ui-algebra-node-tag child)
        ('button (lispm-ui-alert--check-control child style))
        ('spacer nil)
        (_ (lispm-ui-algebra-reject '(alert actions) 'structure '(button spacer)
                                    (lispm-ui-algebra-node-tag child)))))
    (setq buttons (mapcar #'cdr buttons))
    (lispm-ui-alert-check-roles buttons)
    (append (list :width width :height height :overlap (- (or split 0))
                  :message (nreverse message) :detail (nreverse detail)
                  :buttons buttons :lines (nreverse lines))
            icon text)))

(defun lispm-ui-alert-plan (spec &optional measure)
  "Compile an Alert SPEC into a checked plan before opening or repainting.
With explicit MEASURE the same declaration can be checked off screen.
No renderer or active theme participates in placement."
  (pcase spec
    (`(alert ,unit ,kind ,look ,root)
     (unless (memq kind (pcase unit ('cell '(terminal)) ('px '(classic caption))))
       (lispm-ui-algebra-reject '(alert) 'unit kind unit))
     (let ((tree (lispm-ui-algebra-plan
                  root :unit unit :wrap #'lispm-ui-alert--wrap-lines
                  :measure (or measure (if (eq unit 'cell)
                                           (lambda (s _) (cons (string-width s) 1))
                                         #'lispm-ui-alert--metrics)))))
       (lispm-ui-alert--checked :kind kind :look look :tree tree
                                :layout (lispm-ui-alert--project tree kind))))
    (_ (lispm-ui-algebra-reject '(alert) 'structure 'alert spec))))

(defun lispm-ui-alert--plan (icon message detail buttons tty)
  "Resolve a declaration for ICON, MESSAGE, DETAIL and BUTTONS, in cells if TTY."
  (lispm-ui-alert-plan (lispm-ui-alert-spec icon message detail buttons tty)))

(defun lispm-ui-alert--legacy-layout (plan)
  "Project PLAN into the historical Alert layout property list."
  (let* ((layout (lispm-ui-alert-plan-layout plan))
         (classic (eq (lispm-ui-alert-plan-kind plan) 'classic))
         (width (plist-get layout :width)))
    (append (unless (and classic (= width lispm-ui-alert-width)) (list :width width))
            (list :height (plist-get layout :height))
            (when classic (list :overlap (plist-get layout :overlap)))
            (list :message (plist-get layout :message) :detail (plist-get layout :detail)
                  :buttons (plist-get layout :buttons)))))

(provide 'lispm-ui-alert-plan)
;;; lispm-ui-alert-plan.el ends here
