;;; lispm-ui-alert-graphical.el --- Exercise live Alert frames  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run with make test-algebra-ui under Xvfb.  Only the input source is
;; replaced.  The real modal loop owns its popup and redraws the SVG.

;;; Code:

(require 'ert)
(require 'dom)

(defun lispm-ui-alert-graphical--reject-overlap (plan)
  "Move button 1 over button 0 in a copy of PLAN, and check the exact failure."
  (let* ((layout (copy-tree (lispm-ui-alert-plan-layout plan)))
         (buttons (plist-get layout :buttons))
         (x (nth 3 (cadr buttons))))
    (setf (nth 3 (cadr buttons)) (nth 3 (car buttons)))
    (let* ((err (should-error (lispm-ui-alert-plan layout nil)
                              :type 'lispm-ui-constraint-error))
           (problem (cadr err)))
      (should (eq (plist-get problem :rule) 'overlap))
      (should (equal (plist-get problem :path) '(alert (button 1)))))
    (should (= x (nth 3 (cadr (plist-get (lispm-ui-alert-plan-layout plan) :buttons)))))))

(defun lispm-ui-alert-graphical--anchor (svg node)
  "Resolve a text NODE's anchor through nested SVG viewports and translations."
  (let ((x (string-to-number (or (dom-attr node 'dx) "0")))
        (y (string-to-number (or (dom-attr node 'dy) "0"))))
    (while node
      (when (memq (dom-tag node) '(text svg))
        (cl-incf x (string-to-number (or (dom-attr node 'x) "0")))
        (cl-incf y (string-to-number (or (dom-attr node 'y) "0"))))
      (when-let* ((transform (dom-attr node 'transform)))
        (unless (string-match "\\`translate(\\([^)]*\\))\\'" transform)
          (error "Unsupported Alert transform %s" transform))
        (let ((args (split-string (match-string 1 transform) "[, ]+" t)))
          (cl-incf x (string-to-number (car args)))
          (cl-incf y (string-to-number (or (cadr args) "0")))))
      (setq node (dom-parent svg node)))
    (cons x y)))

(define-error 'lispm-ui-alert-graphical-misplaced "Alert label outside its button")

(defun lispm-ui-alert-graphical--positions (svg buttons)
  "Read each button's position from SVG and check it against BUTTONS."
  (cl-loop with texts = (dom-by-tag svg 'text)
           for button in buttons
           for label = (car button)
           for rect = (append (nthcdr 3 button) (list lispm-ui-button-height))
           for positions = (cl-loop for node in texts
                                    when (equal label (dom-text node))
                                    collect (lispm-ui-alert-graphical--anchor svg node))
           ;; A synthetic bold label has two painted copies.
           do (should positions)
           do (pcase-dolist (`(,x . ,y) positions)
                (unless (lispm-ui-modal-inside-p rect x y)
                  (signal 'lispm-ui-alert-graphical-misplaced (list label x y rect))))
           collect (car positions)))

(defun lispm-ui-alert-graphical--reject-swap (svg buttons positions)
  "Exchange the two visible labels through nested offsets, keeping BUTTONS fixed."
  (let* ((copy (copy-tree svg))
         (dx (- (caadr positions) (caar positions))))
    (dolist (node (dom-by-tag copy 'text))
      (when-let* ((button (assoc (dom-text node) buttons)))
        (let* ((shift (if (eq button (car buttons)) dx (- dx)))
               (parent (dom-parent copy node)))
          (setcar (memq node (dom-children parent))
                  (dom-node 'svg (list (cons 'x (number-to-string shift))) node)))))
    (should-error (lispm-ui-alert-graphical--positions copy buttons)
                  :type 'lispm-ui-alert-graphical-misplaced)))

(defun lispm-ui-alert-graphical--check (popup plan image message detail buttons first)
  "Check each displayed IMAGE and return button positions from the SVG."
  (let* ((layout (lispm-ui-alert-plan-layout plan))
         (placed (plist-get layout :buttons))
         (svg (with-temp-buffer
                (insert (plist-get (cdr image) :data))
                (libxml-parse-xml-region (point-min) (point-max))))
         (labels (mapcar #'dom-text (dom-by-tag svg 'text)))
         (positions (lispm-ui-alert-graphical--positions svg placed)))
    (should (eq (plist-get (cdr image) :type) 'svg))
    (should (equal (image-size image t popup)
                   (cons (plist-get layout :width) (plist-get layout :height))))
    (should (member message labels))
    (should (member detail labels))
    (should (equal (mapcar #'car placed) (mapcar #'car buttons)))
    (when first
      (lispm-ui-alert-graphical--reject-overlap plan)
      (lispm-ui-alert-graphical--reject-swap svg placed positions))
    positions))

(defun lispm-ui-alert-graphical--exercise (message detail buttons events expected)
  "Run an Alert through EVENTS and require the answer EXPECTED."
  (let ((draw (symbol-function 'lispm-ui-alert--draw))
        popup plan positions image previous)
    (cl-letf (((symbol-function 'lispm-ui-alert--draw)
               (lambda (frame &rest args)
                 ;; Observe every real paint, including Space's final flash.
                 (apply draw frame args)
                 (unless popup
                   (setq popup frame plan (frame-parameter frame 'lispm-ui-alert-plan)))
                 (should (eq plan (frame-parameter frame 'lispm-ui-alert-plan)))
                 (setq image (get-text-property 1 'display (window-buffer (frame-root-window frame)))
                       positions (lispm-ui-alert-graphical--check
                                  popup plan image message detail buttons (null positions)))))
              ((symbol-function 'lispm-ui-modal-read)
               (lambda ()
                 (should events)
                 (should (eq (frame-parent popup) (selected-frame)))
                 (should (frame-visible-p popup))
                 (should (equal (cons (frame-text-width popup) (frame-text-height popup))
                                (image-size image t popup)))
                 (should-not (equal previous image))
                 (setq previous image)
                 (should-not (lispm-ui-alert-plan-hit plan 0 0))
                 (let ((event (pop events)) target)
                   (cl-loop for (x . y) in positions
                            for button in buttons for index from 0
                            for pos = (posn-at-x-y (floor x) (floor y) (frame-root-window popup))
                            do (should (eq index (lispm-ui-alert-plan-hit plan x y)))
                            do (should (eq index (lispm-ui-alert--button-at (list 'mouse-1 pos) popup)))
                            when (eq (nth 2 button) 'default) do (setq target pos))
                   (if (memq event '(down-mouse-1 mouse-1)) (list event (should target)) event)))))
      (should (eq expected (lispm-ui-alert-default 'caution message buttons detail))))
    (should-not events)
    (should-not (frame-live-p popup))))

(defun lispm-ui-alert-graphical--reject-redraw ()
  "Keep the live popup and its original hit targets on a failed redraw."
  (let* ((style (list :height 1.0))
         (message (propertize "OK" 'face style))
         (buttons '(("Save" 0 default)))
         (frame (lispm-ui-alert-open 'note message buttons))
         (buffer (window-buffer (frame-root-window frame)))
         (image (get-text-property 1 'display buffer))
         (plan (frame-parameter frame 'lispm-ui-alert-plan))
         (button (car (plist-get (lispm-ui-alert-plan-layout plan) :buttons))))
    (unwind-protect
        (progn
          (setf (plist-get style :height) 4.0)
          (let ((error (should-error
                        (lispm-ui-alert--draw frame 'note message nil buttons nil 0)
                        :type 'lispm-ui-constraint-error)))
            (should (equal (plist-get (cadr error) :path) '(alert message 0)))
            (should (eq (plist-get (cadr error) :rule) 'height)))
          (should (eq plan (frame-parameter frame 'lispm-ui-alert-plan)))
          (should (eq image (get-text-property 1 'display buffer)))
          (should (eq 0 (lispm-ui-alert-plan-hit plan (nth 3 button) (nth 4 button)))))
      (lispm-ui-popup-dispose frame))))

(condition-case err
    (progn
      (require 'lispm-ui)
      (should (display-graphic-p))
      (should (image-type-available-p 'svg))
      (dolist (look '(classic win3 os2 genera phosphor neon))
        (lispm-ui-look-apply look)
        (should (lispm-ui-popup-graphic-p))
        (lispm-ui-alert-graphical--reject-redraw)
        (pcase-dolist (`(,message ,detail ,buttons)
                       '(("Save changes?" "File has changed." (("Cancel" cancel cancel) ("Save" save default)))
                         ("保存更改？" "文件已更改。" (("取消" cancel cancel) ("保存" save default)))))
          (princ (format "Alert %s %s\n" look message) #'external-debugging-output)
          (lispm-ui-alert-graphical--exercise message detail buttons '(tab ?\s) 'cancel)
          (lispm-ui-alert-graphical--exercise message detail buttons '(tab down-mouse-1 mouse-1) 'save)))
      (princ "PASS Alert focus, hit testing, redraw, rejected redraw, overlap and label swap\n" #'external-debugging-output)
      (kill-emacs 0))
  (error
   (princ (format "FAIL Alert %S\n" err) #'external-debugging-output)
   (kill-emacs 1)))

;;; lispm-ui-alert-graphical.el ends here
