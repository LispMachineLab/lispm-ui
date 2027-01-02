;;; lispm-ui-alert-graphical.el --- Exercise live Alert frames  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run with make test-algebra-ui under Xvfb.  Only the input source is
;; replaced.  The real modal loop owns its popup and redraws the SVG.

;;; Code:

(require 'ert)
(require 'dom)

(defun lispm-ui-alert-graphical--reject-overlap (buttons)
  "Place both hit rectangles at the origin and check the exact failure."
  (let* ((nodes (cl-loop for button in buttons for i from 0
                         collect `(icon :id (button ,i) :pointer capture
                                        :width (exact (px ,(nth 5 button)))
                                        :height (exact (px ,lispm-ui-button-height)))))
         (err (should-error (lispm-ui-algebra-plan `(canvas :id alert :children ,nodes))
                            :type 'lispm-ui-constraint-error))
         (problem (cadr err)))
    (should (eq (plist-get problem :rule) 'overlap))
    (should (equal (plist-get problem :path) '(alert (button 1))))))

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

(define-error 'lispm-ui-alert-graphical-line-moved "Alert line outside its planned position")

(defun lispm-ui-alert-graphical--wrapped (source rows)
  "These fixtures must wrap SOURCE across multiple complete ROWS."
  (should (> (length rows) 1))
  (should (or (equal source (string-join rows " "))
              (equal source (string-join rows "")))))

(defun lispm-ui-alert-graphical--lines (svg lines)
  "Compare the actual SVG baselines and left edges against LINES."
  (let ((texts (dom-by-tag svg 'text)))
    (pcase-dolist (`(,kind ,text ,left ,top ,height) lines)
      (let ((runs (seq-filter (lambda (node) (equal (dom-text node) text)) texts)))
        (should runs)
        ;; SVG uses a baseline at the box midpoint plus 0.35 em.  Only a
        ;; second strike for synthetic bold may be half a pixel to the right.
        (cl-loop for node in runs for i from 0
                 for (x . y) = (lispm-ui-alert-graphical--anchor svg node)
                 for size = (string-to-number (dom-attr node 'font-size))
                 for baseline = (+ top (round (+ (/ height 2.0) (* 0.35 size))))
                 unless (and (< i 2) (= x (+ left (* i 0.5))) (= y baseline)
                             (equal (dom-attr node 'text-anchor) "start"))
                 do (signal 'lispm-ui-alert-graphical-line-moved
                            (list kind text x y left baseline)))))))

(defun lispm-ui-alert-graphical--reject-shift (svg lines)
  "Shift a message line and a detail line separately by one pixel."
  (dolist (kind '(message detail))
    (let* ((copy (copy-tree svg))
           (text (cadr (assq kind lines)))
           (node (seq-find (lambda (n) (equal (dom-text n) text)) (dom-by-tag copy 'text))))
      (dom-set-attribute node (if (eq kind 'message) 'dx 'dy) "1")
      (let ((err (should-error (lispm-ui-alert-graphical--lines copy lines)
                               :type 'lispm-ui-alert-graphical-line-moved)))
        (should (equal (list kind text) (list (nth 1 err) (nth 2 err))))))))

(defun lispm-ui-alert-graphical--check (popup plan image message detail buttons first)
  "Check each displayed IMAGE and return button positions from the SVG."
  (let* ((layout (lispm-ui-alert-plan-layout plan))
         (placed (plist-get layout :buttons))
         (svg (with-temp-buffer
                (insert (plist-get (cdr image) :data))
                (libxml-parse-xml-region (point-min) (point-max))))
         (lines (plist-get layout :lines))
         (positions (lispm-ui-alert-graphical--positions svg placed)))
    (should (eq (plist-get (cdr image) :type) 'svg))
    (should (equal (image-size image t popup)
                   (cons (plist-get layout :width) (plist-get layout :height))))
    (lispm-ui-alert-graphical--wrapped
     message (cl-loop for (kind text) in lines when (eq kind 'message) collect text))
    (lispm-ui-alert-graphical--wrapped
     detail (cl-loop for (kind text) in lines when (eq kind 'detail) collect text))
    (lispm-ui-alert-graphical--lines svg lines)
    (should (equal (mapcar #'car placed) (mapcar #'car buttons)))
    (when first
      (lispm-ui-alert-graphical--reject-overlap placed)
      (lispm-ui-alert-graphical--reject-shift svg lines)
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

(defun lispm-ui-alert-graphical--tty (message detail buttons)
  "Check the cell renderer directly, including its focus and press updates."
  (let* ((plain (lispm-ui-alert-text 'caution message detail buttons nil nil))
         (focused (lispm-ui-alert-text 'caution message detail buttons nil 'cancel))
         (pressed (lispm-ui-alert-text 'caution message detail buttons 'cancel 'cancel))
         (rows (split-string plain "\n"))
         (body (mapcar (lambda (row) (string-trim-right (truncate-string-to-width row 64 13)))
                       rows))
         (cancel (format "[ %s ]" (caar buttons)))
         (at (string-match (regexp-quote cancel) plain)))
    ;; Each fixture wraps to two rows per block at 49 available cells.
    (should (= 9 (length rows)))
    (dolist (row rows) (should (= 64 (string-width row))))
    (lispm-ui-alert-graphical--wrapped message (seq-subseq body 1 3))
    (should (string-empty-p (nth 3 body)))
    (lispm-ui-alert-graphical--wrapped detail (seq-subseq body 4 6))
    (should (equal (string-trim (nth 7 rows)) (concat cancel "  [ " (caadr buttons) " ]")))
    (should (equal plain focused))
    (should (equal focused pressed))
    (should at)
    (should (lispm-ui--face-attribute (get-text-property at 'face focused) :underline))
    (should-not (equal (get-text-property at 'face focused) (get-text-property at 'face pressed)))))

(defun lispm-ui-alert-graphical--redraw (new-message new-detail new-buttons)
  "Keep the popup on a failed redraw, then refresh both pixels and hits."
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
            (should (equal (plist-get (cadr error) :path) '(alert body copy message 0)))
            (should (eq (plist-get (cadr error) :rule) 'height)))
          (should (eq plan (frame-parameter frame 'lispm-ui-alert-plan)))
          (should (eq image (get-text-property 1 'display buffer)))
          (should (eq 0 (lispm-ui-alert-plan-hit plan (nth 3 button) (nth 4 button))))
          (lispm-ui-alert--draw frame 'note new-message new-detail new-buttons nil nil)
          (let* ((updated (frame-parameter frame 'lispm-ui-alert-plan))
                 (positions (lispm-ui-alert-graphical--check
                             frame updated (get-text-property 1 'display buffer)
                             new-message new-detail new-buttons nil)))
            (should-not (eq plan updated))
            (should-not (lispm-ui-alert-plan-hit updated (nth 3 button) (nth 4 button)))
            (cl-loop for (x . y) in positions for b in new-buttons
                     do (should (eq (cadr b) (lispm-ui-alert-plan-hit updated x y))))))
      (lispm-ui-popup-dispose frame))))

(condition-case err
    (progn
      (require 'lispm-ui)
      (should (display-graphic-p))
      (should (image-type-available-p 'svg))
      (let* (fallback
             (reject (lambda (&rest _)
                       (setq fallback t)
                       (error "Alert used a legacy layout entry point"))))
        (cl-letf (((symbol-function 'lispm-ui-alert-layout) reject)
                  ((symbol-function 'lispm-ui-alert--text-layout) reject)
                  ((symbol-function 'lispm-ui-alert--layout) reject))
          (dolist (look '(classic win3 os2 genera phosphor neon))
            (lispm-ui-look-apply look)
            (should (lispm-ui-popup-graphic-p))
            (pcase-dolist (`(,message ,detail ,buttons)
                           '(("Save changes to this document before replacing it with the newer version?"
                              "A second copy on disk contains edits made from another window."
                              (("Cancel" cancel cancel) ("Save" save default)))
                             ("这份文件在别处有了新的更改，是否要先保存当前窗口里的本地副本？"
                              "点击保存会用当前窗口中的内容替换磁盘上其他应用刚刚写入的版本。"
                              (("取消" cancel cancel) ("保存" save default)))))
              (princ (format "Alert %s %s\n" look (caadr buttons)) #'external-debugging-output)
              ;; Also exercise standalone SVG and cell rendering outside the popup.
              (should (eq 'svg (dom-tag (lispm-ui-draw-alert
                                         lispm-ui-current-palette 'caution message detail buttons nil nil))))
              (lispm-ui-alert-graphical--tty message detail buttons)
              (lispm-ui-alert-graphical--redraw message detail buttons)
              (lispm-ui-alert-graphical--exercise message detail buttons '(tab ?\s) 'cancel)
              (lispm-ui-alert-graphical--exercise message detail buttons '(tab down-mouse-1 mouse-1) 'save))))
        (should-not fallback))
      (princ "PASS Alert SVG and TTY, rejected redraw, overlap, shifted lines and swapped labels\n"
             #'external-debugging-output)
      (kill-emacs 0))
  (error
   (princ (format "FAIL Alert %S\n" err) #'external-debugging-output)
   (kill-emacs 1)))

;;; lispm-ui-alert-graphical.el ends here
