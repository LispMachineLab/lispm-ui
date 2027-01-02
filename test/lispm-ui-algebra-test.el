;;; lispm-ui-algebra-test.el --- Layout and Alert contracts  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Every negative case checks the precise failing rule.  Removing a check,
;; signalling an unrelated exception or blaming the wrong element fails CI.

;;; Code:

(require 'ert)
(require 'lispm-ui)

(defmacro lispm-ui-algebra-test--reject (rule path form)
  "Require FORM to fail at PATH with RULE, and return its diagnostic."
  (declare (indent 2))
  `(let ((problem (cadr (should-error ,form :type 'lispm-ui-constraint-error))))
     (should (eq (plist-get problem :rule) ',rule))
     (should (equal (plist-get problem :path) ',path))
     problem))

(ert-deftest lispm-ui-algebra-text-has-a-hard-limit ()
  (let* ((text '(text :id subject :face title :value "0123456789"
                      :width (at-most (px 100))))
         (advance 10)
         (metrics (lambda (s face)
                    (should (eq face 'title))
                    (cons (* advance (length s)) 16)))
         (good (lispm-ui-algebra-plan text :measure metrics)))
    (should (= 100 (lispm-ui-algebra-node-width good)))
    (setq advance 11)
    (let ((error (lispm-ui-algebra-test--reject width (subject)
                   (lispm-ui-algebra-plan text :measure metrics))))
      (should (= 110 (plist-get error :required)))
      (should (= 100 (plist-get error :available))))
    (should (= 100 (lispm-ui-algebra-node-width good)))))

(ert-deftest lispm-ui-algebra-row-and-column ()
  (let* ((pair '((icon :width (exact (px 48)) :height (exact (px 20)))
                 (icon :width (between (px 48) (px 50)) :height (at-least (px 12)))))
         (row `(row :id actions :gap (px 8) :align center :children ,pair))
         (error (lispm-ui-algebra-test--reject width (actions)
                  (lispm-ui-algebra-plan (append row '(:width (exact (px 100))))))))
    (should (= 104 (plist-get error :required)))
    (let* ((plan (lispm-ui-algebra-plan
                  `(column :width (exact (px 120)) :align end
                           :children (,(append row '(:width (exact (px 104)))) (icon)))))
           (actions (car (lispm-ui-algebra-node-children plan)))
           (second (cadr (lispm-ui-algebra-node-children actions))))
      (should (= 16 (lispm-ui-algebra-node-x actions)))
      (should (= 56 (lispm-ui-algebra-node-x second)))
      (should (= 4 (lispm-ui-algebra-node-y second)))
      (should (= 21 (lispm-ui-algebra-node-height plan))))))

(ert-deftest lispm-ui-algebra-spec-is-closed ()
  (pcase-dolist (`(,rule ,spec)
                 '((element (unknown))
                   (property (icon :widht (px 10)))
                   (property (icon :width intrinsic :width intrinsic))
                   (bound (icon :width nil))
                   (unit (icon :width (exact (cell 5))))
                   (length (icon :height (exact (px -1))))
                   (empty-interval (icon :height (between (px 3) (px 2))))
                   (line (text :value "a\nb"))
                   (metrics (text :value "unmeasured"))
                   (align (column :align unknown))
                   (pointer (row :pointer unknown))
                   (duplicate-id (row :children ((icon :id x) (icon :id x))))))
    (let ((error (should-error (lispm-ui-algebra-plan spec) :type 'lispm-ui-constraint-error)))
      (should (eq rule (plist-get (cadr error) :rule)))))
  (lispm-ui-algebra-test--reject duplicate-target (root 1 ok)
    (lispm-ui-algebra-plan
     '(row :id root :children ((icon :id ok :pointer capture)
                               (column :children ((icon :id ok :pointer capture))))))))

(ert-deftest lispm-ui-algebra-layer-order ()
  (pcase-dolist (`(,pointer ,expected) '((pass below) (block nil) (capture above)))
    (let ((plan (lispm-ui-algebra-plan
                 `(stack :children
                         ((icon :id below :pointer capture :width (exact (px 12)))
                          (icon :id above :pointer ,pointer :width (exact (px 6))))))))
      (dotimes (_ 2)
        (should (eq (lispm-ui-algebra-hit plan 5 0) expected))
        (should (eq (lispm-ui-algebra-hit plan 6 0) 'below))
        (should-not (lispm-ui-algebra-hit plan 12 0))
        (should-not (lispm-ui-algebra-hit plan 0 1))))))

(defun lispm-ui-algebra-test--layout (&optional tty)
  "A small layout in pixels or, for TTY, in cells."
  (lispm-ui-alert--layout "Title" "Details" '(("Cancel" 0 cancel) ("Save" 1 default)) tty))

(ert-deftest lispm-ui-algebra-alert-invalid-geometry ()
  (let* ((lispm-ui-look 'classic)
         (layout (lispm-ui-algebra-test--layout))
         (first (car (plist-get layout :buttons)))
         (second (cadr (plist-get layout :buttons)))
         (x (nth 3 second)))
    (cl-incf (nth 4 second))
    (lispm-ui-algebra-test--reject alignment (alert (button 1))
      (lispm-ui-alert-plan layout nil))
    (cl-decf (nth 4 second))
    ;; Layout boxes are disjoint, focus and default rings intersect.
    (setf (nth 3 second) (+ (nth 3 first) (nth 5 first) 6))
    (lispm-ui-algebra-test--reject overlap (alert (button 1))
      (lispm-ui-alert-plan layout nil))
    (cl-incf (nth 3 second))
    (should (lispm-ui-alert-plan-p (lispm-ui-alert-plan layout nil)))
    (setf (nth 3 second) x (nth 3 first) 1)
    (lispm-ui-algebra-test--reject paint-bounds (alert (button 0))
      (lispm-ui-alert-plan layout nil))
    (setf (nth 5 first) 2)
    (lispm-ui-algebra-test--reject width (alert (button 0))
      (lispm-ui-alert-plan layout nil))))

(ert-deftest lispm-ui-algebra-alert-enlarged-run ()
  (let* ((lispm-ui-look 'classic)
         (layout (lispm-ui-algebra-test--layout))
         (large (concat "A" (propertize "W" 'face '(:height 3.0)))))
    (setf (plist-get layout :detail) (list large))
    (lispm-ui-algebra-test--reject height (alert detail 0)
      (lispm-ui-alert-plan layout nil))
    (setf (plist-get layout :message) (list large))
    (lispm-ui-algebra-test--reject height (alert message 0)
      (lispm-ui-alert-plan layout nil))))

(ert-deftest lispm-ui-algebra-alert-targets-and-snapshot ()
  (dolist (tty '(nil t))
    (let* ((layout (lispm-ui-algebra-test--layout tty))
           (button (car (plist-get layout :buttons)))
           (value (list 'opaque))
           (x (nth 3 button)) (y (nth 4 button))
           (w (nth 5 button)) (h (if tty 1 lispm-ui-button-height)))
      (setf (cadr (cadr (plist-get layout :buttons))) value)
      (let* ((plan (lispm-ui-alert-plan layout tty))
             (checked (lispm-ui-alert-plan-layout plan))
             (last (cadr (plist-get checked :buttons))))
        (should (equal plan (lispm-ui-alert-plan checked tty)))
        (should (eq (if tty 'cell 'px)
                    (lispm-ui-algebra-node-unit (lispm-ui-alert-plan-tree plan))))
        (setf (nth 3 button) -1)
        (should (= x (nth 3 (car (plist-get checked :buttons)))))
        (should (eq 0 (lispm-ui-alert-plan-hit plan x y)))
        (should (eq 0 (lispm-ui-alert-plan-hit plan (+ x w -1) (+ y h -1))))
        (should-not (lispm-ui-alert-plan-hit plan (+ x w) y))
        (should-not (lispm-ui-alert-plan-hit plan x (+ y h)))
        (should (eq value (lispm-ui-alert-plan-hit plan (nth 3 last) y)))))))

(ert-deftest lispm-ui-algebra-alert-roles ()
  (let ((layout (lispm-ui-algebra-test--layout t)))
    (setf (nth 2 (cadr (plist-get layout :buttons))) 'cancel)
    (lispm-ui-algebra-test--reject duplicate-role (alert (button 1))
      (lispm-ui-alert-plan layout t)))
  (dolist (lispm-ui-look '(classic win3 os2 genera phosphor neon))
    (lispm-ui-algebra-test--reject role (alert (button 1))
      (lispm-ui-alert-plan
       (lispm-ui-alert-layout "A" nil '(("OK" 0 default) ("Oops" 1 unknown))) nil))))

(ert-deftest lispm-ui-algebra-alert-wrap-preserves-content ()
  (let* ((wide (concat (make-string 150 ?x) (make-string 75 ?界)))
         (buttons '(("确定" 1 default))))
    (cl-letf (((symbol-function 'string-pixel-width) (lambda (s) (* 8 (string-width s)))))
      (dolist (tty '(nil t))
        (let* ((layout (lispm-ui-alert--layout wide nil buttons tty))
               (lines (plist-get layout :message)))
          (should (> (length lines) 1))
          (should (equal wide (apply #'concat lines)))
          (should (lispm-ui-alert-plan-p (lispm-ui-alert-plan layout tty)))
          (setf (plist-get layout :message) (list wide))
          (lispm-ui-algebra-test--reject width (alert message 0)
            (lispm-ui-alert-plan layout tty)))))))

(ert-deftest lispm-ui-algebra-alert-centered-long-buttons ()
  (let ((long (make-string 50 ?A)))
    (cl-letf (((symbol-function 'string-pixel-width) (lambda (s) (* 8 (string-width s)))))
      (dolist (lispm-ui-look '(win3 os2 genera))
        (let ((layout (lispm-ui-alert-layout "Title" nil
                                             (list (list long 0 'cancel) (list long 1 'default)))))
          (should (> (plist-get layout :width) 800))
          (should (lispm-ui-alert-plan-p (lispm-ui-alert-plan layout nil))))))))

(ert-deftest lispm-ui-algebra-alert-reject-before-publish ()
  (let (opened)
    (cl-letf (((symbol-function 'lispm-ui-popup-make-frame)
               (lambda (&rest _) (setq opened t) (error "Unexpected popup"))))
      (lispm-ui-algebra-test--reject duplicate-role (alert (button 1))
        (lispm-ui-alert-open 'note "Title" '(("Save" 0 default) ("OK" 1 default))))
      (should-not opened))))

(ert-deftest lispm-ui-algebra-alert-in-place-input-change ()
  (let* ((message (copy-sequence "A"))
         (buttons (list (list (copy-sequence "OK") 0 'default)))
         (before (lispm-ui-alert--inputs message nil buttons t)))
    (aset message 0 ?Z)
    (should-not (lispm-ui-alert--same-inputs-p
                 before (lispm-ui-alert--inputs message nil buttons t)))
    (aset message 0 ?A)
    (aset (caar buttons) 0 ?X)
    (should-not (lispm-ui-alert--same-inputs-p
                 before (lispm-ui-alert--inputs message nil buttons t)))))

(provide 'lispm-ui-algebra-test)
;;; lispm-ui-algebra-test.el ends here
