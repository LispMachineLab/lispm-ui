;;; lispm-ui-form-selection-test.el --- Literal prompt editing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise real modal widgets with keystrokes in the batch test window.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-ui-form)

(defun lispm-ui-form-selection-test--prompt (value selection edit &optional trim)
  "Read VALUE with SELECTION, running EDIT in the field, optionally with TRIM."
  (save-window-excursion
    (let ((lispm-ui-form-modal-show-function
           (lambda (buffer) (switch-to-buffer buffer) nil))
          (lispm-ui-form-prompt-function nil)
          (lispm-ui-current-palette nil)
          (lispm-ui-form-select-initial selection)
          (lispm-ui-form-preserve-spaces (not trim))
          (transient-mark-mode t)
          (delete-selection-mode nil))
      (cl-letf (((symbol-function 'recursive-edit)
                 (lambda ()
                   (should-not lispm-ui-form-select-initial)
                   (should-not lispm-ui-form-preserve-spaces)
                   (funcall edit)
                   (lispm-ui-form-submit))))
        (lispm-ui-form-prompt "Name:" :initial value)))))

(ert-deftest lispm-ui-form-selection-replaces-only-the-selected-prefix ()
  "Keep the suffix and literal spaces after replacing a Unicode stem."
  (should
   (equal (lispm-ui-form-selection-test--prompt
           " 图纸.txt " 3
           (lambda ()
             (should (equal " 图纸" (buffer-substring-no-properties
                                    (region-beginning) (region-end))))
             (execute-kbd-macro "Hi")))
          "Hi.txt ")))

(ert-deftest lispm-ui-form-selection-keeps-literal-spaces-separate-from-padding ()
  "Untouched or freshly typed spaces survive editing, redraw and submission."
  (should (equal (lispm-ui-form-selection-test--prompt " a " t #'ignore) " a "))
  (should
   (equal (lispm-ui-form-selection-test--prompt
           "old file" 500
           (lambda ()
             (execute-kbd-macro " new  ")
             (lispm-ui-form-redraw)
             (lispm-ui-form-select-field)
             (should (equal " new  " (buffer-substring-no-properties
                                       (region-beginning) (region-end))))))
          " new  "))
  (should (equal (lispm-ui-form-selection-test--prompt " a " nil #'ignore t)
                 "a")))

(ert-deftest lispm-ui-form-selection-padding-growth-is-not-input ()
  "Pasting a long name grows the widget without adding spaces to its value."
  (let ((long (concat (make-string 250 ?x) " ")))
    (should (equal (lispm-ui-form-selection-test--prompt
                    "" nil (lambda () (insert long) (insert "z")))
                   (concat long "z")))))

(ert-deftest lispm-ui-form-selection-clearing-a-field-does-not-keep-padding ()
  "Killing a line may remove its fixed-width padding along with the value."
  (let ((kill-ring nil)
        (interprogram-cut-function nil)
        (select-enable-clipboard nil))
    (should (equal (lispm-ui-form-selection-test--prompt
                    " old " nil
                    (lambda () (execute-kbd-macro (kbd "C-a C-k H i SPC"))))
                   "Hi "))))

(ert-deftest lispm-ui-form-selection-undo-restores-only-literal-text ()
  "Undo a deletion in a rename field without exposing its visual padding."
  (dolist (keys '("C-e DEL C-/" "C-a C-k C-/"))
    (let ((kill-ring nil)
          (interprogram-cut-function nil)
          (select-enable-clipboard nil))
      (should
       (equal (lispm-ui-form-selection-test--prompt
               "Orig.txt" 4 (lambda () (execute-kbd-macro (kbd keys))))
              "Orig.txt")))))

(ert-deftest lispm-ui-form-selection-kill-yank-preserves-exact-spaces ()
  "Keep intentional spaces through kill and yank, excluding field decoration."
  (let ((kill-ring nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (select-enable-clipboard nil)
        (name " Orig.txt  "))
    (should
     (equal (lispm-ui-form-selection-test--prompt
             name nil
             (lambda ()
               (execute-kbd-macro (kbd "C-a C-k"))
               (should (equal (car kill-ring) name))
               (execute-kbd-macro (kbd "C-y"))))
            name))))

(ert-deftest lispm-ui-form-selection-appends-after-real-spaces ()
  "End-of-line stays inside the editable field, including when it starts empty."
  (dolist (name '("" "Orig.txt  "))
    (should
     (equal (lispm-ui-form-selection-test--prompt
             name nil (lambda () (execute-kbd-macro (kbd "C-e SPC x"))))
            (concat name " x")))))

(provide 'lispm-ui-form-selection-test)
;;; lispm-ui-form-selection-test.el ends here
