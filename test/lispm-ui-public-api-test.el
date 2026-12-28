;;; lispm-ui-public-api-test.el --- Tests for public extension APIs -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying the public cross-repository extension APIs exported
;; by `lispm-ui' and their backwards-compatible internal aliases.

;;; Code:

(require 'ert)
(require 'lispm-ui)
(require 'lispm-ui-stage)

(ert-deftest lispm-ui-public-api-test-alert-wrap ()
  "Public `lispm-ui-alert-wrap' wraps text with or without FACE and aliases internal name."
  (should (eq (symbol-function 'lispm-ui-alert--wrap) #'lispm-ui-alert-wrap))
  (cl-letf (((symbol-function 'string-pixel-width)
             (lambda (s) (* 8 (length s)))))
    (let ((with-face (lispm-ui-alert-wrap "alpha beta gamma" 80 'lispm-ui-list))
          (no-face (lispm-ui-alert-wrap "alpha beta gamma" 80)))
      (should (equal with-face '("alpha beta" "gamma")))
      (should (equal no-face '("alpha beta" "gamma"))))))

(ert-deftest lispm-ui-public-api-test-alert-text ()
  "Public `lispm-ui-alert-text' renders a text alert box and aliases internal name."
  (should (eq (symbol-function 'lispm-ui-alert--text) #'lispm-ui-alert-text))
  (let ((lispm-ui-current-palette
         (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE")))
    (let ((rendered (lispm-ui-alert-text
                     'note "Saved" "All changes written."
                     '(("OK" ok default)) nil 'ok)))
      (should (stringp rendered))
      (should (string-match-p "Saved" rendered))
      (should (string-match-p "OK" rendered)))))

(ert-deftest lispm-ui-public-api-test-mouse-and-gui-action ()
  "Mouse source predicate and `lispm-ui-with-gui-action' evaluate once and restore state."
  (let ((lispm-ui--command-from-mouse t)
        (lispm-ui-in-gui-action nil)
        (eval-count 0))
    (should (lispm-ui-command-from-mouse-p))
    (lispm-ui-with-gui-action (progn (setq eval-count (1+ eval-count)) t)
      (should lispm-ui-in-gui-action)
      (should (lispm-ui-command-from-mouse-p)))
    (should (= eval-count 1))
    (should-not lispm-ui-in-gui-action)
    (should (lispm-ui-command-from-mouse-p))
    (lispm-ui-with-gui-action nil
      (should-not lispm-ui-in-gui-action)
      (should-not (lispm-ui-command-from-mouse-p)))
    (should (lispm-ui-command-from-mouse-p))
    (condition-case nil
        (lispm-ui-with-gui-action nil
          (error "boom"))
      (error nil))
    (should (lispm-ui-command-from-mouse-p))
    (lispm-ui-without-gui-action
      (should-not lispm-ui-in-gui-action)
      (should-not (lispm-ui-command-from-mouse-p)))))

(ert-deftest lispm-ui-public-api-test-form-props-fields-and-well ()
  "Public form accessors read/set props non-destructively and inspect fields."
  (should (eq (symbol-function 'lispm-ui-form--well) #'lispm-ui-form-well))
  (let ((buf (lispm-ui-form "Public API Form"
                            '((name :type text :label "Name" :value "Ada")
                              (role :type text :label "Role" :value "Engineer"))
                            :intro "Test intro")))
    (unwind-protect
        (progn
          (should (equal (lispm-ui-form-prop :intro buf) "Test intro"))
          (should-not (lispm-ui-form-prop :modal buf))
          (let ((before (buffer-local-value 'lispm-ui-form--props buf)))
            (should (eq (lispm-ui-form-set-prop :modal t buf) t))
            (should (eq (lispm-ui-form-prop :modal buf) t))
            (should-not (plist-get before :modal)))
          (should (lispm-ui-form-field-p 'name buf))
          (should (lispm-ui-form-field-p 'role buf))
          (should-not (lispm-ui-form-field-p 'missing buf))
          (let ((fields (lispm-ui-form-fields buf)))
            (should (= (length fields) 2))
            (should-not (eq fields (buffer-local-value 'lispm-ui-form--fields buf))))
          (with-current-buffer buf
            (goto-char (point-max))
            (lispm-ui-form-first-field)
            (should (< (point) (point-max)))
            (lispm-ui-form-redraw)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest lispm-ui-public-api-test-frp-batch-and-stage-timeout ()
  "Public FRP batching and stage timeout helpers flush once and alias internal names."
  (should (eq (symbol-function 'lispm-ui-frp--begin-batch) #'lispm-ui-frp-begin-batch))
  (should (eq (symbol-function 'lispm-ui-frp--end-batch) #'lispm-ui-frp-end-batch))
  (should (eq (symbol-function 'lispm-ui-stage--check-timeout)
              #'lispm-ui-stage-check-timeout))
  (let* ((a (lispm-ui-signal 1))
         (b (lispm-ui-signal 2))
         (runs 0)
         (eff (lispm-ui-effect (list a b)
                               (lambda (_x _y) (setq runs (1+ runs))))))
    (unwind-protect
        (progn
          (lispm-ui-frp-begin-batch)
          (lispm-ui-signal-set a 10)
          (lispm-ui-signal-set b 20)
          (should (= runs 0))
          (lispm-ui-frp-end-batch t)
          (should (= runs 1)))
      (lispm-ui-effect-dispose eff))))

(provide 'lispm-ui-public-api-test)
;;; lispm-ui-public-api-test.el ends here
