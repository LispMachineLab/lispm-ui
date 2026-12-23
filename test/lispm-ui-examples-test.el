;;; lispm-ui-examples-test.el --- Tests for standalone lispm-ui examples -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Verify that every standalone example under `examples/' loads, renders,
;; and executes interactive workflows with ONLY `lispm-ui' on `load-path'.

;;; Code:

(require 'ert)
(require 'lispm-ui)

(defconst lispm-ui-examples-test--dir
  (expand-file-name
   "../examples"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Directory containing standalone `lispm-ui' examples.")

(load (expand-file-name "hello-counter.el" lispm-ui-examples-test--dir) nil 'nomessage)
(load (expand-file-name "settings-form.el" lispm-ui-examples-test--dir) nil 'nomessage)
(load (expand-file-name "notes-app.el" lispm-ui-examples-test--dir) nil 'nomessage)

(defmacro lispm-ui-examples-test--with-clean-look (&rest body)
  "Run BODY and restore `lispm-ui-look', `lispm-ui-current-palette', and faces."
  (declare (indent 0))
  `(let ((orig-look lispm-ui-look)
         (orig-pal lispm-ui-current-palette))
     (unwind-protect
         (progn ,@body)
       (lispm-ui-look-set orig-look)
       (if orig-pal
           (lispm-ui-palette-apply-preset orig-pal)
         (setq lispm-ui-current-palette nil)
         (lispm-ui-signal-set lispm-ui-palette-signal nil)
         (dolist (face '(lispm-ui-title lispm-ui-title-inactive lispm-ui-small
                         lispm-ui-field lispm-ui-field-focused
                         lispm-ui-button lispm-ui-button-pressed
                         lispm-ui-menu-item lispm-ui-menu-item-highlight
                         lispm-ui-menu-item-disabled))
           (face-spec-recalc face nil))))))

(ert-deftest lispm-ui-examples-hello-counter-works-standalone ()
  "Counter example launches, increments, decrements, and resets reactively."
  (lispm-ui-examples-test--with-clean-look
    (let ((app nil))
      (unwind-protect
          (save-window-excursion
            (setq app (lispm-ui-example-counter))
            (should (lispm-kit-app-instance-p app))
            (with-current-buffer (lispm-kit-app-instance-buffer app)
              (should (string-match-p "3 / 10" (buffer-string)))
              (call-interactively #'lispm-ui-example-counter-inc)
              (call-interactively #'lispm-ui-example-counter-inc)
              (should (= (plist-get (lispm-kit-app-state app) :count) 5))
              (should (string-match-p "5 / 10" (buffer-string)))
              (call-interactively #'lispm-ui-example-counter-dec)
              (should (= (plist-get (lispm-kit-app-state app) :count) 4))
              (call-interactively #'lispm-ui-example-counter-reset)
              (should (= (plist-get (lispm-kit-app-state app) :count) 0))))
        (lispm-ui-toast-clear)
        (when (and app (buffer-live-p (lispm-kit-app-instance-buffer app)))
          (kill-buffer (lispm-kit-app-instance-buffer app)))))))

(ert-deftest lispm-ui-examples-settings-form-validates-and-submits ()
  "Settings form example validates conditional fields and submits values."
  (lispm-ui-examples-test--with-clean-look
    (let* ((submitted nil)
           (buf (lispm-ui-example-settings-form (lambda (vals) (setq submitted vals)))))
      (unwind-protect
          (with-current-buffer buf
            (should (equal (lispm-ui-form-value 'name) "demo-app"))
            (should (eq (lispm-ui-form-value 'mode) 'local))
            ;; Collapsible Appearance section starts collapsed.
            (should (lispm-ui-form-section-collapsed-p 'advanced))
            (lispm-ui-form-toggle-section 'advanced)
            (should-not (lispm-ui-form-section-collapsed-p 'advanced))
            ;; Remote mode requires an https:// endpoint.
            (lispm-ui-form-set 'mode 'remote)
            (lispm-ui-form-set 'endpoint "http://insecure.local")
            (should-error (lispm-ui-form-submit) :type 'user-error)
            (lispm-ui-form-set 'endpoint "https://api.example.com")
            (lispm-ui-form-submit)
            (should (equal (alist-get 'endpoint submitted) "https://api.example.com"))
            (should (= (alist-get 'workers submitted) 4)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest lispm-ui-examples-notes-app-master-detail-navigation ()
  "Notes example supports sidebar rendering, adding notes, and route history."
  (lispm-ui-examples-test--with-clean-look
    (let ((app nil))
      (unwind-protect
          (save-window-excursion
            (setq app (lispm-ui-example-notes))
            (should (lispm-kit-app-instance-p app))
            (with-current-buffer (lispm-kit-app-instance-buffer app)
              (should (string-match-p "Welcome to LispM UI" (buffer-string)))
              ;; Add a new note and verify both main and sidebar buffers update.
              (lispm-ui-example-notes-add "Custom Note" "Hello from standalone app.")
              (should (string-match-p "Custom Note" (buffer-string)))
              (let ((sbuf (alist-get 'sidebar (lispm-kit-app-instance-side-buffers app))))
                (should (buffer-live-p sbuf))
                (with-current-buffer sbuf
                  (should (or (string-match-p "Custom Note" (buffer-string))
                              (cl-loop for pos from (point-min) below (point-max)
                                       thereis (equal (get-text-property pos 'lispm-ui-label)
                                                      "Custom Note"))))))
              ;; Navigate to detail route and back.
              (call-interactively #'lispm-ui-example-notes-inspect)
              (should (string-match-p "Inspecting: Custom Note" (buffer-string)))
              (call-interactively #'lispm-ui-example-notes-back)
              (should (eq (plist-get (lispm-kit-app-current-route app) :route) 'index))))
        (lispm-ui-toast-clear)
        (when (and app (buffer-live-p (lispm-kit-app-instance-buffer app)))
          (kill-buffer (lispm-kit-app-instance-buffer app)))))))

(provide 'lispm-ui-examples-test)
;;; lispm-ui-examples-test.el ends here
