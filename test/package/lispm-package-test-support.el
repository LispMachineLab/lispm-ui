;;; lispm-package-test-support.el --- Fixtures for standalone app tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Create mock runtimes and run app startup in isolated batch Emacs processes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'lispm-kit-app)
(require 'lispm-package)

(defconst lispm-package-test--repo
  (file-name-as-directory
   (expand-file-name
    "../.."
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the `lispm-ui' repository.")

(defun lispm-package-test--make-mock-runtime (parent &optional version)
  "Create a minimal mock `Emacs.app' runtime in PARENT with VERSION."
  (let* ((app (expand-file-name "Emacs.app" parent))
         (contents (expand-file-name "Contents" app))
         (macos (expand-file-name "MacOS" contents))
         (emacs-bin (expand-file-name "Emacs" macos))
         (lisp (expand-file-name "Resources/lisp" contents))
         (lproj (expand-file-name "Resources/English.lproj" contents))
         (ver (or version "31.1")))
    (make-directory macos t)
    (make-directory lisp t)
    (make-directory lproj t)
    (with-temp-file emacs-bin
      (insert (format "#!/bin/sh\necho \"GNU Emacs %s\"\nexit 0\n" ver)))
    (unless (eq system-type 'windows-nt)
      (set-file-modes emacs-bin #o755))
    (with-temp-file (expand-file-name "InfoPlist.strings" lproj)
      (insert "CFBundleName = \"Emacs\";\nCFBundleShortVersionString = \"31.1\";\n"))
    (with-temp-file (expand-file-name "Info.plist" contents)
      (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
              "<plist version=\"1.0\">\n"
              "<dict>\n"
              "\t<key>CFBundleName</key>\n\t<string>Emacs</string>\n"
              "\t<key>CFBundleIdentifier</key>\n\t<string>org.gnu.Emacs</string>\n"
              (format "\t<key>CFBundleShortVersionString</key>\n\t<string>%s</string>\n" ver)
              "\t<key>CFBundleIconName</key>\n\t<string>Emacs</string>\n"
              "</dict>\n"
              "</plist>\n"))
    app))

(defun lispm-package-test--run-bundled-emacs (app-bundle home-dir state-dir eval-form)
  "Run a clean batch Emacs loading APP-BUNDLE's init files and EVAL-FORM.
Uses HOME-DIR and STATE-DIR for environment isolation and returns
`(EXIT-CODE . OUTPUT)'."
  (let* ((emacs-exe (expand-file-name invocation-name invocation-directory))
         (early (expand-file-name "Contents/Resources/app/init/early-init.el" app-bundle))
         (init (expand-file-name "Contents/Resources/app/init/init.el" app-bundle))
         (process-environment
          (append (list (concat "HOME=" home-dir)
                        (concat "LISPM_APP_STATE_DIR=" state-dir)
                        "EMACSLOADPATH="
                        "XDG_DATA_HOME=")
                  (seq-remove
                   (lambda (entry)
                     (string-match-p
                      "\\`\\(?:HOME\\|LISPM_APP_STATE_DIR\\|EMACSLOADPATH\\|XDG_DATA_HOME\\)="
                      entry))
                   process-environment))))
    (let ((default-directory home-dir))
      (with-temp-buffer
        (let ((code (call-process emacs-exe nil t nil
                                  "-Q" "--batch"
                                  "-l" early
                                  "-l" init
                                  "--eval" eval-form)))
          (cons code (buffer-string)))))))

(provide 'lispm-package-test-support)
;;; lispm-package-test-support.el ends here
