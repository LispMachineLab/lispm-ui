;;; lispm-package-bootstrap.el --- Standalone app startup files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Generate the isolated early-init and init files embedded in an app bundle.

;;; Code:

(require 'lispm-package-spec)

;;;; Generated Bootstrap Files (Pure)

(defun lispm-package--render-early-init (spec)
  "Return the generated `early-init.el' source string for SPEC."
  (let ((title (lispm-package-spec-name spec)))
    (concat
     ";;; early-init.el --- Standalone LispM UI early init -*- lexical-binding: t; -*-\n\n"
     "(setq package-enable-at-startup nil\n"
     "      inhibit-default-init t\n"
     "      inhibit-startup-screen t\n"
     "      inhibit-startup-echo-area-message t\n"
     "      initial-scratch-message nil\n"
     "      frame-inhibit-implied-resize t)\n\n"
     "(push '(tool-bar-lines . 0) default-frame-alist)\n"
     "(push '(vertical-scroll-bars . nil) default-frame-alist)\n"
     (format "(push '(title . %S) default-frame-alist)\n" title)
     "(unless noninteractive\n"
     "  (when (fboundp 'tool-bar-mode) (tool-bar-mode -1))\n"
     "  (when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))\n"
     (format "  (modify-frame-parameters nil (list (cons 'title %S))))\n\n" title)
     "(let* ((init-dir (file-name-directory (or load-file-name buffer-file-name)))\n"
     "       (app-root (file-name-directory (directory-file-name init-dir)))\n"
     "       (contents-true (file-name-as-directory\n"
     "                       (file-truename (expand-file-name \"../..\" app-root))))\n"
     "       (bundle-lisp-true (file-name-as-directory\n"
     "                          (expand-file-name \"Resources/lisp\" contents-true)))\n"
     "       (lisp-root (expand-file-name \"lisp\" app-root))\n"
     "       (app-dir (expand-file-name \"app\" lisp-root))\n"
     "       (deps-dir (expand-file-name \"deps\" lisp-root))\n"
     "       (ui-dir (expand-file-name \"lispm-ui\" lisp-root))\n"
     "       (extra (list app-dir deps-dir ui-dir))\n"
     "       (walk nil))\n"
     "  (setq walk\n"
     "        (lambda (dir)\n"
     "          (when (file-directory-p dir)\n"
     "            (dolist (child (directory-files dir t \"\\\\`[^.]\"))\n"
     "              (when (file-directory-p child)\n"
     "                (setq extra (append extra (list child)))\n"
     "                (funcall walk child))))))\n"
     "  (funcall walk ui-dir)\n"
     "  (funcall walk app-dir)\n"
     "  (funcall walk deps-dir)\n"
     "  (setq load-path\n"
     "        (append extra\n"
     "                (seq-filter\n"
     "                 (lambda (dir)\n"
     "                   (when (stringp dir)\n"
     "                     (let ((true-dir (file-name-as-directory\n"
     "                                      (or (ignore-errors (file-truename dir)) dir))))\n"
     "                       (or (string-prefix-p bundle-lisp-true true-dir)\n"
     "                           (not (or (string-match-p \"[/\\\\\\\\]site-lisp\\\\(?:[/\\\\\\\\]\\\\|\\\\'\\\\)\" true-dir)\n"
     "                                    (string-match-p \"[/\\\\\\\\]\\\\.emacs\\\\.d\\\\(?:[/\\\\\\\\]\\\\|\\\\'\\\\)\" true-dir)\n"
     "                                    (string-match-p \"[/\\\\\\\\]\\\\.config[/\\\\\\\\]emacs\\\\(?:[/\\\\\\\\]\\\\|\\\\'\\\\)\" true-dir)))))))\n"
     "                 load-path))))\n")))

(defun lispm-package--render-init (spec load-files)
  "Return the generated `init.el' source string for SPEC and LOAD-FILES."
  (let ((bundle-id (lispm-package-spec-bundle-id spec))
        (entry (lispm-package-spec-entry spec))
        (look (lispm-package-spec-look spec)))
    (concat
     ";;; init.el --- Standalone LispM UI bootstrap -*- lexical-binding: t; -*-\n\n"
     "(let* ((init-dir (file-name-directory (or load-file-name buffer-file-name)))\n"
     "       (app-root (file-name-as-directory\n"
     "                  (file-name-directory (directory-file-name init-dir))))\n"
     "       (resources-dir (file-name-as-directory\n"
     "                       (expand-file-name \"resources\" app-root)))\n"
     "       (env-state (getenv \"LISPM_APP_STATE_DIR\"))\n"
     (format "       (bundle-id %S)\n" bundle-id)
     "       (state-dir (file-name-as-directory\n"
     "                   (cond\n"
     "                    ((and env-state (not (string-empty-p env-state)))\n"
     "                     (expand-file-name env-state))\n"
     "                    ((eq system-type 'darwin)\n"
     "                     (expand-file-name\n"
     "                      bundle-id\n"
     "                      (expand-file-name \"Library/Application Support\"\n"
     "                                        (or (getenv \"HOME\") \"~\"))))\n"
     "                    (t\n"
     "                     (expand-file-name\n"
     "                      bundle-id\n"
     "                      (or (getenv \"XDG_DATA_HOME\")\n"
     "                          (expand-file-name \".local/share\"\n"
     "                                            (or (getenv \"HOME\") \"~\")))))))))\n"
     "  (unless (file-directory-p state-dir)\n"
     "    (make-directory state-dir t))\n"
     "  (setq user-emacs-directory state-dir\n"
     "        default-directory state-dir\n"
     "        custom-file (expand-file-name \"custom.el\" state-dir)\n"
     "        auto-save-list-file-prefix\n"
     "        (expand-file-name \"auto-save-list/.saves-\" state-dir))\n"
     "  (when (and (fboundp 'startup-redirect-eln-cache)\n"
     "             (bound-and-true-p native-comp-eln-load-path))\n"
     "    (startup-redirect-eln-cache (expand-file-name \"eln-cache\" state-dir)))\n"
     "  (require 'lispm-ui)\n"
     "  (setq lispm-kit-app-bundle-directory app-root\n"
     "        lispm-kit-app-resources-directory resources-dir\n"
     "        lispm-kit-app-state-directory state-dir)\n"
     (if look
         (format "  (lispm-ui-look-apply '%S)\n" look)
       "")
     (mapconcat
      (lambda (rel)
        (concat
         (format "  (let* ((target (expand-file-name %S (expand-file-name \"lisp/app\" app-root)))\n"
                 rel)
         "         (true-stem (file-name-sans-extension (file-truename target)))\n"
         "         (already-loaded\n"
         "          (cl-some (lambda (entry)\n"
         "                     (and (stringp (car entry))\n"
         "                          (equal (file-name-sans-extension (file-truename (car entry)))\n"
         "                                 true-stem)))\n"
         "                   load-history)))\n"
         "    (unless already-loaded\n"
         "      (load target nil 'nomessage)))\n"))
      load-files "")
     ")\n\n"
     "(defun lispm-app--launch-standalone ()\n"
     "  \"Launch the packaged LispM UI application entry point.\"\n"
     (format "  (let ((entry '%S))\n" entry)
     "    (cond\n"
     "     ((and (boundp 'lispm-kit-app--registry)\n"
     "           (hash-table-p lispm-kit-app--registry)\n"
     "           (gethash entry lispm-kit-app--registry))\n"
     "      (lispm-kit-app-launch entry))\n"
     "     ((commandp entry)\n"
     "      (call-interactively entry))\n"
     "     ((fboundp entry)\n"
     "      (funcall entry))\n"
     "     (t\n"
     "      (error \"Packaged entry point `%S' is not defined\" entry)))\n"
     "    (when (and (not (one-window-p t))\n"
     "               (get-buffer \"*scratch*\"))\n"
     "      (when-let* ((sw (get-buffer-window \"*scratch*\")))\n"
     "        (unless (eq sw (selected-window))\n"
     "          (delete-window sw))))))\n\n"
     "(add-hook 'emacs-startup-hook #'lispm-app--launch-standalone)\n")))

(provide 'lispm-package-bootstrap)
;;; lispm-package-bootstrap.el ends here
