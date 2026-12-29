;;; lispm-package.el --- Standalone application packager for LispM UI -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Build relocatable standalone applications from LispM UI entry points,
;; starting with macOS `.app' bundles.
;;
;; A packaged app embeds a compatible GNU Emacs 30.1+ runtime, LispM UI,
;; the app's own Lisp sources, declared dependencies, and read-only
;; resources.  It launches with an isolated `load-path' and app-specific
;; writable state under ~/Library/Application Support/<bundle-id>/ (or
;; $LISPM_APP_STATE_DIR), independent of user Emacs init files and the
;; build machine's checkout.
;;
;; Batch usage:
;;
;;   Emacs command:
;;   `emacs' -Q --batch -L . -l lispm-ui -l lispm-package -f lispm-package-batch-build -- \
;;     --manifest app.eld --runtime /Applications/Emacs.app --output dist/

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-ui-base)

;;;; Conditions

(define-error 'lispm-package-error "LispM package error")
(define-error 'lispm-package-validation-error
              "Invalid LispM package specification" 'lispm-package-error)
(define-error 'lispm-package-missing-asset-error
              "Missing LispM package dependency or asset" 'lispm-package-error)
(define-error 'lispm-package-runtime-error
              "Invalid or incompatible Emacs runtime" 'lispm-package-error)
(define-error 'lispm-package-build-error
              "Failed to build standalone bundle" 'lispm-package-error)

;;;; Data Model & Predicates

(defconst lispm-package-minimum-emacs-version "30.1"
  "Minimum GNU Emacs version required by packaged LispM UI applications.")

(cl-defstruct (lispm-package-spec
               (:constructor lispm-package-spec--create)
               (:copier nil)
               (:predicate lispm-package-spec-p))
  name
  bundle-id
  (version "0.1.0" :type string)
  icon
  entry
  entry-file
  (files nil :type list)
  (dependencies nil :type list)
  (resources nil :type list)
  look
  (base-dir default-directory :type string))

(defun lispm-package-macos-p ()
  "Return non-nil when running on macOS."
  (eq system-type 'darwin))

(defun lispm-package-valid-name-p (name)
  "Return non-nil when NAME is a valid standalone application name."
  (and (stringp name)
       (not (string-empty-p (string-trim name)))
       (not (member name '("." "..")))
       (not (string-match-p "[/\\\\:\0]" name))))

(defun lispm-package-valid-bundle-id-p (bundle-id)
  "Return non-nil when BUNDLE-ID is a valid reverse-DNS bundle identifier."
  (and (stringp bundle-id)
       (string-match-p "\\`[A-Za-z0-9-]+\\(?:\\.[A-Za-z0-9-]+\\)+\\'" bundle-id)
       t))

(defun lispm-package-safe-relative-path-p (path)
  "Return non-nil when PATH is a safe relative destination path.
Rejects empty strings, absolute paths, drive-prefixed paths, and `..' segments."
  (and (stringp path)
       (not (string-empty-p path))
       (not (file-name-absolute-p path))
       (not (string-prefix-p "/" path))
       (not (string-prefix-p "\\" path))
       (not (string-match-p "\\`[A-Za-z]:" path))
       (not (member ".." (split-string path "[/\\\\]" t)))))

(defun lispm-package--executable-name (spec)
  "Return the macOS `CFBundleExecutable' name for SPEC.
Avoids colliding with the embedded `Emacs' binary on case-insensitive volumes."
  (let ((name (lispm-package-spec-name spec)))
    (if (string-equal-ignore-case name "Emacs")
        "EmacsLauncher"
      name)))

(defun lispm-package--normalize-resource (entry)
  "Normalize resource ENTRY into a `(SOURCE . RELATIVE-DEST)' cons cell."
  (let ((pair
         (cond
          ((stringp entry)
           (cons entry (file-name-nondirectory (directory-file-name entry))))
          ((and (consp entry) (stringp (car entry)) (stringp (cdr entry)))
           (cons (car entry) (cdr entry)))
          (t
           (signal 'lispm-package-validation-error
                   (list (format "Invalid resource entry (expected path or (SRC . DEST)): %S"
                                 entry)))))))
    (unless (lispm-package-safe-relative-path-p (cdr pair))
      (signal 'lispm-package-validation-error
              (list (format "Resource destination must be a safe relative path: %S"
                            (cdr pair)))))
    pair))

(defun lispm-package--normalize-path-list (label value)
  "Validate VALUE as a list of non-empty strings for LABEL and copy it."
  (unless (listp value)
    (signal 'lispm-package-validation-error
            (list (format "%s must be a list of paths, got: %S" label value))))
  (mapcar (lambda (item)
            (unless (and (stringp item) (not (string-empty-p item)))
              (signal 'lispm-package-validation-error
                      (list (format "%s path must be a non-empty string, got: %S"
                                    label item))))
            item)
          value))

(defun lispm-package-make-spec (plist &optional base-dir)
  "Construct and validate a `lispm-package-spec' from PLIST and BASE-DIR.
Supported keys: `:name', `:bundle-id', `:version', `:icon', `:entry',
`:entry-file', `:files', `:dependencies', `:resources', `:look', `:base-dir'."
  (unless (and (listp plist) (zerop (mod (length plist) 2)))
    (signal 'lispm-package-validation-error
            (list "Package manifest must be a property list")))
  (let* ((name (plist-get plist :name))
         (bundle-id (plist-get plist :bundle-id))
         (version (or (plist-get plist :version) "0.1.0"))
         (icon (plist-get plist :icon))
         (entry (plist-get plist :entry))
         (entry-file (plist-get plist :entry-file))
         (files (lispm-package--normalize-path-list
                 ":files" (plist-get plist :files)))
         (deps (lispm-package--normalize-path-list
                ":dependencies" (plist-get plist :dependencies)))
         (raw-res (plist-get plist :resources))
         (look (plist-get plist :look))
         (root (file-name-as-directory
                (expand-file-name
                 (or (plist-get plist :base-dir) base-dir default-directory)))))
    (unless (lispm-package-valid-name-p name)
      (signal 'lispm-package-validation-error
              (list (format "Invalid :name %S" name))))
    (unless (lispm-package-valid-bundle-id-p bundle-id)
      (signal 'lispm-package-validation-error
              (list (format "Invalid :bundle-id %S (expected reverse-DNS like org.example.app)"
                            bundle-id))))
    (unless (and (stringp version) (not (string-empty-p version)))
      (signal 'lispm-package-validation-error
              (list (format "Invalid :version %S" version))))
    (when (and icon (not (and (stringp icon) (not (string-empty-p icon)))))
      (signal 'lispm-package-validation-error
              (list (format "Invalid :icon %S" icon))))
    (unless (and (symbolp entry) entry (not (keywordp entry)))
      (signal 'lispm-package-validation-error
              (list (format "Invalid :entry %S (expected a Lisp command or app symbol)"
                            entry))))
    (when (and entry-file
               (not (and (stringp entry-file) (not (string-empty-p entry-file)))))
      (signal 'lispm-package-validation-error
              (list (format "Invalid :entry-file %S" entry-file))))
    (when (and look (not (symbolp look)))
      (signal 'lispm-package-validation-error
              (list (format "Invalid :look %S (expected a symbol)" look))))
    (unless (listp raw-res)
      (signal 'lispm-package-validation-error
              (list (format ":resources must be a list, got: %S" raw-res))))
    (lispm-package-spec--create
     :name name
     :bundle-id bundle-id
     :version version
     :icon icon
     :entry entry
     :entry-file entry-file
     :files files
     :dependencies deps
     :resources (mapcar #'lispm-package--normalize-resource raw-res)
     :look look
     :base-dir root)))

(defun lispm-package-read-manifest (file)
  "Read a package manifest `.eld' plist from FILE.
Return a validated `lispm-package-spec'."
  (let ((expanded (expand-file-name file)))
    (unless (file-readable-p expanded)
      (signal 'lispm-package-missing-asset-error
              (list (format "Manifest file not found or unreadable: %s" expanded))))
    (let ((form (condition-case err
                    (with-temp-buffer
                      (insert-file-contents expanded)
                      (goto-char (point-min))
                      (read (current-buffer)))
                  (error
                   (signal 'lispm-package-validation-error
                           (list (format "Failed to read manifest %s: %s"
                                         expanded (error-message-string err))))))))
      (lispm-package-make-spec form (file-name-directory expanded)))))

;;;; Preflight Validation

(defun lispm-package--resolve-path (path base-dir)
  "Expand PATH relative to BASE-DIR."
  (expand-file-name path base-dir))

(defun lispm-package--collect-missing-assets (spec)
  "Return a list of `(KIND . EXPANDED-PATH)' pairs for missing assets in SPEC."
  (let* ((base (lispm-package-spec-base-dir spec))
         (checks nil))
    (when-let* ((icon (lispm-package-spec-icon spec)))
      (push (cons "icon" (lispm-package--resolve-path icon base)) checks))
    (when-let* ((entry-file (lispm-package-spec-entry-file spec)))
      (push (cons "entry-file" (lispm-package--resolve-path entry-file base)) checks))
    (dolist (f (lispm-package-spec-files spec))
      (push (cons "file" (lispm-package--resolve-path f base)) checks))
    (dolist (dep (lispm-package-spec-dependencies spec))
      (push (cons "dependency" (lispm-package--resolve-path dep base)) checks))
    (dolist (res (lispm-package-spec-resources spec))
      (push (cons "resource" (lispm-package--resolve-path (car res) base)) checks))
    (seq-filter (lambda (pair) (not (file-exists-p (cdr pair))))
                (nreverse checks))))

(defun lispm-package-validate-spec (spec)
  "Verify that all declared assets and dependencies in SPEC exist on disk.
Signal `lispm-package-missing-asset-error' naming every missing item."
  (cl-check-type spec lispm-package-spec)
  (let ((missing (lispm-package--collect-missing-assets spec)))
    (when missing
      (let ((details (mapconcat (lambda (pair)
                                  (format "  - %s: %s" (car pair) (cdr pair)))
                                missing "\n")))
        (signal 'lispm-package-missing-asset-error
                (list (format "Missing declared dependencies or assets:\n%s"
                              details))))))
  (when-let* ((icon (lispm-package-spec-icon spec)))
    (let ((resolved (lispm-package--resolve-path
                     icon (lispm-package-spec-base-dir spec))))
      (when (file-directory-p resolved)
        (signal 'lispm-package-validation-error
                (list (format "Icon path must be a file, not a directory: %s"
                              resolved))))))
  t)

(defun lispm-package--extract-emacs-version (text)
  "Extract the major.minor version string from Emacs version output TEXT."
  (when (and (stringp text)
             (string-match "GNU Emacs \\([0-9]+\\(?:\\.[0-9]+\\)+\\)" text))
    (match-string 1 text)))

(defun lispm-package--probe-runtime-version (emacs-bin plist-file)
  "Return the Emacs version string for EMACS-BIN or PLIST-FILE, or nil.
On macOS, signal `lispm-package-runtime-error' when EMACS-BIN fails to run."
  (if (lispm-package-macos-p)
      (with-temp-buffer
        (let ((status (condition-case err
                          (call-process emacs-bin nil t nil "--version")
                        (file-error
                         (signal 'lispm-package-runtime-error
                                 (list (format "Failed to execute Emacs runtime %s: %s"
                                               emacs-bin
                                               (error-message-string err))))))))
          (unless (eql status 0)
            (signal 'lispm-package-runtime-error
                    (list (format "Emacs runtime %s failed --version probe (exit %s)"
                                  emacs-bin status))))
          (lispm-package--extract-emacs-version (buffer-string))))
    (when (file-readable-p plist-file)
      (with-temp-buffer
        (insert-file-contents plist-file)
        (when (re-search-forward
               "<key>CFBundleShortVersionString</key>[[:space:]\n]*<string>\\([0-9]+\\(?:\\.[0-9]+\\)+\\)</string>"
               nil t)
          (match-string 1))))))

(defun lispm-package-validate-runtime (runtime)
  "Verify that RUNTIME is a compatible macOS Emacs.app bundle.
Signal `lispm-package-runtime-error' when required pieces are missing,
the Emacs binary is not a regular executable, or the Emacs version cannot
be confirmed to meet `lispm-package-minimum-emacs-version'."
  (let* ((root (and (stringp runtime) (expand-file-name runtime)))
         (emacs-bin (and root (expand-file-name "Contents/MacOS/Emacs" root)))
         (plist (and root (expand-file-name "Contents/Info.plist" root)))
         (lisp-dir (and root (expand-file-name "Contents/Resources/lisp" root))))
    (unless (and root (file-directory-p root))
      (signal 'lispm-package-runtime-error
              (list (format "Emacs runtime directory not found: %S" runtime))))
    (let ((missing (delq nil
                         (list (unless (file-exists-p emacs-bin)
                                 (format "Contents/MacOS/Emacs (%s)" emacs-bin))
                               (unless (file-exists-p plist)
                                 (format "Contents/Info.plist (%s)" plist))
                               (unless (file-directory-p lisp-dir)
                                 (format "Contents/Resources/lisp (%s)" lisp-dir))))))
      (when missing
        (signal 'lispm-package-runtime-error
                (list (format "Incomplete Emacs.app runtime at %s; missing: %s"
                              root (string-join missing ", "))))))
    (unless (file-regular-p emacs-bin)
      (signal 'lispm-package-runtime-error
              (list (format "Emacs binary is not a regular file: %s" emacs-bin))))
    (when (and (not (eq system-type 'windows-nt))
               (not (file-executable-p emacs-bin)))
      (signal 'lispm-package-runtime-error
              (list (format "Emacs binary is not executable: %s" emacs-bin))))
    (let ((ver (lispm-package--probe-runtime-version emacs-bin plist)))
      (unless ver
        (signal 'lispm-package-runtime-error
                (list (format "Cannot determine Emacs version for runtime: %s" root))))
      (when (version< ver lispm-package-minimum-emacs-version)
        (signal 'lispm-package-runtime-error
                (list (format "Emacs runtime %s is version %s; requires %s or newer"
                              root ver lispm-package-minimum-emacs-version)))))
    root))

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

;;;; Info.plist Manipulation

(defun lispm-package--xml-escape (text)
  "Escape XML special characters in TEXT."
  (let ((s (replace-regexp-in-string "&" "&amp;" text t t)))
    (setq s (replace-regexp-in-string "<" "&lt;" s t t))
    (setq s (replace-regexp-in-string ">" "&gt;" s t t))
    (setq s (replace-regexp-in-string "\"" "&quot;" s t t))
    s))

(defun lispm-package--plist-entries (spec)
  "Return an alist of Info.plist `(KEY . VALUE)' strings for SPEC."
  (let* ((name (lispm-package-spec-name spec))
         (ver (lispm-package-spec-version spec))
         (entries `(("CFBundleName" . ,name)
                    ("CFBundleDisplayName" . ,name)
                    ("CFBundleIdentifier" . ,(lispm-package-spec-bundle-id spec))
                    ("CFBundleShortVersionString" . ,ver)
                    ("CFBundleVersion" . ,ver)
                    ("CFBundleExecutable" . ,(lispm-package--executable-name spec))
                    ("CFBundleGetInfoString" . ,(format "%s %s" name ver)))))
    (when-let* ((icon (lispm-package-spec-icon spec)))
      (setq entries
            (append entries
                    (list (cons "CFBundleIconFile"
                                (file-name-nondirectory icon))))))
    entries))

(defun lispm-package--update-plist-with-plutil (plist-file entries delete-keys)
  "Update PLIST-FILE using macOS `plutil' with ENTRIES and DELETE-KEYS."
  (let ((plutil "/usr/bin/plutil"))
    (dolist (key delete-keys)
      (call-process plutil nil nil nil "-remove" key plist-file))
    (dolist (pair entries)
      (lispm-package--run-tool
       plutil
       (list "-replace" (car pair) "-string" (cdr pair) plist-file)
       (format "Updating Info.plist key %s" (car pair))))))

(defun lispm-package--update-plist-xml (plist-file entries delete-keys)
  "Update XML PLIST-FILE in pure Emacs Lisp with ENTRIES and DELETE-KEYS."
  (with-temp-buffer
    (insert-file-contents plist-file)
    (dolist (key (append delete-keys (mapcar #'car entries)))
      (goto-char (point-min))
      (let ((rx (format "[ \t]*<key>%s</key>[[:space:]\n]*<string>[^<]*</string>[ \t]*\n?"
                        (regexp-quote key))))
        (while (re-search-forward rx nil t)
          (replace-match "" t t))))
    (goto-char (point-max))
    (unless (re-search-backward "</dict>" nil t)
      (signal 'lispm-package-build-error
              (list (format "Malformed Info.plist (missing </dict>): %s"
                            plist-file))))
    (dolist (pair entries)
      (insert (format "\t<key>%s</key>\n\t<string>%s</string>\n"
                      (lispm-package--xml-escape (car pair))
                      (lispm-package--xml-escape (cdr pair)))))
    (write-region (point-min) (point-max) plist-file nil 'silent)))

(defun lispm-package--update-info-plist (plist-file spec)
  "Update PLIST-FILE with metadata from SPEC."
  (let ((entries (lispm-package--plist-entries spec))
        (delete-keys (when (lispm-package-spec-icon spec)
                       '("CFBundleIconName"))))
    (if (and (lispm-package-macos-p)
             (file-executable-p "/usr/bin/plutil"))
        (lispm-package--update-plist-with-plutil plist-file entries delete-keys)
      (lispm-package--update-plist-xml plist-file entries delete-keys))))

;;;; Filesystem & External Tool Boundaries

(defun lispm-package--run-tool (program args description)
  "Run external PROGRAM with ARGS for DESCRIPTION.
Signal `lispm-package-build-error' on non-zero exit or spawn failure."
  (with-temp-buffer
    (let ((status (condition-case err
                      (apply #'call-process program nil t nil args)
                    (file-error
                     (signal 'lispm-package-build-error
                             (list (format "%s: cannot execute %s (%s)"
                                           description program
                                           (error-message-string err))))))))
      (unless (eql status 0)
        (signal 'lispm-package-build-error
                (list (format "%s failed (exit %s):\n%s"
                              description status
                              (string-trim (buffer-string)))))))))

(defun lispm-package--case-insensitive-dir-p (dir)
  "Return non-nil when DIR resides on a case-insensitive filesystem."
  (if (not (and (stringp dir) (file-directory-p dir)))
      (memq system-type '(darwin windows-nt))
    (let ((probe (make-temp-file (expand-file-name ".lispm-case-" dir))))
      (unwind-protect
          (let* ((leaf (file-name-nondirectory probe))
                 (swapped (if (equal leaf (upcase leaf))
                              (downcase leaf)
                            (upcase leaf))))
            (and (not (equal leaf swapped))
                 (file-exists-p (expand-file-name swapped dir))))
        (ignore-errors (delete-file probe))))))

(defun lispm-package--canonical-path (path &optional case-insensitive)
  "Return a canonical absolute path for PATH, resolving existing ancestors.
Fold case when CASE-INSENSITIVE is non-nil."
  (let* ((expanded (directory-file-name (expand-file-name path)))
         (tail nil)
         (cur expanded))
    (while (and cur
                (not (file-exists-p cur))
                (let* ((dir (file-name-directory cur))
                       (parent (and dir (directory-file-name dir))))
                  (and parent (not (equal parent cur)))))
      (push (file-name-nondirectory cur) tail)
      (setq cur (directory-file-name (file-name-directory cur))))
    (let* ((resolved-base (if (file-exists-p cur) (file-truename cur) cur))
           (joined (cl-reduce (lambda (acc seg) (expand-file-name seg acc))
                              tail :initial-value resolved-base))
           (norm (directory-file-name (replace-regexp-in-string "\\\\" "/" joined))))
      (if case-insensitive (downcase norm) norm))))

(defun lispm-package--nearest-existing-ancestor (path)
  "Return the nearest existing directory or file at or above PATH."
  (let ((cur (directory-file-name (expand-file-name path))))
    (while (and cur
                (not (file-exists-p cur))
                (let* ((dir (file-name-directory cur))
                       (parent (and dir (directory-file-name dir))))
                  (and parent (not (equal parent cur)))))
      (setq cur (directory-file-name (file-name-directory cur))))
    (and cur (file-exists-p cur) cur)))

(defun lispm-package--ancestor-equals-p (child parent)
  "Return non-nil when CHILD or an existing ancestor is `file-equal-p' to PARENT."
  (when (and parent (file-exists-p parent))
    (let* ((nearest (lispm-package--nearest-existing-ancestor child))
           (cur (and nearest (directory-file-name (file-truename nearest))))
           (found nil))
      (while (and cur (not found))
        (if (file-equal-p cur parent)
            (setq found t)
          (let* ((dir (file-name-directory cur))
                 (next (and dir (directory-file-name dir))))
            (setq cur (and next (not (equal next cur)) next)))))
      found)))

(defun lispm-package--path-within-p (child parent &optional case-insensitive)
  "Return non-nil when CHILD equals or is inside PARENT.
Uses filesystem identity (`file-equal-p') across existing ancestors so
Unicode-equivalent spellings (NFC/NFD) and symlinks are caught accurately.
Fold case when CASE-INSENSITIVE is non-nil."
  (or (lispm-package--ancestor-equals-p child parent)
      (let ((c (lispm-package--canonical-path child case-insensitive))
            (p (lispm-package--canonical-path parent case-insensitive)))
        (or (equal c p)
            (string-prefix-p (concat p "/") c)))))

(defun lispm-package--paths-overlap-p (path-a path-b &optional case-insensitive)
  "Return non-nil when PATH-A and PATH-B are equal or nested inside each other.
Fold case when CASE-INSENSITIVE is non-nil."
  (or (lispm-package--path-within-p path-a path-b case-insensitive)
      (lispm-package--path-within-p path-b path-a case-insensitive)))

(defun lispm-package--collision-key (path case-insensitive)
  "Normalize relative destination PATH for collision detection.
Fold case when CASE-INSENSITIVE is non-nil."
  (let ((norm (replace-regexp-in-string "\\\\" "/" path)))
    (if case-insensitive (downcase norm) norm)))

(defun lispm-package--record-dest-file (dest root-dir source seen-files case-insensitive label)
  "Record DEST relative to ROOT-DIR in SEEN-FILES for SOURCE, checking collisions.
CASE-INSENSITIVE controls case folding and LABEL names the asset category."
  (when (and seen-files root-dir)
    (let* ((rel (file-relative-name (expand-file-name dest) (expand-file-name root-dir)))
           (key (lispm-package--collision-key rel case-insensitive)))
      (when-let* ((prev (gethash key seen-files)))
        (signal 'lispm-package-validation-error
                (list (format "Duplicate %s destination %S (%s vs %s)"
                              label rel prev source))))
      (when (or (file-exists-p dest) (file-symlink-p dest))
        (signal 'lispm-package-validation-error
                (list (format "Colliding %s destination already exists at %S (source %s)"
                              label rel source))))
      (puthash key source seen-files))))

(defun lispm-package--dir-excluded-p (target exclude-dirs case-insensitive)
  "Return non-nil when TARGET equals or lies within any entry in EXCLUDE-DIRS.
Uses filesystem identity (`file-equal-p') when both paths exist, falling back
to canonical comparison with CASE-INSENSITIVE folding."
  (let ((true-dir (lispm-package--canonical-path target case-insensitive)))
    (cl-some (lambda (ex)
               (or (and (file-exists-p ex)
                        (file-exists-p target)
                        (file-equal-p target ex))
                   (equal true-dir
                          (lispm-package--canonical-path ex case-insensitive))
                   (lispm-package--path-within-p target ex case-insensitive)))
             exclude-dirs)))

(defun lispm-package--copy-tree-deref (source dest &optional visited exclude-dirs
                                              seen-files root-dir case-insensitive label
                                              subtree-roots)
  "Copy SOURCE to DEST, dereferencing external symlinks and checking links.
VISITED tracks active directory truenames to prevent symlink cycles.
EXCLUDE-DIRS lists directory paths to skip during traversal.
SEEN-FILES, ROOT-DIR, CASE-INSENSITIVE, and LABEL enforce per-file collisions.
When SUBTREE-ROOTS is a `(SRC-ROOT . DEST-ROOT)' cons, relative symlinks whose
resolved targets stay inside SRC-ROOT are rebased onto DEST-ROOT."
  (let* ((is-link (file-symlink-p source))
         (target (if is-link (file-truename source) source)))
    (when (and is-link (not (file-exists-p target)))
      (signal 'lispm-package-missing-asset-error
              (list (format "Unresolved symbolic link %s -> %s" source is-link))))
    (let ((parent (file-name-directory (directory-file-name dest))))
      (when (and parent (not (file-directory-p parent)))
        (make-directory parent t)))
    (cond
     ((and is-link subtree-roots
           (not (file-name-absolute-p is-link))
           (lispm-package--ancestor-equals-p target (car subtree-roots))
           (not (lispm-package--dir-excluded-p target exclude-dirs case-insensitive)))
      (let* ((rel (file-relative-name target (file-truename (car subtree-roots))))
             (dest-target (if (equal rel ".")
                              (cdr subtree-roots)
                            (file-name-concat (cdr subtree-roots) rel)))
             (dest-parent (file-name-directory (directory-file-name dest)))
             (rebased (file-relative-name dest-target dest-parent)))
        (lispm-package--record-dest-file
         dest root-dir source seen-files case-insensitive (or label "file"))
        (make-symbolic-link rebased dest t)))
     ((file-directory-p target)
      (let ((true-dir (lispm-package--canonical-path target case-insensitive)))
        (unless (lispm-package--dir-excluded-p target exclude-dirs case-insensitive)
          (when (member true-dir visited)
            (signal 'lispm-package-validation-error
                    (list (format "Cyclic symbolic link detected at %s" source))))
          (make-directory dest t)
          (dolist (child (directory-files target nil directory-files-no-dot-files-regexp))
            (lispm-package--copy-tree-deref
             (file-name-concat target child)
             (file-name-concat dest child)
             (cons true-dir visited)
             exclude-dirs seen-files root-dir case-insensitive label subtree-roots)))))
     (t
      (lispm-package--record-dest-file
       dest root-dir source seen-files case-insensitive (or label "file"))
      (copy-file target dest t t t)))))

(defun lispm-package--copy-entry (source dest &optional exclude-dirs
                                         seen-files root-dir case-insensitive label)
  "Copy file or directory SOURCE to DEST, dereferencing symlinks.
EXCLUDE-DIRS, SEEN-FILES, ROOT-DIR, CASE-INSENSITIVE, and LABEL are forwarded
to `lispm-package--copy-tree-deref'."
  (lispm-package--copy-tree-deref
   source dest nil exclude-dirs seen-files root-dir case-insensitive label))

(defun lispm-package--replace-symlink-with-target (path target &optional exclude-dirs)
  "Replace symlink PATH with a dereferenced copy of TARGET, preserving modes.
EXCLUDE-DIRS lists directory paths to skip during directory copies."
  (let* ((parent-dir (file-name-directory path))
         (tmp-dir (make-temp-file (file-name-concat parent-dir ".lispm-mat-") t))
         (ci (lispm-package--case-insensitive-dir-p parent-dir))
         (tmp (file-name-concat tmp-dir (file-name-nondirectory path)))
         (seen (make-hash-table :test #'equal))
         (all-excludes (cons tmp-dir exclude-dirs)))
    (unwind-protect
        (progn
          (lispm-package--copy-tree-deref
           target tmp nil all-excludes seen tmp-dir ci "runtime"
           (and (file-directory-p target) (cons target tmp)))
          (when (and (not (file-directory-p target))
                     (not (eq system-type 'windows-nt)))
            (when-let* ((modes (file-modes target)))
              (set-file-modes tmp modes)))
          (delete-file path)
          (rename-file tmp path))
      (when (file-directory-p tmp-dir)
        (ignore-errors (delete-directory tmp-dir t))))))

(defun lispm-package--materialize-if-external (path root)
  "Ensure PATH resolves inside ROOT by replacing external symlinks with copies."
  (when (or (file-exists-p path) (file-symlink-p path))
    (let* ((ci (lispm-package--case-insensitive-dir-p root))
           (link (file-symlink-p path))
           (inside (and (file-exists-p path)
                        (lispm-package--path-within-p path root ci))))
      (when (and link (not inside))
        (lispm-package--replace-symlink-with-target path (file-truename path))))))

(defun lispm-package--preserved-internal-link-p (link src-target staged-entry runtime staged-app)
  "Return non-nil when LINK is a safe internal relative link in STAGED-APP.
Requires LINK to be relative, SRC-TARGET to lie within RUNTIME, and
STAGED-ENTRY to resolve inside STAGED-APP to the corresponding relative path."
  (and (not (file-name-absolute-p link))
       (lispm-package--path-within-p src-target runtime)
       (file-exists-p staged-entry)
       (let ((staged-target (file-truename staged-entry)))
         (and (lispm-package--path-within-p staged-target staged-app)
              (let ((ci (lispm-package--case-insensitive-dir-p staged-app)))
                (equal (lispm-package--collision-key
                        (file-relative-name staged-target (file-truename staged-app))
                        ci)
                       (lispm-package--collision-key
                        (file-relative-name src-target (file-truename runtime))
                        ci)))))))

(defun lispm-package--walk-isolate-links (src-dir staged-dir runtime staged-app
                                                  &optional output-dir stage-root final-app)
  "Materialize symlinks in STAGED-DIR that do not safely stay inside STAGED-APP.
SRC-DIR is the corresponding directory inside the original RUNTIME bundle, so
relative external symlinks resolve against RUNTIME rather than STAGED-APP.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded when materializing external
directories."
  (let ((ci (lispm-package--case-insensitive-dir-p staged-app)))
    (dolist (name (directory-files staged-dir nil directory-files-no-dot-files-regexp))
      (let* ((staged-entry (file-name-concat staged-dir name))
             (src-entry (file-name-concat src-dir name))
             (link (file-symlink-p staged-entry)))
        (cond
         (link
          (let ((ref (if (or (file-exists-p src-entry) (file-symlink-p src-entry))
                         src-entry
                       staged-entry)))
            (unless (file-exists-p ref)
              (signal 'lispm-package-runtime-error
                      (list (format "Unresolved symbolic link in runtime: %s -> %s"
                                    ref link))))
            (let ((src-target (file-truename ref)))
              (unless (lispm-package--preserved-internal-link-p
                       link src-target staged-entry runtime staged-app)
                (lispm-package--replace-symlink-with-target
                 staged-entry src-target
                 (lispm-package--exclude-dirs-for-source
                  src-target output-dir stage-root final-app ci))))))
         ((file-directory-p staged-entry)
          (lispm-package--walk-isolate-links
           src-entry staged-entry runtime staged-app
           output-dir stage-root final-app)))))))

(defun lispm-package--isolate-staged-runtime (runtime staged-app
                                                      &optional output-dir stage-root final-app)
  "Materialize all external symlinks in STAGED-APP resolved against RUNTIME.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded when copying external dirs.
Verify that STAGED-APP is an independent directory and its Emacs binary is
a regular executable."
  (when (or (file-symlink-p staged-app)
            (not (file-directory-p staged-app))
            (and (file-exists-p runtime) (file-equal-p staged-app runtime)))
    (signal 'lispm-package-build-error
            (list (format "Staged runtime %s is not an independent directory copy of %s"
                          staged-app runtime))))
  (lispm-package--walk-isolate-links
   runtime staged-app runtime staged-app output-dir stage-root final-app)
  (let ((emacs-bin (expand-file-name "Contents/MacOS/Emacs" staged-app)))
    (unless (file-regular-p emacs-bin)
      (signal 'lispm-package-runtime-error
              (list (format "Staged Emacs binary is not a regular file: %s"
                            emacs-bin))))
    (when (and (not (eq system-type 'windows-nt))
               (not (file-executable-p emacs-bin)))
      (signal 'lispm-package-runtime-error
              (list (format "Staged Emacs binary is not executable: %s"
                            emacs-bin))))))

(defun lispm-package--exclude-dirs-for-source (source output-dir stage-root final-app ci)
  "Return directory paths to exclude while copying SOURCE.
Always excludes STAGE-ROOT and FINAL-APP, plus OUTPUT-DIR when strictly
inside SOURCE."
  (let ((excludes (delq nil (list stage-root final-app))))
    (when (and output-dir
               (not (and (file-exists-p output-dir)
                         (file-exists-p source)
                         (file-equal-p output-dir source)))
               (not (equal (lispm-package--canonical-path output-dir ci)
                           (lispm-package--canonical-path source ci)))
               (lispm-package--path-within-p output-dir source ci))
      (push output-dir excludes))
    excludes))

(defun lispm-package--copy-runtime (runtime staged-app)
  "Copy Emacs RUNTIME bundle into STAGED-APP preserving symlinks and modes."
  (let ((src (file-truename runtime)))
    (if (and (lispm-package-macos-p) (executable-find "ditto"))
        (lispm-package--run-tool "ditto" (list src staged-app)
                                 "Copying Emacs.app runtime")
      (let ((copy-directory-create-symlink nil))
        (copy-directory src staged-app t t nil)))))

(defun lispm-package--copy-sdk-tree (source dest visited exclude-dirs
                                            seen-files root-dir case-insensitive
                                            label &optional file-regexp)
  "Copy files from SDK SOURCE tree into DEST, dereferencing symlinks.
Skips hidden entries and directories in EXCLUDE-DIRS.  When FILE-REGEXP is
non-nil, copies only files whose basenames match FILE-REGEXP.
Returns the number of files copied."
  (let* ((is-link (file-symlink-p source))
         (target (if is-link (file-truename source) source))
         (leaf (file-name-nondirectory source))
         (matches-file (or (null file-regexp)
                           (string-match-p file-regexp leaf))))
    (cond
     ((and is-link (not (file-exists-p target)))
      (if matches-file
          (signal 'lispm-package-missing-asset-error
                  (list (format "Unresolved symbolic link %s -> %s" source is-link)))
        0))
     ((file-directory-p target)
      (let ((true-dir (lispm-package--canonical-path target case-insensitive))
            (copied 0))
        (unless (lispm-package--dir-excluded-p target exclude-dirs case-insensitive)
          (when (member true-dir visited)
            (signal 'lispm-package-validation-error
                    (list (format "Cyclic symbolic link detected at %s" source))))
          (dolist (child (directory-files target nil "\\`[^.]"))
            (setq copied
                  (+ copied
                     (lispm-package--copy-sdk-tree
                      (file-name-concat target child)
                      (file-name-concat dest child)
                      (cons true-dir visited)
                      exclude-dirs seen-files root-dir case-insensitive
                      label file-regexp)))))
        copied))
     (matches-file
      (let ((parent (file-name-directory (directory-file-name dest))))
        (when (and parent (not (file-directory-p parent)))
          (make-directory parent t)))
      (lispm-package--record-dest-file
       dest root-dir source seen-files case-insensitive label)
      (copy-file target dest t t t)
      1)
     (t 0))))

(defun lispm-package--copy-sdk (sdk-dir dest-dir
                                        &optional output-dir stage-root final-app)
  "Copy LispM UI sources, icons, and i18n catalogs from SDK-DIR into DEST-DIR.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded from recursive copies.
Only `lispm-*.el' sources are copied (never `.elc' bytecode), hidden entries
are skipped, and symlinks are materialized for relocatability."
  (make-directory dest-dir t)
  (let* ((ci (lispm-package--case-insensitive-dir-p dest-dir))
         (src-dir (expand-file-name "src" sdk-dir))
         (seen-files (make-hash-table :test #'equal))
         (copied 0))
    (dolist (file (directory-files sdk-dir t "\\`lispm-.*\\.el\\'"))
      (let ((dest (expand-file-name (file-name-nondirectory file) dest-dir)))
        (lispm-package--copy-entry
         file dest nil seen-files dest-dir ci "SDK source")
        (setq copied (1+ copied))))
    (when (file-directory-p src-dir)
      (let ((excludes (lispm-package--exclude-dirs-for-source
                       src-dir output-dir stage-root final-app ci)))
        (setq copied
              (+ copied
                 (lispm-package--copy-sdk-tree
                  src-dir (expand-file-name "src" dest-dir)
                  nil excludes seen-files dest-dir ci
                  "SDK source" "\\`lispm-.*\\.el\\'")))))
    (when (or (zerop copied)
              (not (file-exists-p (expand-file-name "lispm-ui.el" dest-dir))))
      (signal 'lispm-package-missing-asset-error
              (list (format "Missing lispm-ui.el entry point in SDK directory: %s"
                            sdk-dir))))
    (dolist (sub '("icons" "i18n"))
      (let ((src (expand-file-name sub sdk-dir)))
        (when (file-directory-p src)
          (let ((excludes (lispm-package--exclude-dirs-for-source
                           src output-dir stage-root final-app ci)))
            (lispm-package--copy-sdk-tree
             src (expand-file-name sub dest-dir)
             nil excludes seen-files dest-dir ci "SDK asset")))))))

(defun lispm-package--stage-app-files (spec app-lisp-dir
                                            &optional output-dir stage-root final-app)
  "Copy entry file and `:files' from SPEC into APP-LISP-DIR.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded from recursive copies.
Return a list of relative `.el' file paths to load in order."
  (make-directory app-lisp-dir t)
  (let* ((base (lispm-package-spec-base-dir spec))
         (ci (lispm-package--case-insensitive-dir-p app-lisp-dir))
         (sources (delq nil
                        (cons (lispm-package-spec-entry-file spec)
                              (lispm-package-spec-files spec))))
         (seen-src (make-hash-table :test #'equal))
         (seen-leaf (make-hash-table :test #'equal))
         (seen-files (make-hash-table :test #'equal))
         (loaded nil))
    (dolist (raw sources)
      (let* ((src (lispm-package--resolve-path raw base))
             (leaf (file-name-nondirectory (directory-file-name src)))
             (key (lispm-package--collision-key leaf ci))
             (dest (expand-file-name leaf app-lisp-dir))
             (excludes (lispm-package--exclude-dirs-for-source
                        src output-dir stage-root final-app ci)))
        (unless (gethash src seen-src)
          (when-let* ((prev (gethash key seen-leaf)))
            (signal 'lispm-package-validation-error
                    (list (format "Duplicate app file name %S (%s vs %s)"
                                  leaf prev src))))
          (puthash src t seen-src)
          (puthash key src seen-leaf)
          (lispm-package--copy-entry
           src dest excludes seen-files app-lisp-dir ci "app file")
          (when (and (not (file-directory-p src))
                     (string-suffix-p ".el" leaf))
            (push leaf loaded)))))
    (nreverse loaded)))

(defun lispm-package--stage-dependencies (spec deps-dir
                                               &optional output-dir stage-root final-app)
  "Copy declared `:dependencies' from SPEC into DEPS-DIR.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded from recursive copies."
  (make-directory deps-dir t)
  (let ((base (lispm-package-spec-base-dir spec))
        (ci (lispm-package--case-insensitive-dir-p deps-dir))
        (seen-src (make-hash-table :test #'equal))
        (seen-leaf (make-hash-table :test #'equal))
        (seen-files (make-hash-table :test #'equal)))
    (dolist (raw (lispm-package-spec-dependencies spec))
      (let* ((src (lispm-package--resolve-path raw base))
             (leaf (file-name-nondirectory (directory-file-name src)))
             (key (lispm-package--collision-key leaf ci))
             (excludes (lispm-package--exclude-dirs-for-source
                        src output-dir stage-root final-app ci)))
        (unless (gethash src seen-src)
          (when-let* ((prev (gethash key seen-leaf)))
            (signal 'lispm-package-validation-error
                    (list (format "Duplicate dependency name %S (%s vs %s)"
                                  leaf prev src))))
          (puthash src t seen-src)
          (puthash key src seen-leaf)
          (lispm-package--copy-entry
           src (expand-file-name leaf deps-dir)
           excludes seen-files deps-dir ci "dependency"))))))

(defun lispm-package--stage-resources (spec resources-dir
                                            &optional output-dir stage-root final-app)
  "Copy declared `:resources' from SPEC into RESOURCES-DIR.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded from recursive copies."
  (make-directory resources-dir t)
  (let ((base (lispm-package-spec-base-dir spec))
        (ci (lispm-package--case-insensitive-dir-p resources-dir))
        (seen-files (make-hash-table :test #'equal)))
    (dolist (pair (lispm-package-spec-resources spec))
      (let* ((src (lispm-package--resolve-path (car pair) base))
             (rel (cdr pair))
             (dest (expand-file-name rel resources-dir))
             (excludes (lispm-package--exclude-dirs-for-source
                        src output-dir stage-root final-app ci)))
        (lispm-package--copy-entry
         src dest excludes seen-files resources-dir ci "resource")))))

(defun lispm-package--clean-localized-plists (contents-dir staged-app)
  "Remove runtime `InfoPlist.strings' under CONTENTS-DIR inside STAGED-APP."
  (let ((res-dir (expand-file-name "Resources" contents-dir)))
    (when (file-directory-p res-dir)
      (dolist (lproj (directory-files res-dir t "\\.lproj\\'"))
        (when (file-directory-p lproj)
          (lispm-package--materialize-if-external lproj staged-app)
          (let ((strings (expand-file-name "InfoPlist.strings" lproj)))
            (when (or (file-exists-p strings) (file-symlink-p strings))
              (delete-file strings))))))))

(defun lispm-package--compile-launcher (spec sdk-dir staged-app)
  "Compile `macos/launcher.c' from SDK-DIR into STAGED-APP for SPEC."
  (let* ((source (expand-file-name "macos/launcher.c" sdk-dir))
         (cc (or (executable-find "cc") (executable-find "clang")))
         (out (expand-file-name
               (concat "Contents/MacOS/" (lispm-package--executable-name spec))
               staged-app)))
    (unless (file-readable-p source)
      (signal 'lispm-package-missing-asset-error
              (list (format "macOS launcher source not found: %s" source))))
    (unless cc
      (signal 'lispm-package-build-error
              (list "C compiler (cc/clang) not found; install Xcode Command Line Tools")))
    (lispm-package--run-tool
     cc
     (list "-O2" "-Wall" "-Wextra"
           (format "-DLISPM_APP_BUNDLE_ID=\"%s\""
                   (lispm-package-spec-bundle-id spec))
           "-mmacosx-version-min=11.0"
           "-o" out source)
     "Compiling macOS launcher")))

(defun lispm-package--sign-adhoc (spec staged-app)
  "Apply ad-hoc macOS code signatures to STAGED-APP for SPEC and verify them."
  (let ((codesign (executable-find "codesign"))
        (emacs-bin (expand-file-name "Contents/MacOS/Emacs" staged-app))
        (bundle-id (lispm-package-spec-bundle-id spec)))
    (unless codesign
      (signal 'lispm-package-build-error
              (list "codesign not found on macOS")))
    (lispm-package--materialize-if-external emacs-bin staged-app)
    (lispm-package--run-tool
     codesign
     (list "--force" "--sign" "-"
           "--identifier" (concat bundle-id ".emacs")
           emacs-bin)
     "Ad-hoc signing embedded Emacs")
    (lispm-package--run-tool
     codesign
     (list "--force" "--sign" "-" staged-app)
     "Ad-hoc signing .app bundle")
    (lispm-package--run-tool
     codesign
     (list "--verify" "--strict" staged-app)
     "Verifying .app signature")))

;;;; Public Build API

(defun lispm-package--coerce-spec (spec-or-file)
  "Return a `lispm-package-spec' from SPEC-OR-FILE (struct, file path, or plist)."
  (cond
   ((lispm-package-spec-p spec-or-file) spec-or-file)
   ((stringp spec-or-file) (lispm-package-read-manifest spec-or-file))
   ((listp spec-or-file) (lispm-package-make-spec spec-or-file))
   (t (signal 'lispm-package-validation-error
              (list (format "Expected spec struct, manifest path, or plist: %S"
                            spec-or-file))))))

(defun lispm-package--assemble-bundle (spec runtime sdk-dir staged-app
                                            compile-launcher sign
                                            &optional output-dir stage-root final-app)
  "Populate STAGED-APP for SPEC using RUNTIME and SDK-DIR.
COMPILE-LAUNCHER and SIGN control native launcher compilation and signing.
OUTPUT-DIR, STAGE-ROOT, and FINAL-APP are excluded from recursive copies."
  (let* ((contents (expand-file-name "Contents" staged-app))
         (app-root (expand-file-name "Resources/app" contents))
         (init-dir (expand-file-name "init" app-root))
         (lisp-dir (expand-file-name "lisp" app-root))
         (plist (expand-file-name "Info.plist" contents))
         (load-files nil))
    (lispm-package--copy-runtime runtime staged-app)
    (lispm-package--isolate-staged-runtime
     runtime staged-app output-dir stage-root final-app)
    (lispm-package--copy-sdk
     sdk-dir (expand-file-name "lispm-ui" lisp-dir) output-dir stage-root final-app)
    (setq load-files
          (lispm-package--stage-app-files
           spec (expand-file-name "app" lisp-dir) output-dir stage-root final-app))
    (lispm-package--stage-dependencies
     spec (expand-file-name "deps" lisp-dir) output-dir stage-root final-app)
    (lispm-package--stage-resources
     spec (expand-file-name "resources" app-root) output-dir stage-root final-app)
    (make-directory init-dir t)
    (with-temp-file (expand-file-name "early-init.el" init-dir)
      (insert (lispm-package--render-early-init spec)))
    (with-temp-file (expand-file-name "init.el" init-dir)
      (insert (lispm-package--render-init spec load-files)))
    (when-let* ((icon (lispm-package-spec-icon spec)))
      (let ((src (lispm-package--resolve-path
                  icon (lispm-package-spec-base-dir spec))))
        (copy-file src
                   (expand-file-name
                    (concat "Resources/" (file-name-nondirectory src))
                    contents)
                   t)))
    (lispm-package--materialize-if-external plist staged-app)
    (lispm-package--update-info-plist plist spec)
    (lispm-package--clean-localized-plists contents staged-app)
    (when compile-launcher
      (lispm-package--compile-launcher spec sdk-dir staged-app))
    (when (eq sign 'adhoc)
      (lispm-package--sign-adhoc spec staged-app))))

(defun lispm-package--validate-non-overlapping-output (runtime output-dir final-app)
  "Reject builds where OUTPUT-DIR or FINAL-APP overlaps the input RUNTIME."
  (let ((ci (lispm-package--case-insensitive-dir-p
             (or (and (file-directory-p output-dir) output-dir)
                 (file-name-directory (directory-file-name output-dir))))))
    (when (lispm-package--paths-overlap-p final-app runtime ci)
      (signal 'lispm-package-validation-error
              (list (format "Output bundle %s overlaps input Emacs runtime %s"
                            final-app runtime))))
    (when (lispm-package--path-within-p output-dir runtime ci)
      (signal 'lispm-package-validation-error
              (list (format "Output directory %s cannot be inside input Emacs runtime %s"
                            output-dir runtime))))))

;;;###autoload
(cl-defun lispm-package-build-macos (spec-or-file
                                     &key
                                     runtime
                                     output-dir
                                     sdk-dir
                                     (sign 'default)
                                     (compile-launcher 'default))
  "Build a relocatable macOS `.app' bundle for SPEC-OR-FILE in OUTPUT-DIR.
RUNTIME is the path to a compatible `Emacs.app' bundle (defaulting to
`$LISPM_PACKAGE_EMACS_APP' or `/Applications/Emacs.app').  SDK-DIR
defaults to `lispm-ui-directory'.  SIGN defaults to `adhoc' on macOS
and nil elsewhere; pass nil to skip signing.  COMPILE-LAUNCHER defaults
to t on macOS and nil elsewhere.  Return the path to the built `.app'."
  (let* ((spec (lispm-package--coerce-spec spec-or-file))
         (resolved-runtime
          (lispm-package-validate-runtime
           (or runtime
               (let ((env (getenv "LISPM_PACKAGE_EMACS_APP")))
                 (and env (not (string-empty-p env)) env))
               "/Applications/Emacs.app")))
         (resolved-sdk (file-name-as-directory
                        (expand-file-name (or sdk-dir lispm-ui-directory))))
         (resolved-out (progn
                         (unless (and (stringp output-dir)
                                      (not (string-empty-p output-dir)))
                           (signal 'lispm-package-validation-error
                                   (list ":output-dir is required")))
                         (expand-file-name output-dir)))
         (do-compile (if (eq compile-launcher 'default)
                         (lispm-package-macos-p)
                       compile-launcher))
         (do-sign (if (eq sign 'default)
                      (and (lispm-package-macos-p) 'adhoc)
                    sign))
         (final-app (expand-file-name
                     (concat (lispm-package-spec-name spec) ".app")
                     resolved-out))
         (stage-root nil))
    (lispm-package-validate-spec spec)
    (lispm-package--validate-non-overlapping-output
     resolved-runtime resolved-out final-app)
    (make-directory resolved-out t)
    (setq stage-root (make-temp-file
                      (expand-file-name ".lispm-package-stage-" resolved-out) t))
    (unwind-protect
        (let ((staged-app (expand-file-name
                           (concat (lispm-package-spec-name spec) ".app")
                           stage-root)))
          (lispm-package--assemble-bundle
           spec resolved-runtime resolved-sdk staged-app do-compile do-sign
           resolved-out stage-root final-app)
          (when (file-exists-p final-app)
            (delete-directory final-app t))
          (rename-file staged-app final-app)
          final-app)
      (when (and stage-root (file-directory-p stage-root))
        (ignore-errors (delete-directory stage-root t))))))

;;;; Batch CLI

(defun lispm-package--parse-resource-arg (arg)
  "Parse CLI resource ARG of the form `SRC' or `SRC=DEST'."
  (if (string-match "\\`\\([^=]+\\)=\\(.+\\)\\'" arg)
      (cons (match-string 1 arg) (match-string 2 arg))
    arg))

(defun lispm-package--parse-cli-args (args)
  "Parse batch CLI ARGS into a plist of build options."
  (let ((opts nil)
        (files nil)
        (deps nil)
        (resources nil)
        (rest (if (equal (car args) "--") (cdr args) args)))
    (cl-flet ((next-val (flag)
                (unless rest
                  (signal 'lispm-package-validation-error
                          (list (format "Missing value for %s" flag))))
                (pop rest)))
      (while rest
        (let ((flag (pop rest)))
          (pcase flag
            ("--manifest" (setq opts (plist-put opts :manifest (next-val flag))))
            ("--runtime" (setq opts (plist-put opts :runtime (next-val flag))))
            ("--output" (setq opts (plist-put opts :output-dir (next-val flag))))
            ("--sdk-dir" (setq opts (plist-put opts :sdk-dir (next-val flag))))
            ("--name" (setq opts (plist-put opts :name (next-val flag))))
            ("--bundle-id" (setq opts (plist-put opts :bundle-id (next-val flag))))
            ("--version" (setq opts (plist-put opts :version (next-val flag))))
            ("--icon" (setq opts (plist-put opts :icon (next-val flag))))
            ("--entry" (setq opts (plist-put opts :entry (intern (next-val flag)))))
            ("--entry-file" (setq opts (plist-put opts :entry-file (next-val flag))))
            ("--look" (setq opts (plist-put opts :look (intern (next-val flag)))))
            ("--file" (push (next-val flag) files))
            ("--dep" (push (next-val flag) deps))
            ("--resource" (push (lispm-package--parse-resource-arg (next-val flag))
                                resources))
            ("--no-sign" (setq opts (plist-put opts :sign nil)))
            ("--no-launcher" (setq opts (plist-put opts :compile-launcher nil)))
            ((or "--help" "-h") (setq opts (plist-put opts :help t)))
            (_ (signal 'lispm-package-validation-error
                       (list (format "Unknown argument: %s" flag))))))))
    (when files (setq opts (plist-put opts :files (nreverse files))))
    (when deps (setq opts (plist-put opts :dependencies (nreverse deps))))
    (when resources (setq opts (plist-put opts :resources (nreverse resources))))
    opts))

(defun lispm-package--spec-from-cli (opts)
  "Build a `lispm-package-spec' from parsed CLI OPTS."
  (let ((base (when-let* ((manifest (plist-get opts :manifest)))
                (lispm-package-read-manifest manifest))))
    (if (not base)
        (lispm-package-make-spec opts default-directory)
      (lispm-package-make-spec
       (list :name (or (plist-get opts :name) (lispm-package-spec-name base))
             :bundle-id (or (plist-get opts :bundle-id)
                            (lispm-package-spec-bundle-id base))
             :version (or (plist-get opts :version)
                          (lispm-package-spec-version base))
             :icon (or (plist-get opts :icon) (lispm-package-spec-icon base))
             :entry (or (plist-get opts :entry) (lispm-package-spec-entry base))
             :entry-file (or (plist-get opts :entry-file)
                             (lispm-package-spec-entry-file base))
             :files (append (lispm-package-spec-files base)
                            (plist-get opts :files))
             :dependencies (append (lispm-package-spec-dependencies base)
                                   (plist-get opts :dependencies))
             :resources (append (lispm-package-spec-resources base)
                                (plist-get opts :resources))
             :look (or (plist-get opts :look) (lispm-package-spec-look base))
             :base-dir (lispm-package-spec-base-dir base))))))

(defun lispm-package--usage ()
  "Return the CLI usage text for `lispm-package-batch-build'."
  (concat
   "Usage: emacs -Q --batch -L <lispm-ui> -l lispm-ui -l lispm-package -f lispm-package-batch-build -- [OPTIONS]\n"
   "  --manifest FILE      App manifest (.eld plist)\n"
   "  --runtime PATH       Path to compatible macOS Emacs.app\n"
   "  --output DIR         Output directory for <Name>.app\n"
   "  --sdk-dir DIR        Path to lispm-ui checkout (default: auto)\n"
   "  --name NAME          Override app name\n"
   "  --bundle-id ID       Override CFBundleIdentifier\n"
   "  --version VER        Override app version\n"
   "  --icon FILE          Path to .icns icon file\n"
   "  --entry SYMBOL       Interactive command or lispm-kit-define-app symbol\n"
   "  --entry-file FILE    Lisp file defining the entry point\n"
   "  --file PATH          Additional app Lisp file or directory (repeatable)\n"
   "  --dep PATH           Additional dependency file or directory (repeatable)\n"
   "  --resource SRC[=DST] Resource file or directory (repeatable)\n"
   "  --look SYMBOL        Default lispm-ui look preset\n"
   "  --no-sign            Skip ad-hoc codesign on macOS\n"
   "  --no-launcher        Skip compiling macOS Mach-O launcher\n"))

;;;###autoload
(defun lispm-package-batch-build ()
  "Batch entry point to package a LispM UI application into a `.app' bundle."
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (condition-case err
        (let ((opts (lispm-package--parse-cli-args args)))
          (if (plist-get opts :help)
              (princ (lispm-package--usage))
            (let* ((spec (lispm-package--spec-from-cli opts))
                   (sign (if (plist-member opts :sign)
                             (plist-get opts :sign)
                           'default))
                   (launcher (if (plist-member opts :compile-launcher)
                                 (plist-get opts :compile-launcher)
                               'default))
                   (out (lispm-package-build-macos
                         spec
                         :runtime (plist-get opts :runtime)
                         :output-dir (plist-get opts :output-dir)
                         :sdk-dir (plist-get opts :sdk-dir)
                         :sign sign
                         :compile-launcher launcher)))
              (princ (concat out "\n")))))
      (lispm-package-error
       (princ (format "lispm-package error: %s\n"
                      (or (cadr err) (error-message-string err)))
              #'external-debugging-output)
       (kill-emacs 1))
      (error
       (princ (format "lispm-package error: %s\n" (error-message-string err))
              #'external-debugging-output)
       (kill-emacs 1)))))

(provide 'lispm-package)
;;; lispm-package.el ends here
