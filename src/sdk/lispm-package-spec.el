;;; lispm-package-spec.el --- Standalone app manifests and validation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Read and validate app specifications and inspect the selected Emacs runtime.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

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

(provide 'lispm-package-spec)
;;; lispm-package-spec.el ends here
