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
(require 'lispm-package-spec)
(require 'lispm-package-bootstrap)
(require 'lispm-package-staging)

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
