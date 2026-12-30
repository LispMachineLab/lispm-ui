;;; lispm-ui-layout-lint-test.el --- Package layout and autoload lint checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Automated package-layout lint for `lispm-ui':
;; 1. Enforce layered `src/<layer>/' layout with only `lispm-ui.el' at root
;;    and zero loose `.el' files directly in `src/', plus verify Emacs 31+
;;    `package-vc--checkout-dir' selects the repository root.
;; 2. Verify 1:1 parity between `;;;###autoload' definitions in `src/*/*.el'
;;    and the top-level `;;;###autoload (autoload ...)' declarations in
;;    `lispm-ui.el' (symbol, library name, interactive flag, and macro flag).
;; 3. Verify every standalone example loads via bare `emacs -Q -L .' without
;;    any extra `-L src/*' flags.
;; 4. Keep each source file, including tests and examples, within 1,000 lines.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'package)
(require 'package-vc)

(defconst lispm-ui-layout-lint--repo
  (directory-file-name
   (file-name-directory
    (directory-file-name
     (file-name-directory (or load-file-name buffer-file-name)))))
  "Repository root directory of `lispm-ui'.")

(defun lispm-ui-layout-lint--scan-nested-autoloads (src-dir)
  "Return sorted `(SYM FILE INTERACTIVE MACRO)' entries under SRC-DIR."
  (let (entries)
    (dolist (file (directory-files-recursively src-dir "\\.el\\'"))
      (let ((lib (file-name-base file)))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (re-search-forward "^;;;###autoload[ \t]*$" nil t)
            (forward-line 1)
            (let* ((form (read (current-buffer)))
                   (head (car-safe form))
                   (sym (cadr form))
                   (is-macro (eq head 'defmacro))
                   (is-interactive
                    (and (not is-macro)
                         (cl-some (lambda (sub) (eq (car-safe sub) 'interactive))
                                  (cdddr form)))))
              (when (and (symbolp sym)
                         (memq head '(defun cl-defun defmacro cl-defmacro)))
                (push (list sym lib (and is-interactive t) (and is-macro t))
                      entries)))))))
    (sort entries (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(defun lispm-ui-layout-lint--scan-root-autoloads (entry-file)
  "Return sorted list of `(SYM FILE INTERACTIVE MACRO)' declared in ENTRY-FILE."
  (let (entries)
    (with-temp-buffer
      (insert-file-contents entry-file)
      (goto-char (point-min))
      (while (re-search-forward "^;;;###autoload[ \t]+\\((autoload .+)\\)$" nil t)
        (let* ((form (car (read-from-string (match-string 1))))
               (sym (cadr (nth 1 form)))
               (lib (nth 2 form))
               (interactive (and (nth 4 form) t))
               (type-arg (nth 5 form))
               (is-macro (equal type-arg '(quote macro))))
          (push (list sym lib interactive is-macro) entries))))
    (sort entries (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(ert-deftest lispm-ui-layout-lint-source-file-length ()
  "Keep repository code files at or below 1,000 physical lines."
  (let ((repo lispm-ui-layout-lint--repo)
        (source (rx (or (seq string-start "Makefile")
                        (seq "." (or "el" "c" "h" "sh" "py" "yml" "yaml")))
                    string-end))
        oversized)
    (dolist (file (directory-files-recursively
                   repo source nil
                   (lambda (dir)
                     (not (member (file-name-nondirectory dir)
                                  '(".git" ".deps" "gallery"))))))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((lines (count-lines (point-min) (point-max))))
          (when (> lines 1000)
            (push (cons (file-relative-name file repo) lines) oversized)))))
    (should-not oversized)))

(ert-deftest lispm-ui-layout-lint-directory-and-package-vc ()
  "Root holds only `lispm-ui.el', `src/' has no loose `.el', and `package-vc' picks root."
  (let* ((repo lispm-ui-layout-lint--repo)
         (src-dir (expand-file-name "src" repo))
         (root-els (cl-remove-if
                    (lambda (f)
                      (member f '("lispm-ui-autoloads.el" "lispm-ui-pkg.el")))
                    (sort (directory-files repo nil "\\.el\\'") #'string<)))
         (src-loose-els (directory-files src-dir nil "\\.el\\'")))
    (should (equal root-els '("lispm-ui.el")))
    (should-not src-loose-els)
    (when (fboundp 'package-vc--checkout-dir)
      (let* ((desc (package-desc-create :name 'lispm-ui :dir repo))
             (selected (package-vc--checkout-dir desc t)))
        (should (equal (directory-file-name (expand-file-name selected))
                       (directory-file-name (expand-file-name repo))))))))

(ert-deftest lispm-ui-layout-lint-autoload-parity ()
  "Root `lispm-ui.el' autoloads match `src/*/*.el' `;;;###autoload' cookies 1:1."
  (let* ((repo lispm-ui-layout-lint--repo)
         (expected (lispm-ui-layout-lint--scan-nested-autoloads
                    (expand-file-name "src" repo)))
         (declared (lispm-ui-layout-lint--scan-root-autoloads
                    (expand-file-name "lispm-ui.el" repo))))
    (should expected)
    (should (equal declared expected))))

(ert-deftest lispm-ui-layout-lint-examples-isolated-load ()
  "Every standalone example loads via bare `emacs -Q --batch -L .'."
  (let* ((repo lispm-ui-layout-lint--repo)
         (emacs-exe (expand-file-name invocation-name invocation-directory))
         (examples (sort (directory-files (expand-file-name "examples" repo) t "\\.el\\'")
                         #'string<)))
    (should examples)
    (dolist (file examples)
      (with-temp-buffer
        (let ((code (call-process emacs-exe nil t nil
                                  "-Q" "--batch" "-L" repo "-l" file)))
          (should (eql code 0)))))))

(provide 'lispm-ui-layout-lint-test)
;;; lispm-ui-layout-lint-test.el ends here
