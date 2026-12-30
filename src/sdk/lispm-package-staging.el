;;; lispm-package-staging.el --- Standalone app bundle staging  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Stage the runtime, SDK and app files, update metadata and build the launcher.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-package-spec)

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

(provide 'lispm-package-staging)
;;; lispm-package-staging.el ends here
