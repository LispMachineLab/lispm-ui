;;; lispm-package-runtime-test.el --- Runtime validation and isolation tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the standalone app suite in test/lispm-package-test.el.

;;; Code:

(require 'lispm-package-test-support)

(ert-deftest lispm-package-p2-runtime-loading-collisions-symlinks-and-lproj ()
  "Verify non-exec runtime rejection, single-load helpers, collisions, symlinks, and lproj cleanup."
  (let* ((tmp (make-temp-file "lispm-pkg-p2-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (out-dir (expand-file-name "out" tmp))
         (home (expand-file-name "home" tmp))
         (state (expand-file-name "state" tmp)))
    (unwind-protect
        (progn
          (make-directory home t)
          ;; 1. Non-executable Emacs binary rejected on POSIX.
          (unless (eq system-type 'windows-nt)
            (let ((bad-rt (lispm-package-test--make-mock-runtime
                           (expand-file-name "noexec" tmp) "31.1")))
              (set-file-modes (expand-file-name "Contents/MacOS/Emacs" bad-rt) #o644)
              (should-error (lispm-package-validate-runtime bad-rt)
                            :type 'lispm-package-runtime-error)))
          ;; 2. Helper required by entry-file AND listed in :files runs top-level once.
          (let ((helper (expand-file-name "once-helper.el" tmp))
                (entry (expand-file-name "once-entry.el" tmp))
                (ed-dir (expand-file-name "editions" tmp))
                (ext-dir (expand-file-name "external-texts" tmp)))
            (make-directory ed-dir t)
            (make-directory ext-dir t)
            (with-temp-file (expand-file-name "en.txt" ext-dir)
              (insert "World is all that is the case.\n"))
            (if (eq system-type 'windows-nt)
                (copy-file (expand-file-name "en.txt" ext-dir)
                           (expand-file-name "en.txt" ed-dir))
              (make-symbolic-link (expand-file-name "en.txt" ext-dir)
                                  (expand-file-name "en.txt" ed-dir)))
            (with-temp-file helper
              (insert ";;; once-helper.el --- Helper -*- lexical-binding: t; -*-\n"
                      "(defvar once-helper-loads 0)\n"
                      "(setq once-helper-loads (1+ once-helper-loads))\n"
                      "(provide 'once-helper)\n"))
            (with-temp-file entry
              (insert ";;; once-entry.el --- Entry -*- lexical-binding: t; -*-\n"
                      "(require 'once-helper)\n"
                      "(defun once-entry-start () (interactive) nil)\n"
                      "(provide 'once-entry)\n"))
            (let* ((spec (lispm-package-make-spec
                          `(:name "Once App"
                            :bundle-id "org.lispmachinelab.once-app"
                            :entry once-entry-start
                            :entry-file ,entry
                            :files (,helper)
                            :resources (,ed-dir))
                          tmp))
                   (built (lispm-package-build-macos
                           spec
                           :runtime runtime
                           :output-dir out-dir
                           :sdk-dir lispm-package-test--repo
                           :sign nil
                           :compile-launcher nil)))
              ;; Localized InfoPlist.strings removed.
              (should-not (file-exists-p
                           (expand-file-name "Contents/Resources/English.lproj/InfoPlist.strings"
                                             built)))
              ;; Delete original external target to prove symlink was dereferenced.
              (delete-directory ext-dir t)
              (let ((res (lispm-package-test--run-bundled-emacs
                          built home state
                          (prin1-to-string
                           '(let ((txt (with-temp-buffer
                                         (insert-file-contents
                                          (lispm-kit-app-resource-file "editions/en.txt"))
                                         (string-trim (buffer-string)))))
                              (princ (format "LOADS=%d|TXT=%s\n" once-helper-loads txt)))))))
                (should (eql (car res) 0))
                (should (string-match-p "LOADS=1|TXT=World is all that is the case\\." (cdr res))))))
          ;; 3. Resource destination collisions rejected.
          (let ((r1 (expand-file-name "r1/text.txt" tmp))
                (r2 (expand-file-name "r2/text.txt" tmp)))
            (make-directory (file-name-directory r1) t)
            (make-directory (file-name-directory r2) t)
            (with-temp-file r1 (insert "1"))
            (with-temp-file r2 (insert "2"))
            (let ((spec (lispm-package-make-spec
                         `(:name "ResDup" :bundle-id "org.example.resdup"
                           :entry foo :resources (,r1 ,r2))
                         tmp)))
              (should-error (lispm-package--stage-resources spec (expand-file-name "rdest" tmp))
                            :type 'lispm-package-validation-error)))
          ;; 4. Dangling symlink inside resource directory fails with missing-asset error.
          (unless (eq system-type 'windows-nt)
            (let ((dangling-dir (expand-file-name "dangling" tmp)))
              (make-directory dangling-dir t)
              (make-symbolic-link "/nonexistent/target/file.txt"
                                  (expand-file-name "broken.txt" dangling-dir))
              (should-error
               (lispm-package--copy-entry dangling-dir (expand-file-name "dcopy" tmp))
               :type 'lispm-package-missing-asset-error))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-round2-runtime-safety-staging-and-p2-checks ()
  "Verify runtime overlap, external lproj safety, dot-files recursion, collisions, site-lisp, eln-cache, and probe exit."
  (let* ((tmp (make-temp-file "lispm-pkg-r2-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (entry (expand-file-name "r2-entry.el" tmp)))
    (unwind-protect
        (progn
          (with-temp-file entry
            (insert ";;; r2-entry.el --- Entry -*- lexical-binding: t; -*-\n"
                    "(defun r2-entry-start () (interactive) nil)\n"
                    "(provide 'r2-entry)\n"))
          ;; 1. Naming app "Emacs" into runtime's parent directory is rejected.
          (let ((spec (lispm-package-make-spec
                       `(:name "Emacs" :bundle-id "org.example.emacs-clash"
                         :entry r2-entry-start :entry-file ,entry)
                       tmp)))
            (should-error
             (lispm-package-build-macos
              spec :runtime runtime :output-dir tmp
              :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil)
             :type 'lispm-package-validation-error))
          ;; 2. External symlink English.lproj does not delete source InfoPlist.strings.
          (unless (eq system-type 'windows-nt)
            (let* ((ext-lproj (expand-file-name "ext.lproj" tmp))
                   (ext-strings (expand-file-name "InfoPlist.strings" ext-lproj))
                   (rt2 (lispm-package-test--make-mock-runtime
                         (expand-file-name "rt2" tmp) "31.1"))
                   (rt2-lproj (expand-file-name "Contents/Resources/English.lproj" rt2)))
              (make-directory ext-lproj t)
              (with-temp-file ext-strings (insert "CFBundleName = \"Source\";\n"))
              (delete-directory rt2-lproj t)
              (make-symbolic-link ext-lproj rt2-lproj)
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "SafeLproj" :bundle-id "org.example.safelproj"
                               :entry r2-entry-start :entry-file ,entry)
                             tmp)
                            :runtime rt2 :output-dir (expand-file-name "out-lproj" tmp)
                            :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil)))
                (should (file-exists-p ext-strings))
                (should-not (file-exists-p
                             (expand-file-name "Contents/Resources/English.lproj/InfoPlist.strings"
                                               built))))))
          ;; 3. :files (".") with --output dist/ inside project does not recurse into staging.
          (let* ((proj (expand-file-name "proj" tmp))
                 (proj-entry (expand-file-name "main.el" proj))
                 (proj-dist (expand-file-name "dist" proj)))
            (make-directory proj t)
            (with-temp-file proj-entry
              (insert ";;; main.el --- Main -*- lexical-binding: t; -*-\n"
                      "(defun proj-main () (interactive) nil)\n"
                      "(provide 'main)\n"))
            (let ((built (lispm-package-build-macos
                          (lispm-package-make-spec
                           `(:name "ProjApp" :bundle-id "org.example.projapp"
                             :entry proj-main :entry-file "main.el" :files ("."))
                           proj)
                          :runtime runtime :output-dir proj-dist
                          :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil)))
              (should (file-directory-p built))
              (should-not (file-exists-p
                           (expand-file-name "Contents/Resources/app/lisp/app/proj/dist"
                                             built)))))
          ;; 4. Resource collisions across directory + file and normalized ./ paths.
          (let ((ed (expand-file-name "ed" tmp))
                (dup (expand-file-name "dup.txt" tmp)))
            (make-directory ed t)
            (with-temp-file (expand-file-name "text.txt" ed) (insert "1"))
            (with-temp-file dup (insert "2"))
            (should-error
             (lispm-package--stage-resources
              (lispm-package-make-spec
               `(:name "Col1" :bundle-id "org.example.col1" :entry foo
                 :resources ((,ed . "editions") (,dup . "editions/text.txt")))
               tmp)
              (expand-file-name "res-col1" tmp))
             :type 'lispm-package-validation-error)
            (should-error
             (lispm-package--stage-resources
              (lispm-package-make-spec
               `(:name "Col2" :bundle-id "org.example.col2" :entry foo
                 :resources ((,dup . "editions/text.txt") (,dup . "editions/./text.txt")))
               tmp)
              (expand-file-name "res-col2" tmp))
             :type 'lispm-package-validation-error))
          ;; 5. App moved under a parent named `site-lisp' still loads cl-lib and redirects eln-cache.
          (let* ((site-parent (expand-file-name "site-lisp" tmp))
                 (built (lispm-package-build-macos
                         (lispm-package-make-spec
                          `(:name "SiteLispApp" :bundle-id "org.example.sitelisp"
                            :entry r2-entry-start :entry-file ,entry)
                          tmp)
                         :runtime runtime :output-dir (expand-file-name "out-sl" tmp)
                         :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil))
                 (moved (expand-file-name "SiteLispApp.app" site-parent))
                 (home (expand-file-name "sl-home" tmp))
                 (state (expand-file-name "sl-state" tmp)))
            (make-directory site-parent t)
            (make-directory home t)
            (rename-file built moved)
            (let ((res (lispm-package-test--run-bundled-emacs
                        moved home state
                        (prin1-to-string
                         '(progn
                            (require 'cl-lib)
                            (princ (format "OK|cl=%S|eln=%s\n"
                                           (featurep 'cl-lib)
                                           (if (boundp 'native-comp-eln-load-path)
                                               (car native-comp-eln-load-path)
                                             "none"))))))))
              (should (eql (car res) 0))
              (should (string-match-p "OK|cl=t|" (cdr res)))
              (when (and (fboundp 'startup-redirect-eln-cache)
                         (bound-and-true-p native-comp-eln-load-path))
                (should (string-match-p "sl-state" (cdr res))))))
          ;; 6. On macOS, a runtime whose --version exits 42 fails preflight.
          (when (eq system-type 'darwin)
            (let ((bad-probe (lispm-package-test--make-mock-runtime
                              (expand-file-name "badprobe" tmp) "31.1")))
              (with-temp-file (expand-file-name "Contents/MacOS/Emacs" bad-probe)
                (insert "#!/bin/sh\nexit 42\n"))
              (set-file-modes (expand-file-name "Contents/MacOS/Emacs" bad-probe) #o755)
              (should-error (lispm-package-validate-runtime bad-probe)
                            :type 'lispm-package-runtime-error))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-round3-runtime-isolation-perms-ancestors-and-nfc ()
  "Verify materialized exec perms, linked Contents/{Resources,MacOS}, multi-missing overlap, and NFC/NFD collisions."
  (let* ((tmp (make-temp-file "lispm-pkg-r3-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (entry (expand-file-name "r3-entry.el" tmp)))
    (unwind-protect
        (progn
          (with-temp-file entry
            (insert ";;; r3-entry.el --- Entry -*- lexical-binding: t; -*-\n"
                    "(defun r3-start () (interactive) nil)\n"
                    "(provide 'r3-entry)\n"))
          ;; 1. Multi-level non-existent output inside runtime is rejected.
          (let ((deep-out (expand-file-name "build/dist" runtime)))
            (should-error
             (lispm-package--validate-non-overlapping-output
              runtime deep-out (expand-file-name "MyApp.app" deep-out))
             :type 'lispm-package-validation-error))
          ;; 2. Linked Contents/MacOS, Contents/Resources, and Emacs binary are isolated & executable.
          (unless (eq system-type 'windows-nt)
            (let* ((ext-root (expand-file-name "external-rt" tmp))
                   (ext-macos (expand-file-name "MacOS" ext-root))
                   (ext-res (expand-file-name "Resources" ext-root))
                   (ext-lproj (expand-file-name "English.lproj" ext-res))
                   (ext-bin (expand-file-name "real-emacs" tmp))
                   (rt-linked (expand-file-name "Linked.app" tmp))
                   (rt-contents (expand-file-name "Contents" rt-linked)))
              (make-directory ext-macos t)
              (make-directory (expand-file-name "lisp" ext-res) t)
              (make-directory ext-lproj t)
              (make-directory rt-contents t)
              (with-temp-file ext-bin
                (insert "#!/bin/sh\necho \"GNU Emacs 31.1\"\nexit 0\n"))
              (set-file-modes ext-bin #o755)
              (make-symbolic-link ext-bin (expand-file-name "Emacs" ext-macos))
              (with-temp-file (expand-file-name "InfoPlist.strings" ext-lproj)
                (insert "CFBundleName = \"Emacs\";\n"))
              (with-temp-file (expand-file-name "Info.plist" rt-contents)
                (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                        "<plist version=\"1.0\"><dict>\n"
                        "<key>CFBundleShortVersionString</key><string>31.1</string>\n"
                        "</dict></plist>\n"))
              (make-symbolic-link ext-macos (expand-file-name "MacOS" rt-contents))
              (make-symbolic-link ext-res (expand-file-name "Resources" rt-contents))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "IsolatedApp" :bundle-id "org.example.isolated"
                               :entry r3-start :entry-file ,entry)
                             tmp)
                            :runtime rt-linked
                            :output-dir (expand-file-name "out-iso" tmp)
                            :sdk-dir lispm-package-test--repo
                            :sign nil
                            :compile-launcher nil)))
                ;; Original external Resources/MacOS untouched.
                (should-not (file-exists-p (expand-file-name "app" ext-res)))
                (should (file-exists-p (expand-file-name "InfoPlist.strings" ext-lproj)))
                ;; Staged Emacs binary is a regular executable copy (NOT a symlink), survives deleting ext-bin.
                (let ((staged-bin (expand-file-name "Contents/MacOS/Emacs" built)))
                  (should-not (file-symlink-p staged-bin))
                  (should (file-executable-p staged-bin))
                  (delete-file ext-bin)
                  (should (file-exists-p staged-bin))))))
          ;; 3. NFC vs NFD colliding resource filenames on macOS are rejected.
          (when (eq system-type 'darwin)
            (let ((f1 (expand-file-name "src1.txt" tmp))
                  (f2 (expand-file-name "src2.txt" tmp))
                  (nfc (concat "caf" (string #x00e9) ".txt"))
                  (nfd (concat "cafe" (string #x0301) ".txt")))
              (with-temp-file f1 (insert "1"))
              (with-temp-file f2 (insert "2"))
              (should-error
               (lispm-package--stage-resources
                (lispm-package-make-spec
                 `(:name "NfcApp" :bundle-id "org.example.nfc" :entry foo
                   :resources ((,f1 . ,nfc) (,f2 . ,nfd)))
                 tmp)
                (expand-file-name "res-nfc" tmp))
               :type 'lispm-package-validation-error))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-round4-full-tree-isolation-and-unicode-overlap ()
  "Verify full-tree external symlink isolation (icns/app/lisp) and NFC/NFD runtime overlap."
  (let* ((tmp (make-temp-file "lispm-pkg-r4-" t))
         (entry (expand-file-name "r4-entry.el" tmp)))
    (unwind-protect
        (progn
          (with-temp-file entry
            (insert ";;; r4-entry.el --- Entry -*- lexical-binding: t; -*-\n"
                    "(defun r4-start () (interactive) nil)\n"
                    "(provide 'r4-entry)\n"))
          ;; 1. External symlinks for Emacs.icns, Resources/app, and Resources/lisp are materialized.
          (unless (eq system-type 'windows-nt)
            (let* ((rt (lispm-package-test--make-mock-runtime
                        (expand-file-name "rt-ext" tmp) "31.1"))
                   (ext-icns (expand-file-name "orig-Emacs.icns" tmp))
                   (ext-app (expand-file-name "orig-app" tmp))
                   (ext-init (expand-file-name "init/init.el" ext-app))
                   (ext-lisp (expand-file-name "orig-lisp" tmp))
                   (new-icns (expand-file-name "Emacs.icns" tmp)))
              (with-temp-file ext-icns (insert "ORIGINAL-ICNS"))
              (with-temp-file new-icns (insert "NEW-ICNS"))
              (make-directory (file-name-directory ext-init) t)
              (with-temp-file ext-init (insert ";; ORIGINAL-INIT\n"))
              (make-directory ext-lisp t)
              (with-temp-file (expand-file-name "cl-lib.el" ext-lisp) (insert ";; cl-lib\n"))
              (make-symbolic-link ext-icns
                                  (expand-file-name "Contents/Resources/Emacs.icns" rt))
              (make-symbolic-link ext-app
                                  (expand-file-name "Contents/Resources/app" rt))
              (delete-directory (expand-file-name "Contents/Resources/lisp" rt) t)
              (make-symbolic-link ext-lisp
                                  (expand-file-name "Contents/Resources/lisp" rt))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "FullIso" :bundle-id "org.example.fulliso"
                               :icon ,new-icns
                               :entry r4-start :entry-file ,entry)
                             tmp)
                            :runtime rt
                            :output-dir (expand-file-name "out-fulliso" tmp)
                            :sdk-dir lispm-package-test--repo
                            :sign nil
                            :compile-launcher nil)))
                ;; External originals untouched!
                (should (equal (with-temp-buffer (insert-file-contents ext-icns) (buffer-string))
                               "ORIGINAL-ICNS"))
                (should (equal (with-temp-buffer (insert-file-contents ext-init) (buffer-string))
                               ";; ORIGINAL-INIT\n"))
                ;; Deleting external lisp source leaves bundled Resources/lisp intact.
                (delete-directory ext-lisp t)
                (should-not (file-symlink-p (expand-file-name "Contents/Resources/lisp" built)))
                (should (file-exists-p
                         (expand-file-name "Contents/Resources/lisp/cl-lib.el" built))))))
          ;; 2. Unicode NFC vs NFD runtime overlap (equal and nested) rejected on macOS.
          (when (eq system-type 'darwin)
            (let* ((nfc-parent (expand-file-name (concat "Caf" (string #x00e9)) tmp))
                   (nfd-parent (expand-file-name (concat "Cafe" (string #x0301)) tmp))
                   (rt-nfc (lispm-package-test--make-mock-runtime nfc-parent "31.1"))
                   (plist-before (with-temp-buffer
                                   (insert-file-contents
                                    (expand-file-name "Contents/Info.plist" rt-nfc))
                                   (buffer-string))))
              ;; Equal output (NFD parent + name "Emacs" -> NFC Emacs.app).
              (should-error
               (lispm-package-build-macos
                (lispm-package-make-spec
                 `(:name "Emacs" :bundle-id "org.example.replacement"
                   :entry r4-start :entry-file ,entry)
                 tmp)
                :runtime rt-nfc :output-dir nfd-parent
                :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil)
               :type 'lispm-package-validation-error)
              ;; Nested non-existent output inside NFD-spelled runtime.
              (should-error
               (lispm-package-build-macos
                (lispm-package-make-spec
                 `(:name "Nested" :bundle-id "org.example.nested"
                   :entry r4-start :entry-file ,entry)
                 tmp)
                :runtime rt-nfc
                :output-dir (expand-file-name "Emacs.app/build/dist" nfd-parent)
                :sdk-dir lispm-package-test--repo :sign nil :compile-launcher nil)
               :type 'lispm-package-validation-error)
              ;; Source Info.plist remains completely intact.
              (should (equal (with-temp-buffer
                               (insert-file-contents
                                (expand-file-name "Contents/Info.plist" rt-nfc))
                               (buffer-string))
                             plist-before)))))
      (delete-directory tmp t))))

(provide 'lispm-package-runtime-test)
;;; lispm-package-runtime-test.el ends here
