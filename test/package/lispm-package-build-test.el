;;; lispm-package-build-test.el --- Manifest, launcher and bundle assembly tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the standalone app suite in test/lispm-package-test.el.

;;; Code:

(require 'lispm-package-test-support)

(ert-deftest lispm-package-spec-validation-rejects-bad-fields ()
  "Invalid names, bundle IDs, and entry symbols signal validation errors."
  (should-error
   (lispm-package-make-spec '(:name "" :bundle-id "org.example.app" :entry foo))
   :type 'lispm-package-validation-error)
  (should-error
   (lispm-package-make-spec '(:name "Bad/Name" :bundle-id "org.example.app" :entry foo))
   :type 'lispm-package-validation-error)
  (should-error
   (lispm-package-make-spec '(:name "Good" :bundle-id "not-reverse-dns" :entry foo))
   :type 'lispm-package-validation-error)
  (should-error
   (lispm-package-make-spec '(:name "Good" :bundle-id "org.example.app" :entry :kw))
   :type 'lispm-package-validation-error)
  (let ((spec (lispm-package-make-spec
               '(:name "Tractatus"
                 :bundle-id "org.example.tractatus"
                 :entry tractatus-open
                 :resources ("editions/en.txt" ("editions/de.txt" . "de.txt"))))))
    (should (lispm-package-spec-p spec))
    (should (equal (lispm-package-spec-version spec) "0.1.0"))
    (should (equal (lispm-package-spec-resources spec)
                   '(("editions/en.txt" . "en.txt")
                     ("editions/de.txt" . "de.txt"))))))

(ert-deftest lispm-package-fails-early-naming-all-missing-assets ()
  "Build fails before writing output and names every missing asset."
  (let* ((tmp (make-temp-file "lispm-pkg-missing-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (out-dir (expand-file-name "dist" tmp)))
    (unwind-protect
        (let* ((spec (lispm-package-make-spec
                      '(:name "Broken"
                        :bundle-id "org.example.broken"
                        :icon "missing.icns"
                        :entry broken-start
                        :entry-file "missing-entry.el"
                        :dependencies ("missing-dep.el")
                        :resources ("missing-res.txt"))
                      tmp))
               (err (should-error
                     (lispm-package-build-macos
                      spec
                      :runtime runtime
                      :output-dir out-dir
                      :sdk-dir lispm-package-test--repo
                      :sign nil
                      :compile-launcher nil)
                     :type 'lispm-package-missing-asset-error))
               (msg (cadr err)))
          (should (string-match-p "missing\\.icns" msg))
          (should (string-match-p "missing-entry\\.el" msg))
          (should (string-match-p "missing-dep\\.el" msg))
          (should (string-match-p "missing-res\\.txt" msg))
          (should-not (file-exists-p (expand-file-name "Broken.app" out-dir))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-fails-early-on-invalid-or-old-runtime ()
  "Missing, incomplete, or pre-30.1 Emacs runtimes signal runtime errors."
  (let ((tmp (make-temp-file "lispm-pkg-rt-" t)))
    (unwind-protect
        (progn
          (should-error
           (lispm-package-validate-runtime (expand-file-name "NoSuch.app" tmp))
           :type 'lispm-package-runtime-error)
          (let ((incomplete (expand-file-name "Incomplete.app" tmp)))
            (make-directory incomplete t)
            (let ((err (should-error (lispm-package-validate-runtime incomplete)
                                     :type 'lispm-package-runtime-error)))
              (should (string-match-p "Contents/MacOS/Emacs" (cadr err)))
              (should (string-match-p "Contents/Resources/lisp" (cadr err)))))
          (let* ((old (lispm-package-test--make-mock-runtime tmp "29.4"))
                 (err (should-error (lispm-package-validate-runtime old)
                                    :type 'lispm-package-runtime-error)))
            (should (string-match-p "29\\.4" (cadr err)))
            (should (string-match-p "30\\.1" (cadr err)))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-hello-counter-relocates-and-loads-fixture ()
  "Packaged hello-counter runs from a path with spaces, loads fixture, and works."
  (let* ((tmp (make-temp-file "lispm-pkg-counter-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (out-dir (expand-file-name "build-out" tmp))
         (fixture (expand-file-name "greeting.txt" tmp))
         (icon (expand-file-name "Counter.icns" tmp))
         (relocated-dir (expand-file-name "Clean Account With Spaces" tmp))
         (clean-home (expand-file-name "clean-home" tmp))
         (state-dir (expand-file-name "app-state" tmp)))
    (unwind-protect
        (progn
          (with-temp-file fixture (insert "Hello from bundle fixture!\n"))
          (with-temp-file icon (insert "ICNS"))
          (make-directory clean-home t)
          (let* ((spec (lispm-package-make-spec
                        `(:name "Hello Counter"
                          :bundle-id "org.lispmachinelab.hello-counter"
                          :version "1.2.3"
                          :icon ,icon
                          :entry lispm-ui-example-counter
                          :entry-file ,(expand-file-name "examples/hello-counter.el"
                                                         lispm-package-test--repo)
                          :resources ((,fixture . "fixtures/greeting.txt"))
                          :look classic)
                        tmp))
                 (built (lispm-package-build-macos
                         spec
                         :runtime runtime
                         :output-dir out-dir
                         :sdk-dir lispm-package-test--repo
                         :sign nil
                         :compile-launcher nil))
                 (moved (expand-file-name "Hello Counter.app" relocated-dir)))
            (should (file-directory-p built))
            (should (file-exists-p
                     (expand-file-name "Contents/Resources/Counter.icns" built)))
            (let ((plist-text
                   (with-temp-buffer
                     (insert-file-contents
                      (expand-file-name "Contents/Info.plist" built))
                     (buffer-string))))
              (should (string-match-p "org\\.lispmachinelab\\.hello-counter" plist-text))
              (should (string-match-p "Counter\\.icns" plist-text))
              (should-not (string-match-p "CFBundleIconName" plist-text)))
            ;; Move bundle into a directory containing spaces and delete build dir.
            (make-directory relocated-dir t)
            (rename-file built moved)
            (delete-directory out-dir t)
            (let* ((probe
                    (prin1-to-string
                     '(progn
                        (run-hooks 'emacs-startup-hook)
                        (let* ((buf (get-buffer "*Counter*"))
                               (app (and buf (buffer-local-value 'lispm-kit-app--current buf)))
                               (res-path (lispm-kit-app-resource-file "fixtures/greeting.txt"))
                               (res-text (with-temp-buffer
                                           (insert-file-contents res-path)
                                           (string-trim (buffer-string)))))
                          (with-current-buffer buf
                            (call-interactively #'lispm-ui-example-counter-inc)
                            (call-interactively #'lispm-ui-example-counter-inc))
                          (princ
                           (format "OK|standalone=%S|ui=%s|fixture=%s|count=%d\n"
                                   (lispm-kit-app-standalone-p)
                                   lispm-ui-directory
                                   res-text
                                   (plist-get (lispm-kit-app-state app) :count)))))))
                   (res (lispm-package-test--run-bundled-emacs
                         moved clean-home state-dir probe)))
              (should (eql (car res) 0))
              (should (string-match-p "OK|standalone=t|" (cdr res)))
              (should (string-match-p "Clean Account With Spaces/Hello Counter\\.app" (cdr res)))
              (should (string-match-p "fixture=Hello from bundle fixture!" (cdr res)))
              (should (string-match-p "count=5" (cdr res))))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-define-app-entry-and-state-persists-across-reopen ()
  "A `lispm-kit-define-app' entry loads deps and recovers state after quit."
  (let* ((tmp (make-temp-file "lispm-pkg-stateful-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (out-dir (expand-file-name "dist" tmp))
         (moved-dir (expand-file-name "User Space Dir" tmp))
         (clean-home (expand-file-name "home" tmp))
         (state-dir (expand-file-name "state" tmp))
         (dep-file (expand-file-name "helper-dep.el" tmp))
         (app-file (expand-file-name "stateful-demo.el" tmp)))
    (unwind-protect
        (progn
          (make-directory clean-home t)
          (with-temp-file dep-file
            (insert ";;; helper-dep.el --- Dep -*- lexical-binding: t; -*-\n"
                    "(defun helper-dep-magic () 42)\n"
                    "(provide 'helper-dep)\n"))
          (with-temp-file app-file
            (insert ";;; stateful-demo.el --- Stateful app -*- lexical-binding: t; -*-\n"
                    "(require 'lispm-ui)\n"
                    "(require 'helper-dep)\n"
                    "(lispm-kit-define-app stateful-demo-app\n"
                    "  :title \"Stateful Demo\"\n"
                    "  :version \"1.0.0\"\n"
                    "  :state-file \"demo-state.eld\"\n"
                    "  :initial-state '(:count 0)\n"
                    "  :default-route 'home\n"
                    "  :routes `((home :label \"Home\"\n"
                    "                  :render ,(lambda (_app state _p)\n"
                    "                             (insert (format \"Count: %d\" (plist-get state :count)))))))\n"
                    "(provide 'stateful-demo)\n"))
          (let* ((spec (lispm-package-make-spec
                        `(:name "Stateful Demo"
                          :bundle-id "org.lispmachinelab.stateful-demo"
                          :entry stateful-demo-app
                          :entry-file ,app-file
                          :dependencies (,dep-file))
                        tmp))
                 (built (lispm-package-build-macos
                         spec
                         :runtime runtime
                         :output-dir out-dir
                         :sdk-dir lispm-package-test--repo
                         :sign nil
                         :compile-launcher nil))
                 (moved (expand-file-name "Stateful Demo.app" moved-dir)))
            (make-directory moved-dir t)
            (rename-file built moved)
            ;; First run: verify dep works, mutate state to 42, and quit.
            (let ((run1 (lispm-package-test--run-bundled-emacs
                         moved clean-home state-dir
                         (prin1-to-string
                          '(progn
                             (run-hooks 'emacs-startup-hook)
                             (let* ((buf (get-buffer "*Stateful Demo*"))
                                    (app (buffer-local-value 'lispm-kit-app--current buf)))
                               (lispm-kit-app-dispatch
                                app (lambda (s) (plist-put s :count (helper-dep-magic))))
                               (run-hooks 'kill-emacs-hook)
                               (princ (format "RUN1=%d\n"
                                              (plist-get (lispm-kit-app-state app) :count)))))))))
              (should (eql (car run1) 0))
              (should (string-match-p "RUN1=42" (cdr run1)))
              (should (file-exists-p (expand-file-name "demo-state.eld" state-dir))))
            ;; Second run: reopen and verify persisted state (42) is recovered.
            (let ((run2 (lispm-package-test--run-bundled-emacs
                         moved clean-home state-dir
                         (prin1-to-string
                          '(progn
                             (run-hooks 'emacs-startup-hook)
                             (let* ((buf (get-buffer "*Stateful Demo*"))
                                    (app (buffer-local-value 'lispm-kit-app--current buf)))
                               (princ (format "RUN2=%d\n"
                                              (plist-get (lispm-kit-app-state app) :count)))))))))
              (should (eql (car run2) 0))
              (should (string-match-p "RUN2=42" (cdr run2))))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-batch-cli-builds-and-reports-errors ()
  "Batch CLI builds from a manifest file and exits non-zero on missing assets."
  (let* ((tmp (make-temp-file "lispm-pkg-cli-" t))
         (runtime (lispm-package-test--make-mock-runtime tmp "31.1"))
         (out-dir (expand-file-name "out" tmp))
         (manifest (expand-file-name "app.eld" tmp))
         (bad-manifest (expand-file-name "bad.eld" tmp))
         (emacs-exe (expand-file-name invocation-name invocation-directory)))
    (unwind-protect
        (progn
          (with-temp-file manifest
            (prin1 `(:name "CLI Counter"
                     :bundle-id "org.lispmachinelab.cli-counter"
                     :entry lispm-ui-example-counter
                     :entry-file ,(expand-file-name "examples/hello-counter.el"
                                                    lispm-package-test--repo))
                   (current-buffer)))
          (with-temp-file bad-manifest
            (prin1 '(:name "Bad CLI"
                     :bundle-id "org.lispmachinelab.bad-cli"
                     :entry lispm-ui-example-counter
                     :entry-file "nonexistent-entry.el")
                   (current-buffer)))
          (with-temp-buffer
            (let ((code (call-process emacs-exe nil t nil
                                      "-Q" "--batch"
                                      "-L" lispm-package-test--repo
                                      "-l" "lispm-ui"
                                      "-l" "lispm-package"
                                      "-f" "lispm-package-batch-build"
                                      "--"
                                      "--manifest" manifest
                                      "--runtime" runtime
                                      "--output" out-dir
                                      "--no-sign"
                                      "--no-launcher")))
              (should (eql code 0))
              (should (file-directory-p
                       (expand-file-name "CLI Counter.app" out-dir)))))
          (with-temp-buffer
            (let ((code (call-process emacs-exe nil t nil
                                      "-Q" "--batch"
                                      "-L" lispm-package-test--repo
                                      "-l" "lispm-ui"
                                      "-l" "lispm-package"
                                      "-f" "lispm-package-batch-build"
                                      "--"
                                      "--manifest" bad-manifest
                                      "--runtime" runtime
                                      "--output" out-dir
                                      "--no-sign"
                                      "--no-launcher")))
              (should (eql code 1))
              (should (string-match-p "nonexistent-entry\\.el" (buffer-string))))))
      (delete-directory tmp t))))

(ert-deftest lispm-package-review-hardening-checks ()
  "Reject path traversal, filename collisions, missing CLI values, and Emacs name clash."
  ;; 1. Resource destination path traversal rejected.
  (should-error
   (lispm-package-make-spec
    '(:name "Safe" :bundle-id "org.example.safe" :entry foo
      :resources (("a.txt" . "../escape.txt"))))
   :type 'lispm-package-validation-error)
  (should-error
   (lispm-package-make-spec
    '(:name "Safe" :bundle-id "org.example.safe" :entry foo
      :resources (("a.txt" . "/etc/passwd"))))
   :type 'lispm-package-validation-error)
  ;; 2. App named "Emacs" does not overwrite Contents/MacOS/Emacs.
  (let ((spec (lispm-package-make-spec
               '(:name "Emacs" :bundle-id "org.example.emacs" :entry foo))))
    (should (equal (lispm-package--executable-name spec) "EmacsLauncher")))
  ;; 3. Missing CLI value raises validation error naming the flag.
  (let ((err (should-error (lispm-package--parse-cli-args '("--output"))
                           :type 'lispm-package-validation-error)))
    (should (string-match-p "--output" (cadr err))))
  ;; 4. Duplicate basenames in :files or :dependencies are rejected.
  (let* ((tmp (make-temp-file "lispm-pkg-dup-" t))
         (a (expand-file-name "a/util.el" tmp))
         (b (expand-file-name "b/util.el" tmp))
         (dest (expand-file-name "dest" tmp)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory a) t)
          (make-directory (file-name-directory b) t)
          (with-temp-file a (insert ";; a\n"))
          (with-temp-file b (insert ";; b\n"))
          (let ((spec (lispm-package-make-spec
                       `(:name "Dup" :bundle-id "org.example.dup" :entry foo
                         :files (,a ,b))
                       tmp)))
            (should-error (lispm-package--stage-app-files spec dest)
                          :type 'lispm-package-validation-error)))
      (delete-directory tmp t))))

(ert-deftest lispm-package-native-launcher-ignores-dot-emacs-and-native-load-path ()
  "Compiled macOS launcher ignores ~/.emacs and clears EMACSNATIVELOADPATH."
  (let* ((emacs-app (directory-file-name
                     (expand-file-name "../.." invocation-directory))))
    (skip-unless (and (eq system-type 'darwin)
                      (or (executable-find "cc") (executable-find "clang"))
                      (file-directory-p emacs-app)
                      (file-exists-p (expand-file-name "Contents/MacOS/Emacs" emacs-app))
                      (file-exists-p (expand-file-name "Contents/Info.plist" emacs-app))
                      (file-directory-p (expand-file-name "Contents/Resources/lisp" emacs-app))))
    (let* ((tmp (make-temp-file "lispm-pkg-native-" t))
           (out-dir (expand-file-name "dist" tmp))
           (clean-home (expand-file-name "clean home" tmp))
           (fixture (expand-file-name "fx.txt" tmp)))
      (unwind-protect
          (progn
            (with-temp-file fixture (insert "Native launcher fixture\n"))
            (make-directory clean-home t)
            ;; Poison ~/.emacs so any user init lookup fails loudly.
            (with-temp-file (expand-file-name ".emacs" clean-home)
              (insert "(error \"USER DOT-EMACS SHOULD NEVER RUN\")\n"))
            (let* ((spec (lispm-package-make-spec
                          `(:name "Native Counter"
                            :bundle-id "org.lispmachinelab.native-counter"
                            :entry lispm-ui-example-counter
                            :entry-file ,(expand-file-name "examples/hello-counter.el"
                                                           lispm-package-test--repo)
                            :resources ((,fixture . "fx.txt"))
                            :look classic)
                          tmp))
                   (built (lispm-package-build-macos
                           spec
                           :runtime emacs-app
                           :output-dir out-dir
                           :sdk-dir lispm-package-test--repo
                           :sign nil
                           :compile-launcher t))
                   (launcher (expand-file-name "Contents/MacOS/Native Counter" built))
                   (out-file (expand-file-name "native-out.txt" tmp))
                   (process-environment
                    (append (list (concat "HOME=" clean-home)
                                  "TERM=xterm-256color"
                                  "EMACSLOADPATH=/nonexistent/host/lisp"
                                  "EMACSNATIVELOADPATH=/nonexistent/host/eln")
                            (seq-remove
                             (lambda (e)
                               (string-match-p
                                "\\`\\(?:HOME\\|TERM\\|EMACSLOADPATH\\|EMACSNATIVELOADPATH\\)="
                                e))
                             process-environment)))
                   (default-directory clean-home))
              (let ((code (call-process
                           "script" nil nil nil
                           "-q" "/dev/null"
                           launcher "-nw"
                           "--eval"
                           (prin1-to-string
                            `(add-hook
                              'emacs-startup-hook
                              (lambda ()
                                (let ((buf (get-buffer "*Counter*"))
                                      (txt (with-temp-buffer
                                             (insert-file-contents
                                              (lispm-kit-app-resource-file "fx.txt"))
                                             (string-trim (buffer-string)))))
                                  (with-temp-file ,out-file
                                    (insert (format "OK|buf=%S|native=%S|fx=%s\n"
                                                    (and buf t)
                                                    (getenv "EMACSNATIVELOADPATH")
                                                    txt)))
                                  (kill-emacs 0)))
                              t)))))
                (should (eql code 0))
                (should (file-exists-p out-file))
                (let ((res (with-temp-buffer
                             (insert-file-contents out-file)
                             (buffer-string))))
                  (should (string-match-p "OK|buf=t|native=nil|fx=Native launcher fixture"
                                          res))))))
        (delete-directory tmp t)))))

(ert-deftest lispm-package-copy-sdk-filters-elc-materializes-symlinks-and-excludes-output ()
  "`lispm-package--copy-sdk' skips `.elc' and hidden entries, dereferences external symlinks, and excludes nested output."
  (let* ((tmp (make-temp-file "lispm-pkg-sdk-" t))
         (ext (expand-file-name "ext" tmp))
         (sdk (expand-file-name "sdk" tmp))
         (src (expand-file-name "src" sdk))
         (core (expand-file-name "core" src))
         (nested-out (expand-file-name "dist" src))
         (dest (expand-file-name "staged" tmp))
         (symlink-ok nil))
    (unwind-protect
        (progn
          (make-directory ext t)
          (make-directory core t)
          (make-directory nested-out t)
          (with-temp-file (expand-file-name "lispm-ui.el" sdk)
            (insert "(provide 'lispm-ui)\n"))
          (with-temp-file (expand-file-name "lispm-ui-base.elc" core)
            (insert ";ELC\n"))
          (with-temp-file (expand-file-name "external-base.el" ext)
            (insert "(provide 'lispm-ui-base)\n"))
          (setq symlink-ok
                (ignore-errors
                  (make-symbolic-link (expand-file-name "external-base.el" ext)
                                      (expand-file-name "lispm-ui-base.el" core))
                  ;; Hidden Emacs lockfile symlink and excluded `.elc' dangling link must be skipped.
                  (make-symbolic-link "user@host.1234"
                                      (expand-file-name ".#lispm-ui-base.el" core))
                  (make-symbolic-link "/nonexistent/stale.elc"
                                      (expand-file-name "stale.elc" core))
                  t))
          (unless symlink-ok
            (copy-file (expand-file-name "external-base.el" ext)
                       (expand-file-name "lispm-ui-base.el" core) t))
          (with-temp-file (expand-file-name "lispm-stale.el" nested-out)
            (insert "(provide 'lispm-stale)\n"))
          (lispm-package--copy-sdk sdk dest nested-out nil nil)
          (should (file-exists-p (expand-file-name "lispm-ui.el" dest)))
          (should-not (file-exists-p (expand-file-name "src/core/lispm-ui-base.elc" dest)))
          (should-not (file-exists-p (expand-file-name "src/core/.#lispm-ui-base.el" dest)))
          (should-not (file-exists-p (expand-file-name "src/dist" dest)))
          (let ((staged-base (expand-file-name "src/core/lispm-ui-base.el" dest)))
            (should (file-exists-p staged-base))
            (when symlink-ok
              (should-not (file-symlink-p staged-base))
              (delete-directory ext t)
              (should (file-readable-p staged-base)))))
      (delete-directory tmp t))))

(provide 'lispm-package-build-test)
;;; lispm-package-build-test.el ends here
