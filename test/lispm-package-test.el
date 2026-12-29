;;; lispm-package-test.el --- Tests for standalone app packaging -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Verify `lispm-package' manifest validation, early failure on missing
;; assets/runtimes, relocatable `.app' bundle generation, isolated load-path,
;; bundle-relative resources, plain interactive and `lispm-kit-define-app'
;; entry points, and state persistence across quit and reopen.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'lispm-kit-app)
(require 'lispm-package)

(defconst lispm-package-test--repo
  (file-name-as-directory
   (expand-file-name
    ".."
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

(ert-deftest lispm-package-kit-app-exit-preserves-project-and-failed-migration ()
  "Exit hook saves to the launch directory and preserves failed-migration state."
  (let* ((tmp (make-temp-file "lispm-pkg-exit-" t))
         (dir-a (file-name-as-directory (expand-file-name "project-a" tmp)))
         (dir-b (file-name-as-directory (expand-file-name "project-b" tmp)))
         (state-a (expand-file-name "state.eld" dir-a))
         (state-b (expand-file-name "state.eld" dir-b))
         (mig-dir (file-name-as-directory (expand-file-name "mig" tmp)))
         (mig-file (expand-file-name "mig.eld" mig-dir))
         (app-a nil)
         (app-mig nil)
         (other-buf nil))
    (unwind-protect
        (progn
          (make-directory dir-a t)
          (make-directory dir-b t)
          (make-directory mig-dir t)
          (with-temp-file state-a (insert "(:version 1 :state (:count 8))\n"))
          (with-temp-file state-b (insert "(:version 1 :state (:count 18))\n"))
          (with-temp-file mig-file (insert "(:version 1 :state (:count 27))\n"))
          (lispm-kit-app-register
           'lispm-pkg-test-rel-app 'lispm-ui-view-mode
           :title "Rel State Test"
           :state-file "state.eld"
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (lispm-kit-app-register
           'lispm-pkg-test-mig-app 'lispm-ui-view-mode
           :title "Mig State Test"
           :state-file mig-file
           :state-version 2
           :migrate (lambda (_v _s) (error "boom"))
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          ;; Launch in dir-a, mutate 8 -> 42, switch to buffer in dir-b, exit.
          (let ((default-directory dir-a))
            (setq app-a (lispm-kit-app-launch 'lispm-pkg-test-rel-app))
            (should (= (plist-get (lispm-kit-app-state app-a) :count) 8))
            (lispm-kit-app-dispatch app-a (lambda (s) (plist-put s :count 42))))
          (setq other-buf (generate-new-buffer "*other-project*"))
          (with-current-buffer other-buf
            (setq default-directory dir-b)
            (lispm-kit-app--save-all-on-exit))
          (let ((a-data (with-temp-buffer (insert-file-contents state-a) (read (current-buffer))))
                (b-data (with-temp-buffer (insert-file-contents state-b) (read (current-buffer)))))
            (should (= (plist-get (plist-get a-data :state) :count) 42))
            (should (= (plist-get (plist-get b-data :state) :count) 18)))
          ;; Failed migration falls back to defaults and preserves original v1 file on exit.
          (setq app-mig (lispm-kit-app-launch 'lispm-pkg-test-mig-app))
          (should (= (plist-get (lispm-kit-app-state app-mig) :count) 0))
          (should-not (lispm-kit-app-instance-dirty app-mig))
          (lispm-kit-app--save-all-on-exit)
          (kill-buffer (lispm-kit-app-instance-buffer app-mig))
          (setq app-mig nil)
          (let ((m-data (with-temp-buffer (insert-file-contents mig-file) (read (current-buffer)))))
            (should (= (plist-get m-data :version) 1))
            (should (= (plist-get (plist-get m-data :state) :count) 27))))
      (when (and app-a (buffer-live-p (lispm-kit-app-instance-buffer app-a)))
        (kill-buffer (lispm-kit-app-instance-buffer app-a)))
      (when (and app-mig (buffer-live-p (lispm-kit-app-instance-buffer app-mig)))
        (kill-buffer (lispm-kit-app-instance-buffer app-mig)))
      (when (buffer-live-p other-buf) (kill-buffer other-buf))
      (remhash 'lispm-pkg-test-rel-app lispm-kit-app--registry)
      (remhash 'lispm-pkg-test-mig-app lispm-kit-app--registry)
      (delete-directory tmp t))))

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

(ert-deftest lispm-package-round2-state-mode-hook-and-unreadable-file ()
  "Mode-hook state-file resolves before load, and unreadable files are preserved."
  (let* ((tmp (make-temp-file "lispm-pkg-r2-state-" t))
         (hook-file (expand-file-name "hook-state.eld" tmp))
         (unreadable-file (expand-file-name "locked-state.eld" tmp))
         (app-hook nil)
         (app-locked nil))
    (unwind-protect
        (progn
          (with-temp-file hook-file (insert "(:version 1 :state (:count 42))\n"))
          (with-temp-file unreadable-file (insert "(:version 1 :state (:count 42))\n"))
          ;; 1. Mode hook sets buffer-local filename used by :state-file lambda.
          (defvar-local lispm-pkg-r2--hook-path nil)
          (define-derived-mode lispm-pkg-r2-hook-mode lispm-ui-view-mode "R2Hook"
            (setq-local lispm-pkg-r2--hook-path hook-file))
          (lispm-kit-app-register
           'lispm-pkg-r2-hook-app 'lispm-pkg-r2-hook-mode
           :title "R2 Hook App"
           :state-file (lambda () lispm-pkg-r2--hook-path)
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-hook (lispm-kit-app-launch 'lispm-pkg-r2-hook-app))
          (should (= (plist-get (lispm-kit-app-state app-hook) :count) 42))
          (lispm-kit-app-dispatch app-hook (lambda (s) (plist-put s :count 43)))
          (kill-buffer (lispm-kit-app-instance-buffer app-hook))
          (setq app-hook nil)
          (let ((saved (with-temp-buffer (insert-file-contents hook-file) (read (current-buffer)))))
            (should (= (plist-get (plist-get saved :state) :count) 43)))
          ;; 2. Mode-000 unreadable state file is NOT overwritten on exit.
          (unless (eq system-type 'windows-nt)
            (set-file-modes unreadable-file #o000)
            (lispm-kit-app-register
             'lispm-pkg-r2-locked-app 'lispm-ui-view-mode
             :title "R2 Locked App"
             :state-file unreadable-file
             :initial-state '(:count 0)
             :default-route 'home
             :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
            (setq app-locked (lispm-kit-app-launch 'lispm-pkg-r2-locked-app))
            (should (lispm-kit-app-instance-state-load-failed app-locked))
            (lispm-kit-app-dispatch app-locked (lambda (s) (plist-put s :count 1)))
            (lispm-kit-app--save-all-on-exit)
            (kill-buffer (lispm-kit-app-instance-buffer app-locked))
            (setq app-locked nil)
            (set-file-modes unreadable-file #o644)
            (let ((orig (with-temp-buffer
                          (insert-file-contents unreadable-file)
                          (read (current-buffer)))))
              (should (= (plist-get (plist-get orig :state) :count) 42)))))
      (when (file-exists-p unreadable-file)
        (ignore-errors (set-file-modes unreadable-file #o644)))
      (when (and app-hook (buffer-live-p (lispm-kit-app-instance-buffer app-hook)))
        (kill-buffer (lispm-kit-app-instance-buffer app-hook)))
      (when (and app-locked (buffer-live-p (lispm-kit-app-instance-buffer app-locked)))
        (kill-buffer (lispm-kit-app-instance-buffer app-locked)))
      (remhash 'lispm-pkg-r2-hook-app lispm-kit-app--registry)
      (remhash 'lispm-pkg-r2-locked-app lispm-kit-app--registry)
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

(ert-deftest lispm-package-round3-kit-app-mode-dir-on-mount-and-store-set ()
  "Verify mode-hook default-directory, :on-mount explicit save, and direct store-set autosave."
  (let* ((tmp (make-temp-file "lispm-pkg-r3-state-" t))
         (caller-dir (file-name-as-directory (expand-file-name "caller" tmp)))
         (app-dir (file-name-as-directory (expand-file-name "app-proj" tmp)))
         (caller-state (expand-file-name "state.eld" caller-dir))
         (app-state (expand-file-name "state.eld" app-dir))
         (mount-state (expand-file-name "mount-state.eld" tmp))
         (app1 nil)
         (app2 nil))
    (unwind-protect
        (progn
          (make-directory caller-dir t)
          (make-directory app-dir t)
          (with-temp-file caller-state (insert "(:version 1 :state (:count 18))\n"))
          (with-temp-file app-state (insert "(:version 1 :state (:count 42))\n"))
          ;; 1. Mode hook sets default-directory to app-dir; launched from caller-dir.
          (define-derived-mode lispm-pkg-r3-proj-mode lispm-ui-view-mode "R3Proj"
            (setq default-directory app-dir))
          (lispm-kit-app-register
           'lispm-pkg-r3-proj-app 'lispm-pkg-r3-proj-mode
           :title "R3 Proj App"
           :state-file "state.eld"
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (let ((default-directory caller-dir))
            (setq app1 (lispm-kit-app-launch 'lispm-pkg-r3-proj-app)))
          (should (= (plist-get (lispm-kit-app-state app1) :count) 42))
          ;; Direct lispm-ui-store-set without dispatch still triggers autosave on close.
          (lispm-ui-store-set (lispm-kit-app-instance-store app1) :count 43)
          (kill-buffer (lispm-kit-app-instance-buffer app1))
          (setq app1 nil)
          (let ((c-data (with-temp-buffer (insert-file-contents caller-state) (read (current-buffer))))
                (a-data (with-temp-buffer (insert-file-contents app-state) (read (current-buffer)))))
            (should (= (plist-get (plist-get c-data :state) :count) 18))
            (should (= (plist-get (plist-get a-data :state) :count) 43)))
          ;; 2. Explicit save works when :state-file callback acquires filename in :on-mount.
          (defvar-local lispm-pkg-r3--mount-path nil)
          (lispm-kit-app-register
           'lispm-pkg-r3-mount-app 'lispm-ui-view-mode
           :title "R3 Mount App"
           :state-file (lambda () lispm-pkg-r3--mount-path)
           :initial-state '(:count 7)
           :default-route 'home
           :on-mount (lambda (app)
                       (with-current-buffer (lispm-kit-app-instance-buffer app)
                         (setq-local lispm-pkg-r3--mount-path mount-state)))
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app2 (lispm-kit-app-launch 'lispm-pkg-r3-mount-app))
          (should (equal (lispm-kit-app-save-state app2) mount-state))
          (should (file-exists-p mount-state)))
      (when (and app1 (buffer-live-p (lispm-kit-app-instance-buffer app1)))
        (kill-buffer (lispm-kit-app-instance-buffer app1)))
      (when (and app2 (buffer-live-p (lispm-kit-app-instance-buffer app2)))
        (kill-buffer (lispm-kit-app-instance-buffer app2)))
      (remhash 'lispm-pkg-r3-proj-app lispm-kit-app--registry)
      (remhash 'lispm-pkg-r3-mount-app lispm-kit-app--registry)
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

(ert-deftest lispm-package-round4-store-read-vs-write-and-post-mount-autosave ()
  "Reading absent store key does not autosave; :on-mount filename autosaves new files only."
  (let* ((tmp (make-temp-file "lispm-pkg-r4-state-" t))
         (shared-file (expand-file-name "shared.eld" tmp))
         (mount-new (expand-file-name "mount-new.eld" tmp))
         (mount-existing (expand-file-name "mount-existing.eld" tmp))
         (app-a nil)
         (app-new nil)
         (app-ex nil))
    (unwind-protect
        (progn
          ;; 1. Process A loads 42, only calls lispm-ui-store-get on absent :selection;
          ;;    Process B writes 111; Process A exits and must NOT overwrite 111.
          (with-temp-file shared-file (insert "(:version 1 :state (:count 42))\n"))
          (lispm-kit-app-register
           'lispm-pkg-r4-read-app 'lispm-ui-view-mode
           :title "R4 Read App"
           :state-file shared-file
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-a (lispm-kit-app-launch 'lispm-pkg-r4-read-app))
          (should (null (lispm-ui-store-get (lispm-kit-app-instance-store app-a) :selection)))
          (with-temp-file shared-file (insert "(:version 1 :state (:count 111))\n"))
          (lispm-kit-app--save-all-on-exit)
          (kill-buffer (lispm-kit-app-instance-buffer app-a))
          (setq app-a nil)
          (let ((disk (with-temp-buffer (insert-file-contents shared-file) (read (current-buffer)))))
            (should (= (plist-get (plist-get disk :state) :count) 111)))
          ;; 2. :on-mount sets a NEW filename: dispatch 7->8 and close autosaves 8.
          (defvar-local lispm-pkg-r4--path nil)
          (lispm-kit-app-register
           'lispm-pkg-r4-mount-new 'lispm-ui-view-mode
           :title "R4 Mount New"
           :state-file (lambda () lispm-pkg-r4--path)
           :initial-state '(:count 7)
           :default-route 'home
           :on-mount (lambda (app)
                       (with-current-buffer (lispm-kit-app-instance-buffer app)
                         (setq-local lispm-pkg-r4--path mount-new)))
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-new (lispm-kit-app-launch 'lispm-pkg-r4-mount-new))
          (lispm-kit-app-dispatch app-new (lambda (s) (plist-put s :count 8)))
          (kill-buffer (lispm-kit-app-instance-buffer app-new))
          (setq app-new nil)
          (should (file-exists-p mount-new))
          (let ((saved (with-temp-buffer (insert-file-contents mount-new) (read (current-buffer)))))
            (should (= (plist-get (plist-get saved :state) :count) 8)))
          ;; 3. :on-mount sets an EXISTING unloaded filename: autosave must NOT overwrite it.
          (with-temp-file mount-existing (insert "(:version 1 :state (:count 99))\n"))
          (lispm-kit-app-register
           'lispm-pkg-r4-mount-ex 'lispm-ui-view-mode
           :title "R4 Mount Existing"
           :state-file (lambda () lispm-pkg-r4--path)
           :initial-state '(:count 7)
           :default-route 'home
           :on-mount (lambda (app)
                       (with-current-buffer (lispm-kit-app-instance-buffer app)
                         (setq-local lispm-pkg-r4--path mount-existing)))
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-ex (lispm-kit-app-launch 'lispm-pkg-r4-mount-ex))
          (lispm-kit-app-dispatch app-ex (lambda (s) (plist-put s :count 8)))
          (kill-buffer (lispm-kit-app-instance-buffer app-ex))
          (setq app-ex nil)
          (let ((kept (with-temp-buffer (insert-file-contents mount-existing) (read (current-buffer)))))
            (should (= (plist-get (plist-get kept :state) :count) 99))))
      (when (and app-a (buffer-live-p (lispm-kit-app-instance-buffer app-a)))
        (kill-buffer (lispm-kit-app-instance-buffer app-a)))
      (when (and app-new (buffer-live-p (lispm-kit-app-instance-buffer app-new)))
        (kill-buffer (lispm-kit-app-instance-buffer app-new)))
      (when (and app-ex (buffer-live-p (lispm-kit-app-instance-buffer app-ex)))
        (kill-buffer (lispm-kit-app-instance-buffer app-ex)))
      (remhash 'lispm-pkg-r4-read-app lispm-kit-app--registry)
      (remhash 'lispm-pkg-r4-mount-new lispm-kit-app--registry)
      (remhash 'lispm-pkg-r4-mount-ex lispm-kit-app--registry)
      (delete-directory tmp t))))

(ert-deftest lispm-package-pr74-signal-versions-on-mount-buf-and-rel-links ()
  "Verify :on-mount buffer switch, signal-set/update autosave, no-op preservation, and relative runtime links."
  (let* ((tmp (make-temp-file "lispm-pkg-pr74-" t))
         (app-file (expand-file-name "app.eld" tmp))
         (other-file (expand-file-name "other.eld" tmp))
         (sig-file (expand-file-name "sig.eld" tmp))
         (noop-file (expand-file-name "noop.eld" tmp))
         (other-buf nil)
         (app-m nil)
         (app-s nil)
         (app-n nil))
    (unwind-protect
        (progn
          ;; 1. :on-mount switches to another buffer with its own local path.
          (defvar-local lispm-pkg-pr74--path nil)
          (with-temp-file other-file (insert "(:version 1 :state (:count 111))\n"))
          (setq other-buf (generate-new-buffer "*pr74-other*"))
          (with-current-buffer other-buf
            (setq-local lispm-pkg-pr74--path other-file))
          (lispm-kit-app-register
           'lispm-pkg-pr74-mount 'lispm-ui-view-mode
           :title "PR74 Mount"
           :state-file (lambda () lispm-pkg-pr74--path)
           :initial-state '(:count 7)
           :default-route 'home
           :on-mount (lambda (app)
                       (with-current-buffer (lispm-kit-app-instance-buffer app)
                         (setq-local lispm-pkg-pr74--path app-file))
                       (pop-to-buffer other-buf))
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-m (lispm-kit-app-launch 'lispm-pkg-pr74-mount))
          (lispm-kit-app-dispatch app-m (lambda (s) (plist-put s :count 8)))
          (lispm-kit-app-save-state app-m)
          (kill-buffer (lispm-kit-app-instance-buffer app-m))
          (setq app-m nil)
          (should (file-exists-p app-file))
          (should (= 8 (plist-get (plist-get (with-temp-buffer (insert-file-contents app-file) (read (current-buffer))) :state) :count)))
          (should (= 111 (plist-get (plist-get (with-temp-buffer (insert-file-contents other-file) (read (current-buffer))) :state) :count)))
          ;; 2. Direct lispm-ui-signal-set and lispm-ui-signal-update persist on close.
          (with-temp-file sig-file (insert "(:version 1 :state (:count 42))\n"))
          (lispm-kit-app-register
           'lispm-pkg-pr74-sig 'lispm-ui-view-mode
           :title "PR74 Sig"
           :state-file sig-file
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-s (lispm-kit-app-launch 'lispm-pkg-pr74-sig))
          (lispm-ui-signal-set (lispm-ui-store-signal (lispm-kit-app-instance-store app-s) :count) 43)
          (kill-buffer (lispm-kit-app-instance-buffer app-s))
          (setq app-s nil)
          (should (= 43 (plist-get (plist-get (with-temp-buffer (insert-file-contents sig-file) (read (current-buffer))) :state) :count)))
          ;; 3. Same-value set, identity update, unchanged reset, and failed updater keep newer 111.
          (with-temp-file noop-file (insert "(:version 1 :state (:count 42))\n"))
          (lispm-kit-app-register
           'lispm-pkg-pr74-noop 'lispm-ui-view-mode
           :title "PR74 Noop"
           :state-file noop-file
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-n (lispm-kit-app-launch 'lispm-pkg-pr74-noop))
          (let ((st (lispm-kit-app-instance-store app-n)))
            (lispm-ui-store-set st :count 42)
            (lispm-ui-store-update st :count #'identity)
            (lispm-ui-store-reset st '(:count 42))
            (ignore-errors (lispm-ui-store-update st :count (lambda (_) (error "fail")))))
          (with-temp-file noop-file (insert "(:version 1 :state (:count 111))\n"))
          (lispm-kit-app--save-all-on-exit)
          (kill-buffer (lispm-kit-app-instance-buffer app-n))
          (setq app-n nil)
          (should (= 111 (plist-get (plist-get (with-temp-buffer (insert-file-contents noop-file) (read (current-buffer))) :state) :count)))
          ;; 4. Relative external runtime symlink resolves against source runtime, not output dir.
          (unless (eq system-type 'windows-nt)
            (let* ((prefix (expand-file-name "prefix" tmp))
                   (rt-parent (expand-file-name "libexec" prefix))
                   (rt (lispm-package-test--make-mock-runtime rt-parent "31.1"))
                   (src-lisp (expand-file-name "share/lisp" prefix))
                   (out-base (expand-file-name "out-wrap/a/b" tmp))
                   (decoy-lisp (expand-file-name "out-wrap/share/lisp" tmp))
                   (entry (expand-file-name "e.el" tmp)))
              (make-directory src-lisp t)
              (make-directory decoy-lisp t)
              (with-temp-file (expand-file-name "marker.el" src-lisp) (insert ";; SOURCE-LISP\n"))
              (with-temp-file (expand-file-name "marker.el" decoy-lisp) (insert ";; DECOY-LISP\n"))
              (with-temp-file entry (insert "(defun pr74-e () (interactive) nil)\n"))
              (delete-directory (expand-file-name "Contents/Resources/lisp" rt) t)
              (make-symbolic-link "../../../../share/lisp"
                                  (expand-file-name "Contents/Resources/lisp" rt))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "RelLinkApp" :bundle-id "org.example.rellink"
                               :entry pr74-e :entry-file ,entry)
                             tmp)
                            :runtime rt :output-dir out-base
                            :sdk-dir lispm-package-test--repo
                            :sign nil :compile-launcher nil)))
                (should (equal (with-temp-buffer
                                 (insert-file-contents
                                  (expand-file-name "Contents/Resources/lisp/marker.el" built))
                                 (buffer-string))
                               ";; SOURCE-LISP\n"))))))
      (when (and app-m (buffer-live-p (lispm-kit-app-instance-buffer app-m)))
        (kill-buffer (lispm-kit-app-instance-buffer app-m)))
      (when (and app-s (buffer-live-p (lispm-kit-app-instance-buffer app-s)))
        (kill-buffer (lispm-kit-app-instance-buffer app-s)))
      (when (and app-n (buffer-live-p (lispm-kit-app-instance-buffer app-n)))
        (kill-buffer (lispm-kit-app-instance-buffer app-n)))
      (when (buffer-live-p other-buf) (kill-buffer other-buf))
      (remhash 'lispm-pkg-pr74-mount lispm-kit-app--registry)
      (remhash 'lispm-pkg-pr74-sig lispm-kit-app--registry)
      (remhash 'lispm-pkg-pr74-noop lispm-kit-app--registry)
      (delete-directory tmp t))))

(ert-deftest lispm-package-pr74-adversarial-invariants ()
  "Test absolute internal runtime links, in-place plist/vector edits, explicit nil keys, and revert-to-baseline."
  (let* ((tmp (make-temp-file "lispm-pkg-adv-" t))
         (inplace-file (expand-file-name "inplace.eld" tmp))
         (vec-file (expand-file-name "vec.eld" tmp))
         (nilkey-file (expand-file-name "nilkey.eld" tmp))
         (revert-file (expand-file-name "revert.eld" tmp))
         (app-p nil)
         (app-v nil)
         (app-k nil)
         (app-r nil))
    (unwind-protect
        (progn
          ;; 1. Absolute internal symlinks inside runtime (icns + lisp) are materialized;
          ;;    originals stay untouched and bundle survives moving/deleting runtime.
          (unless (eq system-type 'windows-nt)
            (let* ((rt (lispm-package-test--make-mock-runtime
                        (expand-file-name "rt-abs" tmp) "31.1"))
                   (orig-dir (expand-file-name "Contents/Resources/Originals" rt))
                   (orig-icns (expand-file-name "Emacs.icns" orig-dir))
                   (orig-lisp (expand-file-name "Contents/Resources/RealLisp" rt))
                   (new-icns (expand-file-name "Emacs.icns" tmp))
                   (entry (expand-file-name "adv-e.el" tmp)))
              (make-directory orig-dir t)
              (make-directory orig-lisp t)
              (with-temp-file orig-icns (insert "SOURCE-ORIG-ICNS"))
              (with-temp-file new-icns (insert "REPLACEMENT-ICNS"))
              (with-temp-file (expand-file-name "cl-lib.el" orig-lisp) (insert ";; real cl-lib\n"))
              (with-temp-file entry (insert "(defun adv-e () (interactive) nil)\n"))
              ;; Absolute symlinks pointing inside the same input runtime.
              (make-symbolic-link orig-icns
                                  (expand-file-name "Contents/Resources/Emacs.icns" rt))
              (delete-directory (expand-file-name "Contents/Resources/lisp" rt) t)
              (make-symbolic-link orig-lisp
                                  (expand-file-name "Contents/Resources/lisp" rt))
              ;; Also keep a valid relative internal symlink to verify it stays relative.
              (make-symbolic-link "Originals/Emacs.icns"
                                  (expand-file-name "Contents/Resources/RelCopy.icns" rt))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "AbsInt" :bundle-id "org.example.absint"
                               :icon ,new-icns :entry adv-e :entry-file ,entry)
                             tmp)
                            :runtime rt :output-dir (expand-file-name "out-abs" tmp)
                            :sdk-dir lispm-package-test--repo
                            :sign nil :compile-launcher nil)))
                ;; Original runtime icon was NOT overwritten!
                (should (equal (with-temp-buffer (insert-file-contents orig-icns) (buffer-string))
                               "SOURCE-ORIG-ICNS"))
                ;; Relative internal link was preserved inside staged bundle.
                (should (equal (file-symlink-p (expand-file-name "Contents/Resources/RelCopy.icns" built))
                               "Originals/Emacs.icns"))
                ;; Deleting entire source runtime leaves built bundle's Resources/lisp intact!
                (delete-directory rt t)
                (should-not (file-symlink-p (expand-file-name "Contents/Resources/lisp" built)))
                (should (file-exists-p
                         (expand-file-name "Contents/Resources/lisp/cl-lib.el" built))))))
          ;; 2. In-place plist mutation via lispm-ui-store-update persists on close.
          (with-temp-file inplace-file (insert "(:version 1 :state (:settings (:theme light)))\n"))
          (lispm-kit-app-register
           'lispm-pkg-adv-plist 'lispm-ui-view-mode
           :title "Adv Plist"
           :state-file inplace-file
           :initial-state '(:settings (:theme light))
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-p (lispm-kit-app-launch 'lispm-pkg-adv-plist))
          (lispm-ui-store-update (lispm-kit-app-instance-store app-p)
                                 :settings #'plist-put :theme 'dark)
          (kill-buffer (lispm-kit-app-instance-buffer app-p))
          (setq app-p nil)
          (let ((saved (with-temp-buffer (insert-file-contents inplace-file) (read (current-buffer)))))
            (should (eq (plist-get (plist-get (plist-get saved :state) :settings) :theme) 'dark)))
          ;; 3. In-place vector mutation via aset inside dispatch persists on close.
          (with-temp-file vec-file (insert "(:version 1 :state (:vec [1 2]))\n"))
          (lispm-kit-app-register
           'lispm-pkg-adv-vec 'lispm-ui-view-mode
           :title "Adv Vec"
           :state-file vec-file
           :initial-state '(:vec [0 0])
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-v (lispm-kit-app-launch 'lispm-pkg-adv-vec))
          (lispm-kit-app-dispatch app-v (lambda (s) (aset (plist-get s :vec) 0 99) s))
          (kill-buffer (lispm-kit-app-instance-buffer app-v))
          (setq app-v nil)
          (let ((saved (with-temp-buffer (insert-file-contents vec-file) (read (current-buffer)))))
            (should (equal (plist-get (plist-get saved :state) :vec) [99 2])))
          ;; 4. Explicitly storing nil for a new key persists the key (plist-member is non-nil).
          (with-temp-file nilkey-file (insert "(:version 1 :state (:count 1))\n"))
          (lispm-kit-app-register
           'lispm-pkg-adv-nilkey 'lispm-ui-view-mode
           :title "Adv NilKey"
           :state-file nilkey-file
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-k (lispm-kit-app-launch 'lispm-pkg-adv-nilkey))
          (lispm-kit-app-dispatch app-k (lambda (s) (plist-put s :accepted nil)))
          (kill-buffer (lispm-kit-app-instance-buffer app-k))
          (setq app-k nil)
          (let* ((saved (with-temp-buffer (insert-file-contents nilkey-file) (read (current-buffer))))
                 (st (plist-get saved :state)))
            (should (plist-member st :accepted))
            (should (null (plist-get st :accepted))))
          ;; 5. Reverting 42 -> 43 -> reset to 42 does NOT overwrite newer 111 on close.
          (with-temp-file revert-file (insert "(:version 1 :state (:count 42))\n"))
          (lispm-kit-app-register
           'lispm-pkg-adv-revert 'lispm-ui-view-mode
           :title "Adv Revert"
           :state-file revert-file
           :initial-state '(:count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-r (lispm-kit-app-launch 'lispm-pkg-adv-revert))
          (let ((st (lispm-kit-app-instance-store app-r)))
            (lispm-ui-store-set st :count 43)
            (lispm-ui-store-reset st))
          (with-temp-file revert-file (insert "(:version 1 :state (:count 111))\n"))
          (lispm-kit-app--save-all-on-exit)
          (kill-buffer (lispm-kit-app-instance-buffer app-r))
          (setq app-r nil)
          (let ((kept (with-temp-buffer (insert-file-contents revert-file) (read (current-buffer)))))
            (should (= (plist-get (plist-get kept :state) :count) 111))))
      (when (and app-p (buffer-live-p (lispm-kit-app-instance-buffer app-p)))
        (kill-buffer (lispm-kit-app-instance-buffer app-p)))
      (when (and app-v (buffer-live-p (lispm-kit-app-instance-buffer app-v)))
        (kill-buffer (lispm-kit-app-instance-buffer app-v)))
      (when (and app-k (buffer-live-p (lispm-kit-app-instance-buffer app-k)))
        (kill-buffer (lispm-kit-app-instance-buffer app-k)))
      (when (and app-r (buffer-live-p (lispm-kit-app-instance-buffer app-r)))
        (kill-buffer (lispm-kit-app-instance-buffer app-r)))
      (remhash 'lispm-pkg-adv-plist lispm-kit-app--registry)
      (remhash 'lispm-pkg-adv-vec lispm-kit-app--registry)
      (remhash 'lispm-pkg-adv-nilkey lispm-kit-app--registry)
      (remhash 'lispm-pkg-adv-revert lispm-kit-app--registry)
      (delete-directory tmp t))))

(ert-deftest lispm-package-codex-review-invariants ()
  "Cover monotonic reset selector, mutable strings, literal ~ entry, runtime exclusions, direct nil signal-set, and cleared defaults."
  (let* ((tmp (make-temp-file "lispm-pkg-cdx-" t))
         (str-file (expand-file-name "str.eld" tmp))
         (def-file (expand-file-name "def.eld" tmp))
         (app-str nil)
         (app-def nil))
    (unwind-protect
        (progn
          ;; 1. Monotonic signal versions on reset: selector updates to nil immediately.
          (let* ((st (lispm-ui-store '(:count 1)))
                 (sel (lispm-ui-store-select st :count #'identity)))
            (should (= (lispm-ui-signal-get sel) 1))
            (lispm-ui-store-reset st '(:other 2))
            (should (null (lispm-ui-signal-get sel))))
          ;; 2. Direct lispm-ui-signal-set of nil on an absent slice persists the key.
          (let ((st (lispm-ui-store '(:count 1))))
            (lispm-ui-signal-set (lispm-ui-store-signal st :accepted) nil)
            (let ((snap (lispm-ui-store-snapshot st)))
              (should (plist-member snap :accepted))
              (should (null (plist-get snap :accepted)))))
          ;; 3. In-place string mutation via aset inside dispatch persists on close.
          (with-temp-file str-file (insert "(:version 1 :state (:name \"abc\"))\n"))
          (lispm-kit-app-register
           'lispm-pkg-cdx-str 'lispm-ui-view-mode
           :title "Cdx Str"
           :state-file str-file
           :initial-state '(:name "xyz")
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-str (lispm-kit-app-launch 'lispm-pkg-cdx-str))
          (lispm-kit-app-dispatch app-str (lambda (s) (aset (plist-get s :name) 0 ?Z) s))
          (kill-buffer (lispm-kit-app-instance-buffer app-str))
          (setq app-str nil)
          (let ((saved (with-temp-buffer (insert-file-contents str-file) (read (current-buffer)))))
            (should (equal (plist-get (plist-get saved :state) :name) "Zbc")))
          ;; 4. Resetting an app with default (:enabled t :count 0) to (:count 1) persists :enabled nil.
          (lispm-kit-app-register
           'lispm-pkg-cdx-def 'lispm-ui-view-mode
           :title "Cdx Def"
           :state-file def-file
           :initial-state '(:enabled t :count 0)
           :default-route 'home
           :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
          (setq app-def (lispm-kit-app-launch 'lispm-pkg-cdx-def))
          (lispm-ui-store-reset (lispm-kit-app-instance-store app-def) '(:count 1))
          (kill-buffer (lispm-kit-app-instance-buffer app-def))
          (setq app-def nil)
          ;; Reopen: :enabled must remain nil (not resurrected to t).
          (setq app-def (lispm-kit-app-launch 'lispm-pkg-cdx-def))
          (should (null (plist-get (lispm-kit-app-state app-def) :enabled)))
          (should (= (plist-get (lispm-kit-app-state app-def) :count) 1))
          (kill-buffer (lispm-kit-app-instance-buffer app-def))
          (setq app-def nil)
          ;; 6. Non-initial slice added then reset leaves serialized baseline clean,
          ;;    long flat lists, hash-tables/records/bool-vectors/cycles serialize cleanly,
          ;;    and string slice keys keep eq identity across reset.
          (let* ((st (lispm-ui-store '(:count 1)))
                 (base (lispm-kit-app--serialize-state st)))
            (lispm-ui-store-set st :extra 99)
            (lispm-ui-store-reset st)
            (should (equal (lispm-kit-app--serialize-state st) base)))
          (let* ((long-list (number-sequence 1 4000))
                 (st (lispm-ui-store (list :nums long-list))))
            (should (stringp (lispm-kit-app--serialize-state st))))
          (let* ((ht (make-hash-table :test #'equal))
                 (rec (record 'demo-rec "a"))
                 (bv (make-bool-vector 4 nil))
                 (st (lispm-ui-store (list :ht ht :rec rec :bv bv)))
                 (base (lispm-kit-app--serialize-state st)))
            ;; Unchanged hash-table/record/bool-vector snapshot equals baseline.
            (should (equal (lispm-kit-app--serialize-state st) base))
            (puthash "k" 1 ht)
            (should-not (equal (lispm-kit-app--serialize-state st) base))
            (setq base (lispm-kit-app--serialize-state st))
            (should (equal (lispm-kit-app--serialize-state st) base))
            (aset rec 1 "b")
            (should-not (equal (lispm-kit-app--serialize-state st) base))
            (setq base (lispm-kit-app--serialize-state st))
            (aset bv 1 t)
            (should-not (equal (lispm-kit-app--serialize-state st) base)))
          ;; Circular list does not hang serialized baseline.
          (let* ((cyc (list 1 2))
                 (st (progn (setcdr (cdr cyc) cyc)
                            (lispm-ui-store (list :cyc cyc)))))
            (should (equal (lispm-kit-app--serialize-state st)
                           (lispm-kit-app--serialize-state st))))
          (let* ((skey (copy-sequence "str-key"))
                 (st (lispm-ui-store (list skey 10))))
            (lispm-ui-store-set st skey 20)
            (lispm-ui-store-reset st)
            (should (eql (lispm-ui-store-get st skey) 10)))
          ;; 7. Hash-table entry order, printer settings, failed nested dispatch,
          ;;    and relocated external runtime link rebasing.
          (let* ((ht (make-hash-table :test #'equal))
                 (st (lispm-ui-store (list :ht ht :text "a\nb" :num 0.123456789))))
            (puthash "a" 1 ht)
            (puthash "b" 2 ht)
            (let ((base (let ((print-escape-newlines t)
                              (float-output-format "%.2f"))
                          (lispm-kit-app--serialize-state st))))
              (clrhash ht)
              (puthash "b" 2 ht)
              (puthash "a" 1 ht)
              (should (equal base
                             (let ((print-escape-newlines nil)
                                   (float-output-format nil))
                               (lispm-kit-app--serialize-state st))))))
          (let ((fail-file (expand-file-name "fail-dispatch.eld" tmp))
                (app-fail nil))
            (unwind-protect
                (progn
                  (with-temp-file fail-file
                    (insert "(:version 1 :state (:settings (:theme light)))\n"))
                  (lispm-kit-app-register
                   'lispm-pkg-cdx-fail 'lispm-ui-view-mode
                   :title "Cdx Fail"
                   :state-file fail-file
                   :initial-state '(:settings (:theme light))
                   :default-route 'home
                   :routes `((home :label "Home" :render ,(lambda (_a _s _p) (insert "ok")))))
                  (setq app-fail (lispm-kit-app-launch 'lispm-pkg-cdx-fail))
                  (ignore-errors
                    (lispm-kit-app-dispatch
                     app-fail (lambda (s)
                                (plist-put (plist-get s :settings) :theme 'dark)
                                (error "abort"))))
                  (should (eq (plist-get (plist-get (lispm-kit-app-state app-fail) :settings) :theme)
                              'light))
                  (should-not (lispm-kit-app--state-modified-p app-fail)))
              (when (and app-fail (buffer-live-p (lispm-kit-app-instance-buffer app-fail)))
                (kill-buffer (lispm-kit-app-instance-buffer app-fail)))
              (remhash 'lispm-pkg-cdx-fail lispm-kit-app--registry)))
          (unless (eq system-type 'windows-nt)
            (let* ((rt (lispm-package-test--make-mock-runtime
                        (expand-file-name "rt-rebase" tmp) "31.1"))
                   (ext-share (expand-file-name "opt/share" tmp))
                   (entry (expand-file-name "rb-e.el" tmp)))
              (make-directory ext-share t)
              (make-directory (file-name-concat ext-share "~") t)
              (with-temp-file (expand-file-name "real.el" ext-share) (insert ";; real\n"))
              (with-temp-file (file-name-concat ext-share "~" "t.el") (insert ";; tilde\n"))
              (make-symbolic-link "../share/real.el"
                                  (expand-file-name "alias.el" ext-share))
              (make-symbolic-link "./~/t.el"
                                  (expand-file-name "tilde-alias.el" ext-share))
              (delete-directory (expand-file-name "Contents/Resources/lisp" rt) t)
              (make-symbolic-link ext-share (expand-file-name "Contents/Resources/lisp" rt))
              (with-temp-file entry (insert "(defun rb-e () (interactive) nil)\n"))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "RebaseApp" :bundle-id "org.example.rebase"
                               :entry rb-e :entry-file ,entry)
                             tmp)
                            :runtime rt :output-dir (expand-file-name "out-rb" tmp)
                            :sdk-dir lispm-package-test--repo
                            :sign nil :compile-launcher nil)))
                (delete-directory ext-share t)
                (should (equal (with-temp-buffer
                                 (insert-file-contents
                                  (expand-file-name "Contents/Resources/lisp/alias.el" built))
                                 (buffer-string))
                               ";; real\n"))
                (should (equal (with-temp-buffer
                                 (insert-file-contents
                                  (expand-file-name "Contents/Resources/lisp/tilde-alias.el" built))
                                 (buffer-string))
                               ";; tilde\n")))))
          ;; 5. Literal directory entry named "~" inside runtime stays inside staged-app,
          ;;    and external runtime dir containing output-dir does not recurse into staging.
          (unless (eq system-type 'windows-nt)
            (let* ((rt (lispm-package-test--make-mock-runtime
                        (expand-file-name "rt-tilde" tmp) "31.1"))
                   (tilde-dir (file-name-concat rt "Contents/Resources" "~"))
                   (proj (expand-file-name "proj-ext" tmp))
                   (proj-out (expand-file-name "dist" proj))
                   (entry (expand-file-name "cdx-e.el" tmp)))
              (make-directory tilde-dir t)
              (with-temp-file (file-name-concat tilde-dir "inside.txt") (insert "tilde-ok\n"))
              (make-directory proj t)
              (with-temp-file (expand-file-name "lib.el" proj) (insert ";; lib\n"))
              (make-symbolic-link proj (expand-file-name "Contents/Resources/site-ext" rt))
              (with-temp-file entry (insert "(defun cdx-e () (interactive) nil)\n"))
              (let ((built (lispm-package-build-macos
                            (lispm-package-make-spec
                             `(:name "CdxApp" :bundle-id "org.example.cdxapp"
                               :entry cdx-e :entry-file ,entry)
                             tmp)
                            :runtime rt :output-dir proj-out
                            :sdk-dir lispm-package-test--repo
                            :sign nil :compile-launcher nil)))
                (should (file-exists-p
                         (file-name-concat built "Contents/Resources" "~" "inside.txt")))
                (should (file-exists-p
                         (expand-file-name "Contents/Resources/site-ext/lib.el" built)))
                (should-not (file-exists-p
                             (expand-file-name "Contents/Resources/site-ext/dist" built)))))))
      (when (and app-str (buffer-live-p (lispm-kit-app-instance-buffer app-str)))
        (kill-buffer (lispm-kit-app-instance-buffer app-str)))
      (when (and app-def (buffer-live-p (lispm-kit-app-instance-buffer app-def)))
        (kill-buffer (lispm-kit-app-instance-buffer app-def)))
      (remhash 'lispm-pkg-cdx-str lispm-kit-app--registry)
      (remhash 'lispm-pkg-cdx-def lispm-kit-app--registry)
      (delete-directory tmp t))))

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

(provide 'lispm-package-test)
;;; lispm-package-test.el ends here
