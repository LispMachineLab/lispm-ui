;;; lispm-package-state-test.el --- App state and autosave tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the standalone app suite in test/lispm-package-test.el.

;;; Code:

(require 'lispm-package-test-support)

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

(provide 'lispm-package-state-test)
;;; lispm-package-state-test.el ends here
