;;; lispm-package-relocation-test.el --- Relocation, links and state persistence tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the standalone app suite in test/lispm-package-test.el.

;;; Code:

(require 'lispm-package-test-support)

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

(provide 'lispm-package-relocation-test)
;;; lispm-package-relocation-test.el ends here
