;;; lispm-ui-interaction-test.el --- Input routing, focus and usability tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

(ert-deftest lispm-ui-test-gui-vs-keyboard-interception ()
  "GUI-initiated actions route prompts to LispM UI's alert, menu, form and
file dialogs, whereas native keyboard commands are not intercepted."
  (let ((lispm-ui-intercept-in-tests t)
        (lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
                  ((symbol-function 'lispm-ui-popup-graphic-p) (lambda () t))
                  ((symbol-function 'lispm-ui-alert)
                   (lambda (icon message buttons &optional _detail)
                     (push (list 'alert icon message) calls)
                     (nth 1 (seq-find (lambda (b) (eq (nth 2 b) 'default)) buttons))))
                  ((symbol-function 'lispm-ui-choose)
                   (lambda (choices &optional value _pos label)
                     (push (list 'choose label (mapcar #'car choices) value) calls)
                     (list (caar choices))))
                  ((symbol-function 'lispm-ui-choose-file)
                   (lambda (&rest args)
                     (push (cons 'file args) calls)
                     "/tmp/chosen"))
                  ((symbol-function 'lispm-ui-form-prompt)
                   (lambda (prompt &rest args)
                     (push (cl-list* 'form prompt args) calls)
                     (or (plist-get args :initial)
                         (plist-get args :default)
                         "typed-in-form"))))
          (lispm-ui-intercept-enable)
          ;; 1. GUI action (lispm-ui-in-gui-action = t) is intercepted:
          (let ((lispm-ui-in-gui-action t))
            (should (eq (y-or-n-p "Clear the console? ") t))
            (should (equal (car calls) '(alert caution "Clear the console?")))
            (should (equal (read-string "Model ID: " "gpt-5") "gpt-5"))
            (should (equal (car calls) '(form "Model ID: " :initial "gpt-5" :default nil)))
            (should (equal (read-passwd "API Key: ") "typed-in-form"))
            (should (equal (car calls) '(form "API Key: " :default nil :password t)))
            (should (= (read-number "Port: " 8080) 8080))
            (should (equal (completing-read "Source: " '("LispM" "Emacs") nil t) "LispM"))
            (should (equal (car calls) '(choose "Source" ("LispM" "Emacs") nil)))
            (should (equal (completing-read "Branch: " '("main" "dev") nil nil "feat") "feat"))
            (should (eq (car (car calls)) 'form))
            (should (equal (read-directory-name "Folder: " "/tmp/") "/tmp/chosen"))
            (should (equal (car calls) '(file :title "Folder" :directory "/tmp/" :predicate file-directory-p)))
            (should (equal (read-file-name "Save: " nil nil nil "~/Console.txt") "~/Console.txt"))
            (should (equal (car calls) '(form "Save" :initial "~/Console.txt" :default nil)))
            (should (equal (read-file-name "New file: " "/tmp/" nil nil nil) "/tmp/"))
            (should (equal (car calls) '(form "New file" :initial "/tmp/" :default nil)))
            (should (stringp (completing-read "Select project: " '("/tmp/" "... (choose a dir)") nil t)))
            (should (eq (car (car calls)) 'form))
            (should (plist-get (cddr (car calls)) :choose-directory)))
          ;; 2. Native keyboard operation (lispm-ui-in-gui-action = nil, key event) is NOT intercepted:
          (setq calls nil)
          (let ((lispm-ui-in-gui-action nil)
                (lispm-ui--command-from-mouse nil)
                (last-input-event ?x)
                (last-command-event ?x))
            (should-not (lispm-ui-gui-action-p))
            ;; Field echo runs for keyboard, skipped for GUI:
            (let ((lispm-ui-in-gui-action t))
              (should (lispm-ui-gui-action-p)))))
      (lispm-ui-intercept-disable))))

(ert-deftest lispm-ui-test-review-regressions ()
  "Verify fixes for keymap isolation, 2-button alert widening, `read-passwd'
confirm, `completing-read' `require-match', `~'-prefixed filenames, and
>=200 character text fields."
  ;; 1. 2-button alert without apart button widens when right buttons would cross x=16:
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette)))
    (cl-letf (((symbol-function 'lispm-ui-push-button-width)
               (lambda (label) (+ 24 (* 6 (length label))))))
      (let* ((buttons (list (list (make-string 30 ?A) 'cancel 'cancel)
                            (list (make-string 30 ?B) 'ok 'default)))
             (layout (lispm-ui-alert-layout "Short" nil buttons)))
        (should (> (plist-get layout :width) lispm-ui-alert-width))
        (dolist (btn (plist-get layout :buttons))
          (should (>= (nth 3 btn) 16))))))
  ;; 2. Literal `~foo' filename in file-dialog is not home-expanded:
  (let ((tmp (make-temp-file "lispm-ui-tilde-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "./~notes.txt" tmp)
            (insert "hi"))
          (let* ((items (lispm-ui-file-dialog--read tmp nil))
                 (item (seq-find (lambda (it) (equal (car it) "~notes.txt")) items)))
            (should item)
            (should (equal (nth 1 item) (expand-file-name "./~notes.txt" tmp)))))
      (delete-directory tmp t)))
  ;; 3. Text field with >= 200 chars preserves trailing space so right border aligns:
  (let* ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
         (long-val (make-string 220 ?x))
         (buffer (cl-letf (((symbol-function 'widget-image-find)
                            (lambda (image) (and (eq (car-safe image) 'image) image))))
                   (lispm-ui-form "Long" `((path :type text :label "Path" :value ,long-val))))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((widget (alist-get 'path lispm-ui-form--widgets)))
            (should (< (widget-field-text-end widget) (widget-field-end widget)))))
      (kill-buffer buffer)))
  ;; 4. `read-passwd' with `confirm' prompts twice and checks equality:
  (let ((prompts nil))
    (cl-letf (((symbol-function 'lispm-ui-gui-action-p) (lambda () t))
              ((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
              ((symbol-function 'lispm-ui-form-prompt)
               (lambda (prompt &rest args)
                 (push prompt prompts)
                 (if (plist-get args :validate)
                     (progn
                       (should (stringp (funcall (plist-get args :validate) "wrong")))
                       (should-not (funcall (plist-get args :validate) "secret"))
                       "secret")
                   "secret"))))
      (should (equal (lispm-ui--intercept-read-passwd #'ignore "Password: " t) "secret"))
      (should (= (length prompts) 2)))))

(ert-deftest lispm-ui-test-lisper-compliance-regressions ()
  "Verify `lispm-ui-form-prompt' submission under mocked `recursive-edit'."
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (opened-buffer nil))
    (cl-letf (((symbol-function 'widget-image-find)
               (lambda (image) (and (eq (car-safe image) 'image) image)))
              (lispm-ui-form-modal-show-function
               (lambda (buffer) (setq opened-buffer buffer) nil))
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (with-current-buffer opened-buffer
                   (lispm-ui-form-submit)))))
      (should (equal (lispm-ui-form-prompt "Name:" :default "Alice") "Alice")))))

(ert-deftest lispm-ui-test-form-initial-selection ()
  "Submitted suggestions remain intact until the first replacement keystroke."
  (save-window-excursion
    (let ((lispm-ui-form-modal-show-function
           (lambda (buffer) (switch-to-buffer buffer) nil))
          (lispm-ui-form-prompt-function nil)
          (lispm-ui-current-palette nil)
          (transient-mark-mode t)
          (delete-selection-mode nil)
          (suggestion "未命名文件夹")
          (typing nil)
          (select nil))
      (cl-letf (((symbol-function 'recursive-edit)
                 (lambda ()
                   (should-not lispm-ui-form-select-initial)
                   (should (eq select (and (use-region-p) t)))
                   (when typing (execute-kbd-macro "Hi"))
                   (lispm-ui-form-submit))))
        (cl-flet ((read-name ()
                    (let ((lispm-ui-form-select-initial select))
                      (lispm-ui-form-prompt "Name:" :initial suggestion))))
          (should (equal (read-name) suggestion))
          (setq select t)
          (should (equal (read-name) suggestion))
          (setq typing t)
          (should (equal (read-name) "Hi")))))))

(ert-deftest lispm-ui-test-form-modal-sibling-focus ()
  "Block sibling switches before queued input and during idle redisplay.
Nested prompts and unrelated top-level frames keep their own input."
  (let* ((buffer (generate-new-buffer " *modal-focus*"))
         (lispm-ui-current-palette nil)
         (post-command-hook nil)
         (window-selection-change-functions nil)
         (delete-frame-functions nil)
         (depth 0)
         (selected 'finder)
         (visible t)
         (minibuffer nil)
         (cleaned nil)
         (lispm-ui-form-modal-show-function
          (lambda (_buffer)
            (setq selected 'form)
            (lambda ()
              (setq selected 'finder cleaned t)
              (run-hooks 'post-command-hook)))))
    (cl-letf (((symbol-function 'selected-frame) (lambda () selected))
              ((symbol-function 'recursion-depth) (lambda () depth))
              ((symbol-function 'frame-live-p) #'identity)
              ((symbol-function 'frame-visible-p) (lambda (_) visible))
              ((symbol-function 'frame-parent)
               (lambda (frame)
                 (pcase frame
                   ('control 'form)
                   ('form 'decoration)
                   ((or 'finder 'stickies 'decoration 'chooser) 'screen))))
              ((symbol-function 'frame-ancestor-p)
               (lambda (parent child) (and (eq parent 'form) (eq child 'control))))
              ((symbol-function 'active-minibuffer-window) (lambda () minibuffer))
              ((symbol-function 'raise-frame) #'ignore)
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (frame) (setq selected frame)))
              ((symbol-function 'frame-root-window) #'ignore)
              ((symbol-function 'lispm-ui-form--first-field) #'ignore)
              ((symbol-function 'lispm-ui-form--keep-point) #'ignore)
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (setq depth 1)
                 ;; No redisplay or idle time between a switch and typing.
                 (let ((overriding-local-map (make-sparse-keymap))
                       (typed-in nil))
                   (define-key overriding-local-map [f24]
                               (lambda () (interactive) (setq selected 'stickies)))
                   (define-key overriding-local-map [?Z]
                               (lambda () (interactive) (setq typed-in selected)))
                   (save-current-buffer (execute-kbd-macro [f24 ?Z]))
                   (should (eq typed-in 'form)))
                 (dolist (target '(finder stickies screen))
                   (setq selected target)
                   (run-hooks 'post-command-hook)
                   (should (eq selected 'form)))
                 (setq selected 'stickies)
                 (run-hook-with-args 'window-selection-change-functions 'stickies)
                 (should (eq selected 'form))
                 ;; The chooser may redisplay while opening its frame, before
                 ;; entering its nested command loop.
                 (cl-letf (((symbol-function 'lispm-ui-choose-file)
                            (lambda (&rest _)
                              (setq selected 'chooser)
                              (run-hook-with-args 'window-selection-change-functions 'chooser)
                              (should (eq selected 'chooser))
                              temporary-file-directory)))
                   (lispm-ui-form--prompt-choose-dir "Choose" temporary-file-directory)
                   (should (eq selected 'form)))
                 (dolist (target '(editor control))
                   (setq selected target)
                   (run-hooks 'post-command-hook)
                   (should (eq selected target)))
                 (setq selected 'nested depth 2)
                 (run-hooks 'post-command-hook)
                 (should (eq selected 'nested))
                 (setq selected 'finder depth 1 minibuffer t)
                 (run-hooks 'post-command-hook)
                 (should (eq selected 'finder))
                 (setq minibuffer nil visible nil)
                 (run-hooks 'post-command-hook)
                 (should (eq selected 'finder))
                 (setq visible t)
                 (throw 'abort 'cancelled))))
      (should (eq (catch 'abort (lispm-ui-form--run-modal-buffer buffer)) 'cancelled))
      (should cleaned)
      (should (eq selected 'finder))
      (should-not (buffer-live-p buffer))
      (should-not post-command-hook)
      (should-not window-selection-change-functions)
      (should-not delete-frame-functions))))

;;;; Usability audit regressions (v0.14.2)

(ert-deftest lispm-ui-test-completing-read-over-60-delegates ()
  "Candidate sets larger than 60 delegate to `orig-fn' rather than opening a
blind form prompt with `:choices nil', while empty optional completion
still opens `lispm-ui-form-prompt'."
  (let ((many (mapcar (lambda (i) (format "cand-%03d" i)) (number-sequence 1 75)))
        (orig-calls nil)
        (form-calls nil))
    (cl-letf (((symbol-function 'lispm-ui-gui-action-p) (lambda () t))
              ((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
              ((symbol-function 'lispm-ui-form-prompt)
               (lambda (prompt &rest args)
                 (push (cons prompt args) form-calls)
                 "from-form")))
      (let ((orig (lambda (prompt collection &rest rest)
                    (push (list prompt (length collection) rest) orig-calls)
                    "from-orig")))
        (should (equal (lispm-ui--intercept-completing-read
                        orig "Pick: " many nil t)
                       "from-orig"))
        (should (= (length orig-calls) 1))
        (should-not form-calls)
        (should (equal (lispm-ui--intercept-completing-read
                        orig "Pick optional: " many nil nil)
                       "from-orig"))
        (should (= (length orig-calls) 2))
        (should-not form-calls)
        (should (equal (lispm-ui--intercept-completing-read
                        orig "Free input: " nil nil nil)
                       "from-form"))
        (should (= (length form-calls) 1))
        (should (equal (lispm-ui--intercept-completing-read
                        orig "Dynamic required: " nil nil t)
                       "from-orig"))
        (should (= (length orig-calls) 3))))))

(ert-deftest lispm-ui-test-form-modified-and-escape ()
  "Verify `lispm-ui-form-modified-p', Evil insert escape, modified discard
confirmation, unmodified immediate cancel, and nested recursion guard."
  (let* ((cancelled 0)
         (confirmed-prompts nil)
         (confirm-answer nil)
         (normal-called 0)
         (buf (lispm-ui-form "Edit"
                             '((name :type text :label "Name" :value "ada")
                               (note :type status :value "ready"))
                             :on-cancel (lambda () (cl-incf cancelled)))))
    (unwind-protect
        (with-current-buffer buf
          (should-not (lispm-ui-form-modified-p))
          ;; Updating a non-editable status field does not mark form modified:
          (lispm-ui-form-set 'note "updated")
          (should-not (lispm-ui-form-modified-p))
          ;; Evil insert state transitions to normal state without cancelling:
          (setq-local evil-local-mode t
                      evil-state 'insert)
          (cl-letf (((symbol-function 'evil-normal-state)
                     (lambda (&optional _)
                       (cl-incf normal-called)
                       (setq-local evil-state 'normal))))
            (lispm-ui-form-escape)
            (should (= normal-called 1))
            (should (eq evil-state 'normal))
            (should (= cancelled 0))
            (should (buffer-live-p buf)))
          (setq-local evil-local-mode nil)
          ;; Modifying an editable field marks the form modified:
          (lispm-ui-form-set 'name "grace")
          (should (lispm-ui-form-modified-p))
          (cl-letf (((symbol-function 'lispm-ui-confirm)
                     (lambda (q &rest _)
                       (push q confirmed-prompts)
                       confirm-answer)))
            (let ((noninteractive nil))
              ;; Declining confirmation preserves the form:
              (setq confirm-answer nil)
              (lispm-ui-form-escape)
              (should (= (length confirmed-prompts) 1))
              (should (= cancelled 0))
              (should (buffer-live-p buf))
              ;; Restoring initial value clears modified state; escape cancels without prompt:
              (lispm-ui-form-set 'name "ada")
              (should-not (lispm-ui-form-modified-p))
              ;; Re-modify and confirm discard -> cancels:
              (lispm-ui-form-set 'name " hopper ")
              (should (lispm-ui-form-modified-p))
              (setq confirm-answer t)
              (lispm-ui-form-escape)
              (should (= (length confirmed-prompts) 2))
              (should (= cancelled 1)))))
      (when (buffer-live-p buf)
        (kill-buffer buf))))
  ;; Unmodified form cancels immediately without prompting in interactive mode:
  (let* ((cancelled 0)
         (prompted nil)
         (buf (lispm-ui-form "Clean"
                             '((name :type text :label "Name" :value "ada"))
                             :on-cancel (lambda () (cl-incf cancelled)))))
    (unwind-protect
        (with-current-buffer buf
          (cl-letf (((symbol-function 'lispm-ui-confirm)
                     (lambda (&rest _) (setq prompted t) t)))
            (let ((noninteractive nil))
              (lispm-ui-form-escape)
              (should-not prompted)
              (should (= cancelled 1)))))
      (when (buffer-live-p buf)
        (kill-buffer buf))))
  ;; Nested recursion-depth guard signals user-error instead of swallowing:
  (let ((done nil)
        (exiter (lispm-ui-form--make-modal-exiter 0 (lambda (ok val) (setq done (cons ok val))))))
    (cl-letf (((symbol-function 'recursion-depth) (lambda () 2)))
      (should-error (funcall exiter t '((a . "1"))) :type 'user-error)
      (should-not done))))

(ert-deftest lispm-ui-test-file-dialog-clipboard-and-path ()
  "Verify `lispm-ui-file-dialog' navigates to pasted file/folder paths and
go-to-path input."
  (lispm-ui-test--with-pictures
    (let ((sub (expand-file-name "albums" folder))
          (cover (expand-file-name "albums/cover.png" folder)))
      (lispm-ui-test--with-file-dialog-keys
        ;; C-y pastes a file path, navigates to its parent folder, and selects it:
        (let ((kill-ring nil))
          (kill-new cover)
          (let ((unread-command-events '(?\C-y return)))
            (should (equal (lispm-ui-file-dialog :directory folder :predicate picture-p)
                           cover))))
        ;; M-v pastes a directory path when not already there, then Return selects first item:
        (let ((kill-ring nil))
          (kill-new sub)
          (let ((unread-command-events '(?\M-v return)))
            (should (equal (lispm-ui-file-dialog :directory folder :predicate picture-p)
                           cover))))
        ;; `/' prompts for path via `read-file-name' and navigates cleanly:
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (_prompt dir &rest _)
                     (should (equal dir (expand-file-name "/")))
                     cover)))
          (let ((unread-command-events '(?/ return)))
            (should (equal (lispm-ui-file-dialog :directory folder :predicate picture-p)
                           cover))))))))

(ert-deftest lispm-ui-test-tty-p-svg-guard ()
  "Verify `lispm-ui-tty-p' returns t in interactive graphic Emacs lacking SVG,
nil when SVG is available, and nil in batch mode regardless of SVG."
  ;; Batch mode always returns nil even when `display-graphic-p' is t and SVG is missing:
  (let ((noninteractive t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'image-type-available-p) (lambda (_type) nil)))
      (should-not (lispm-ui-tty-p))))
  ;; Interactive graphic Emacs without `librsvg' falls back to text rendering:
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'image-type-available-p) (lambda (_type) nil)))
      (should (lispm-ui-tty-p))
      (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette)))
        (should-not (lispm-ui-popup-graphic-p))))
    ;; Interactive graphic Emacs WITH `librsvg' uses graphic rendering:
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'image-type-available-p) (lambda (type) (eq type 'svg))))
      (should-not (lispm-ui-tty-p)))
    ;; Interactive TTY Emacs returns t:
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
              ((symbol-function 'image-type-available-p) (lambda (_type) t)))
      (should (lispm-ui-tty-p)))))

(defvar corfu-mode nil)
(defvar corfu-auto t)

(ert-deftest lispm-ui-test-form-disables-completion-popups-and-focuses-submit ()
  "Verify `lispm-ui-form-mode' suppresses `corfu-mode' (even when turned on
from `after-change-major-mode-hook' by `global-corfu-mode') and clears
`completion-at-point-functions', and `lispm-ui-form-focus-submit' places
point on the default submit button."
  (let* ((corfu-mode nil)
         (corfu-auto t)
         (completion-at-point-functions (list #'ignore))
         (submitted nil)
         (global-on (lambda ()
                      (setq-local corfu-mode t))))
    (add-hook 'after-change-major-mode-hook global-on)
    (unwind-protect
        (cl-letf (((symbol-function 'corfu-mode)
                   (lambda (&optional arg)
                     (setq-local corfu-mode (not (and (numberp arg) (< arg 0)))))))
          (let ((buf (lispm-ui-form
                      "Choose Project"
                      '((project :type choice :label "Project"
                                 :value "~/agents/"
                                 :choices (("~/agents/" . "agents (~/agents/)"))))
                      :on-submit (lambda (vals) (setq submitted vals)))))
            (unwind-protect
                (with-current-buffer buf
                  (should-not corfu-mode)
                  (should-not corfu-auto)
                  (should-not completion-at-point-functions)
                  (lispm-ui-form-focus-submit)
                  (widget-button-press (point))
                  (should (equal submitted '((project . "~/agents/")))))
              (when (buffer-live-p buf)
                (kill-buffer buf)))))
      (remove-hook 'after-change-major-mode-hook global-on))))

(ert-deftest lispm-ui-test-file-dialog-directory-only-selection-and-go-to-folder ()
  "In directory-only mode, Up above row 0 deselects to target the current
folder, jumping to a folder via `/' or paste leaves no child subfolder
selected so Return chooses that folder itself, and Shortcuts offers Go to Folder."
  (lispm-ui-test--with-pictures
    (let ((sub (file-name-as-directory (expand-file-name "albums" folder)))
          (root (file-name-as-directory (expand-file-name folder))))
      (make-directory (expand-file-name "nested" sub) t)
      (lispm-ui-test--with-file-dialog-keys
        ;; Up above row 0 deselects `albums' so Return chooses `folder' itself;
        ;; Down re-selects `albums'.
        (let ((unread-command-events '(?\C-p return)))
          (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                         root)))
        (let ((unread-command-events '(?\C-p ?\C-n return)))
          (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                         sub)))
        ;; `/' jumps to `sub' (which itself contains `nested') and Return chooses `sub' itself.
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (_prompt dir &rest _)
                     (should (equal dir (expand-file-name "/")))
                     sub)))
          (let ((unread-command-events '(?/ return)))
            (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                           sub))))
        ;; Pasting `sub' in directory-only mode also targets `sub' itself on Return.
        (let ((kill-ring nil))
          (kill-new sub)
          (let ((unread-command-events '(?\C-y return)))
            (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                           sub))))
        ;; Shortcuts menu includes Go to Folder with `/' key hint.
        (let ((items (lispm-ui-file-dialog--place-items)))
          (should (seq-some (lambda (it)
                              (and (listp it)
                                   (eq (plist-get it :value) 'prompt)
                                   (equal (plist-get it :key) "/")))
                            items)))))))

(ert-deftest lispm-ui-test-file-dialog-windows-places ()
  "On Windows, `lispm-ui-file-dialog--places' resolves folders under USERPROFILE."
  (let ((profile (make-temp-file "lispm-ui-win-profile-" t)))
    (unwind-protect
        (progn
          (dolist (sub '("Desktop" "Documents" "Downloads" "Pictures"))
            (make-directory (expand-file-name sub profile) t))
          (let* ((system-type 'windows-nt)
                 (process-environment (cons (concat "USERPROFILE=" profile)
                                            process-environment))
                 (places (lispm-ui-file-dialog--places))
                 (dirs (mapcar #'cdr places))
                 (root (file-name-as-directory profile)))
            (should (member root dirs))
            (should (member (concat root "Desktop/") dirs))
            (should (member (concat root "Documents/") dirs))
            (should (member (concat root "Downloads/") dirs))
            (should (member (concat root "Pictures/") dirs))))
      (delete-directory profile t))))

(ert-deftest lispm-ui-test-menu-super-key-w32 ()
  "On `w32', `lispm-ui-menu--super-key-p' requires a Windows/Apps key mapped to Super."
  (let ((window-system 'w32))
    (cl-progv '(w32-lwindow-modifier w32-pass-lwindow-to-system
                w32-rwindow-modifier w32-pass-rwindow-to-system
                w32-apps-modifier w32-pass-apps-to-system)
        '(nil t nil t nil t)
      (should-not (lispm-ui-menu--super-key-p)))
    (cl-progv '(w32-lwindow-modifier w32-pass-lwindow-to-system
                w32-rwindow-modifier w32-pass-rwindow-to-system
                w32-apps-modifier w32-pass-apps-to-system)
        '(super t nil t nil t)
      (should-not (lispm-ui-menu--super-key-p)))
    (cl-progv '(w32-lwindow-modifier w32-pass-lwindow-to-system
                w32-rwindow-modifier w32-pass-rwindow-to-system
                w32-apps-modifier w32-pass-apps-to-system)
        '(super nil nil t nil t)
      (should (lispm-ui-menu--super-key-p)))
    (cl-progv '(w32-lwindow-modifier w32-pass-lwindow-to-system
                w32-rwindow-modifier w32-pass-rwindow-to-system
                w32-apps-modifier w32-pass-apps-to-system)
        '(nil t nil t super nil)
      (should (lispm-ui-menu--super-key-p)))))

(provide 'lispm-ui-interaction-test)
;;; lispm-ui-interaction-test.el ends here
