;;; lispm-ui-frp-test.el --- Signals and reactive updates tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-frp

(ert-deftest lispm-ui-test-frp-signals-and-glitch-free-batch ()
  "Source and derived signals form a glitch-free topological DAG: a diamond
dependency updates once per transaction, effects run after the batch
commits, and disposed effects stop firing."
  (let* ((a (lispm-ui-signal 1))
         (b (lispm-ui-signal-map (lambda (x) (* x 2)) a))
         (c (lispm-ui-signal-map (lambda (x) (+ x 10)) a))
         (computes 0)
         (d (lispm-ui-signal-combine
             (lambda (bv cv)
               (setq computes (1+ computes))
               (+ bv cv))
             (list b c)))
         (observed nil)
         (eff (lispm-ui-effect d (lambda (dv) (push dv observed)))))
    (should (lispm-ui-signal-source-p a))
    (should (lispm-ui-signal-derived-p d))
    (should (= (lispm-ui-signal-get d) 13))
    (should (= computes 1))
    ;; Updating source `a' propagates through `b' and `c' to `d' once (no glitch):
    (lispm-ui-signal-set a 5)
    (should (= (lispm-ui-signal-get d) 25))
    (should (= computes 2))
    (should (equal observed '(25)))
    ;; Multiple updates in a batch trigger downstream computation and effect once:
    (lispm-ui-frp-batch
      (lispm-ui-signal-set a 2)
      (lispm-ui-signal-update a #'+ 8))
    (should (= (lispm-ui-signal-get d) 40))
    (should (= computes 3))
    (should (equal observed '(40 25)))
    ;; Disposing effect prevents further invocations:
    (lispm-ui-effect-dispose eff)
    (lispm-ui-signal-set a 3)
    (should (= (lispm-ui-signal-get d) 19))
    (should (equal observed '(40 25)))
    ;; Setting a derived signal signals `lispm-ui-frp-error':
    (should-error (lispm-ui-signal-set d 0) :type 'lispm-ui-frp-error)))

(defvar lispm-ui-test--watched-var 'alpha)

(ert-deftest lispm-ui-test-frp-select-watch-look-and-list-derive ()
  "Selector lenses, variable watchers, `lispm-ui-look-signal', and
`lispm-ui-list-derive' propagate deterministically without mutating inputs."
  (let* ((state (lispm-ui-signal '(:theme dracula :count 1)))
         (theme-sig (lispm-ui-signal-select :theme state #'eq))
         (theme-hits 0)
         (eff (lispm-ui-effect theme-sig (lambda (_) (setq theme-hits (1+ theme-hits))))))
    (should (eq (lispm-ui-signal-get theme-sig) 'dracula))
    ;; Updating an unrelated key in state does not fire `theme-sig' observers:
    (lispm-ui-signal-set state '(:theme dracula :count 2))
    (should (= theme-hits 0))
    (lispm-ui-signal-set state '(:theme platinum :count 2))
    (should (eq (lispm-ui-signal-get theme-sig) 'platinum))
    (should (= theme-hits 1))
    ;; Alist representation (including leading nil elements and missing keys):
    (lispm-ui-signal-set state '(nil (:theme . win3) (:count . 3)))
    (should (eq (lispm-ui-signal-get theme-sig) 'win3))
    (should-not (lispm-ui-signal-get (lispm-ui-signal-select :missing state)))
    (lispm-ui-effect-dispose eff))
  ;; Variable watcher bridge (supplied source, setq, effect reads updated var, unwatch):
  (setq-default lispm-ui-test--watched-var 'alpha)
  (let* ((supplied (lispm-ui-signal 'init #'eq))
         (var-sig (lispm-ui-signal-watch-variable 'lispm-ui-test--watched-var supplied #'eq))
         (observed nil)
         (eff (lispm-ui-effect
               var-sig
               (lambda (v)
                 ;; Witness that the variable binding itself already holds V when effect runs:
                 (push (cons v (default-value 'lispm-ui-test--watched-var)) observed)))))
    (unwind-protect
        (progn
          (should (eq var-sig supplied))
          (should (eq (lispm-ui-signal-get var-sig) 'alpha))
          (setq lispm-ui-test--watched-var 'beta)
          (should (eq (lispm-ui-signal-get var-sig) 'beta))
          (should (equal observed '((beta . beta))))
          ;; Dynamic `let' + inner `setq' restores signal on `unlet':
          (let ((lispm-ui-test--watched-var 'temp))
            (should (eq (lispm-ui-signal-get var-sig) 'temp))
            (setq lispm-ui-test--watched-var 'inner)
            (should (eq (lispm-ui-signal-get var-sig) 'inner)))
          (should (eq lispm-ui-test--watched-var 'beta))
          (should (eq (lispm-ui-signal-get var-sig) 'beta))
          ;; `set-default' in a buffer with a local binding does not clobber the local binding:
          (with-temp-buffer
            (setq-local lispm-ui-test--watched-var 'local-val)
            (setq-default lispm-ui-test--watched-var 'global-val)
            (should (eq lispm-ui-test--watched-var 'local-val))
            (should (eq (default-value 'lispm-ui-test--watched-var) 'global-val))
            (should (eq (lispm-ui-signal-get var-sig) 'global-val)))
          (lispm-ui-signal-unwatch-variable 'lispm-ui-test--watched-var)
          (setq lispm-ui-test--watched-var 'gamma)
          (should (eq (lispm-ui-signal-get var-sig) 'global-val)))
      (lispm-ui-effect-dispose eff)
      (lispm-ui-signal-unwatch-variable 'lispm-ui-test--watched-var)))
  ;; Look signal updates via `lispm-ui-look-set':
  (let ((saved-look lispm-ui-look))
    (unwind-protect
        (progn
          (lispm-ui-look-set 'win3)
          (should (eq lispm-ui-look 'win3))
          (should (eq (lispm-ui-signal-get lispm-ui-look-signal) 'win3)))
      (lispm-ui-look-set saved-look)))
  ;; Relational list derivation (filter + non-destructive sort + projection):
  (let* ((raw-list (list '(:id b :score 20) '(:id a :score 10) '(:id c :score 30)))
         (items-sig (lispm-ui-signal raw-list))
         (filter-sig (lispm-ui-signal 15))
         (sort-sig (lispm-ui-signal 'desc))
         (rows-sig (lispm-ui-list-derive
                    items-sig
                    :filter-signal filter-sig
                    :sort-signal sort-sig
                    :predicate (lambda (item min-score)
                                 (>= (plist-get item :score) min-score))
                    :comparator (lambda (x y dir)
                                  (if (eq dir 'desc)
                                      (> (plist-get x :score) (plist-get y :score))
                                    (< (plist-get x :score) (plist-get y :score))))
                    :projector (lambda (item) (plist-get item :id)))))
    (should (equal (lispm-ui-signal-get rows-sig) '(c b)))
    ;; Original caller list is never mutated in place:
    (should (equal (mapcar (lambda (x) (plist-get x :id)) raw-list) '(b a c)))
    (lispm-ui-frp-batch
      (lispm-ui-signal-set filter-sig nil)
      (lispm-ui-signal-set sort-sig 'asc))
    (should (equal (lispm-ui-signal-get rows-sig) '(a b c)))
    ;; Even when filter-sig is nil, sorting must not mutate raw-list:
    (should (equal (mapcar (lambda (x) (plist-get x :id)) raw-list) '(b a c)))))

(ert-deftest lispm-ui-test-frp-streams-and-combinators ()
  "Event streams support `map', `filter', `merge', `fold', and time-windowed
`buffer-within' accumulation."
  (let* ((s1 (lispm-ui-stream))
         (s2 (lispm-ui-stream))
         (merged (lispm-ui-stream-merge
                  (lispm-ui-stream-map (lambda (x) (* x 10))
                                       (lispm-ui-stream-filter #'cl-evenp s1))
                  s2))
         (sum-sig (lispm-ui-stream-fold #'+ 0 merged))
         (clock 100.0)
         (typed-stream (lispm-ui-stream))
         (typed-sig (lispm-ui-stream-buffer-within
                     1.0 (lambda (acc ch) (concat acc (char-to-string ch)))
                     "" typed-stream (lambda () clock))))
    (dolist (x '(1 2 3 4))
      (lispm-ui-stream-emit s1 x))
    (lispm-ui-stream-emit s2 5)
    (should (= (lispm-ui-signal-get sum-sig) 65))
    ;; Time-windowed type-select accumulation:
    (lispm-ui-stream-emit typed-stream ?a)
    (setq clock 100.4)
    (lispm-ui-stream-emit typed-stream ?d)
    (setq clock 100.8)
    (lispm-ui-stream-emit typed-stream ?a)
    (should (equal (lispm-ui-signal-get typed-sig) "ada"))
    ;; After > 1.0s pause, buffer resets:
    (setq clock 102.5)
    (lispm-ui-stream-emit typed-stream ?b)
    (should (equal (lispm-ui-signal-get typed-sig) "b"))))

(ert-deftest lispm-ui-test-frp-form-and-modal-step ()
  "Forms expose per-field reactive signals and derived all-values signals;
alert and hold modal state machines transition purely."
  (let ((buffer (lispm-ui-form "Reactive"
                               '((host :type text :label "Host" :value "localhost")
                                 (port :type text :label "Port" :value "8080")))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((host-sig (lispm-ui-form-signal 'host))
                (seen nil))
            (should (lispm-ui-signal-p host-sig))
            (lispm-ui-effect lispm-ui-form--all-values-signal
                             (lambda (vals) (push (alist-get 'host vals) seen)))
            (lispm-ui-form-set 'host "lispm.org" 'port "9000")
            (should (equal (lispm-ui-signal-get host-sig) "lispm.org"))
            (should (equal seen '("lispm.org")))))
      (kill-buffer buffer)))
    ;; Pure alert step verification without popup frames:
  (let* ((buttons '(("Cancel" cancel cancel) ("OK" ok default)))
         (s0 (lispm-ui-alert--make-state))
         (s1 (car (lispm-ui-alert--step s0 'tab buttons 'ok 'cancel #'ignore)))
         (s2 (car (lispm-ui-alert--step s1 'tab buttons 'ok 'cancel #'ignore)))
         (act (cdr (lispm-ui-alert--step s2 ?\s buttons 'ok 'cancel #'ignore))))
    (should (eq (lispm-ui-alert--state-focused s1) 'cancel))
    (should (eq (lispm-ui-alert--state-focused s2) 'ok))
    (should (equal act '((:flash-press ok))))))

(ert-deftest lispm-ui-test-frp-codex-review-regressions ()
  "Regression tests for Codex review findings:
1. Macro hygiene of `lispm-ui-frp-batch' (no variable capture of `outer').
2. Mid-batch pull (`lispm-ui-signal-get') on a derived signal still runs effects at commit.
3. Aborted batch recovers graph state without orphaning dirty derived signals.
4. Form derived `all-values' signal normalizes password vs text fields across buffers.
5. Form `:on-change' batches initiating field change and dependent field updates."
  ;; 1. Macro hygiene (`outer' is not captured)
  (let ((outer 'caller-value))
    (should (eq (lispm-ui-frp-batch outer) 'caller-value)))
  ;; 1b. Re-entrant `signal-set' inside an effect maintains topological ordering
  (let* ((s1 (lispm-ui-signal 1))
         (s2 (lispm-ui-signal 10))
         (d2 (lispm-ui-signal-map (lambda (x) (* x 2)) s2))
         (trace nil))
    (lispm-ui-effect s1 (lambda (v)
                          (push (list 'eff1 v) trace)
                          (when (= v 2)
                            (lispm-ui-signal-set s2 20))))
    (lispm-ui-effect (list s1 d2)
                     (lambda (v1 v2)
                       (push (list 'eff2 v1 v2) trace)))
    (lispm-ui-signal-set s1 2)
    ;; When eff1 sets s2=20, d2 (40) is recomputed before eff2 runs!
    (should (equal (nreverse trace) '((eff1 2) (eff2 2 40)))))
  ;; 2. Mid-batch pull still triggers effects
  (let* ((src (lispm-ui-signal 1))
         (derived (lispm-ui-signal-map (lambda (x) (* x 10)) src))
         (seen nil))
    (lispm-ui-effect derived (lambda (v) (push v seen)))
    (lispm-ui-frp-batch
      (lispm-ui-signal-set src 2)
      (should (= (lispm-ui-signal-get derived) 20)))
    (should (equal seen '(20)))
    ;; 3. Aborted batch recovers graph state
    (ignore-errors
      (lispm-ui-frp-batch
        (lispm-ui-signal-set src 3)
        (error "Abort mid-batch")))
    (lispm-ui-signal-set src 4)
    (should (= (lispm-ui-signal-get derived) 40))
    (should (equal (car seen) 40)))
  ;; 4 & 5. Form cross-buffer normalization and batched `:on-change'
  (let ((buffer nil)
        (snapshots nil))
    (setq buffer
          (lispm-ui-form
           "CodexForm"
           (list (list 'user :type 'text :label "User" :value "alice"
                       :on-change (lambda (v)
                                    (lispm-ui-form-set 'mirror (upcase (or v "")))))
                 (list 'mirror :type 'text :label "Mirror" :value "ALICE")
                 (list 'secret :type 'password :label "Secret" :value "  keep-spaces  "))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (lispm-ui-effect lispm-ui-form--all-values-signal
                             (lambda (vals) (push vals snapshots)))
            (lispm-ui-form--changed 'user "bob"))
          ;; `:on-change' updated `mirror' inside the same batch as `user':
          ;; only one committed snapshot should have been emitted, with both updated.
          (should (= (length snapshots) 1))
          (should (equal (alist-get 'user (car snapshots)) "bob"))
          (should (equal (alist-get 'mirror (car snapshots)) "BOB"))
          ;; Updating password inside a batch that commits outside the form buffer
          ;; still preserves leading/trailing spaces on the password field:
          (with-temp-buffer
            (lispm-ui-frp-batch
              (with-current-buffer buffer
                (lispm-ui-form--set-raw-value 'secret "  padded  "))))
          (should (equal (alist-get 'secret (car snapshots)) "  padded  ")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))))
  ;; 6. Derived signal stays stale if its compute function signals an error
  (let* ((denom (lispm-ui-signal 1))
         (quot (lispm-ui-signal-map (lambda (d) (/ 10 d)) denom)))
    (should (= (lispm-ui-signal-get quot) 10))
    (should-error (lispm-ui-signal-set denom 0))
    (should (lispm-ui-signal-stale quot))
    (should-error (lispm-ui-signal-get quot)))
  ;; 7. `lispm-ui-effect' validates all sources before attaching subscriptions
  (let ((valid-sig (lispm-ui-signal 1)))
    (should-error (lispm-ui-effect (list valid-sig 'not-a-signal) #'ignore)
                  :type 'lispm-ui-frp-error)
    (should-not (lispm-ui-signal-effects valid-sig)))
  ;; 8. `lispm-ui-modal-run' renders immediately even inside an outer `lispm-ui-frp-batch'
  (let ((events '(step done))
        (rendered nil))
    (cl-letf (((symbol-function 'lispm-ui-modal-read)
               (lambda () (pop events))))
      (lispm-ui-frp-batch
        (lispm-ui-modal-run
         :initial 0
         :step (lambda (st ev)
                 (if (eq ev 'step)
                     (cons (1+ st) nil)
                   (cons st (list (list :return st)))))
         :render (lambda (st) (push st rendered)))))
    (should (equal rendered '(1)))))

(ert-deftest lispm-ui-test-ask-string-passwd-number ()
  "Verify `lispm-ui-read-string', `lispm-ui-read-passwd', and `lispm-ui-read-number'."
  ;; 1. Modal prompt path via `lispm-ui-form-prompt-function':
  (let* ((calls nil)
         (lispm-ui-form-prompt-function
          (lambda (prompt &rest args)
            (push (cons prompt args) calls)
            (cond ((equal prompt "Port: ") "9090")
                  ((plist-get args :on-change)
                   (funcall (plist-get args :on-change) "live")
                   "final")
                  (t "secret"))))
         (live nil))
    (should (equal (lispm-ui-read-string "Query: " :initial "q"
                                         :on-change (lambda (v) (setq live v)))
                   "final"))
    (should (equal live "live"))
    (should (equal (lispm-ui-read-passwd "Token: " t) "secret"))
    (should (= (length calls) 3))
    (should (= (lispm-ui-read-number "Port: " 8080) 9090)))
  ;; 2. Minibuffer fallback path:
  (let ((lispm-ui-form-prompt-function nil)
        (lispm-ui-current-palette nil)
        (seen nil))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () nil))
              ((symbol-function 'read-string)
               (lambda (prompt &rest _) (push prompt seen) "plain"))
              ((symbol-function 'completing-read)
               (lambda (prompt &rest _) (push prompt seen) "picked"))
              ((symbol-function 'read-passwd)
               (lambda (prompt &rest _) (push prompt seen) "pw"))
              ((symbol-function 'read-number)
               (lambda (prompt &rest _) (push prompt seen) 42)))
      (should (equal (lispm-ui-read-string "Name: ") "plain"))
      (should (equal (lispm-ui-read-string "Model: " :choices '("a" "b") :default "a") "picked"))
      (should (equal (lispm-ui-read-passwd "Secret: ") "pw"))
      (should (= (lispm-ui-read-number "Count: " 1) 42))
      (should (= (length seen) 4)))))

(ert-deftest lispm-ui-test-form-modal-and-save-file ()
  "Verify `lispm-ui-form-modal', `lispm-ui-choose-directory', and `lispm-ui-save-file'."
  ;; 1. Multi-field `lispm-ui-form-modal' submit and cancel:
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (opened-buffer nil)
        (action 'submit))
    (cl-letf (((symbol-function 'widget-image-find)
               (lambda (image) (and (eq (car-safe image) 'image) image)))
              (lispm-ui-form-modal-function nil)
              (lispm-ui-form-modal-show-function
               (lambda (buffer) (setq opened-buffer buffer) nil))
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (with-current-buffer opened-buffer
                   (if (eq action 'submit)
                       (lispm-ui-form-submit)
                     (lispm-ui-form-cancel))))))
      (should (equal (lispm-ui-form-modal
                      "Login" '((user :type text :label "User" :value "ada")))
                     '((user . "ada"))))
      (setq action 'cancel)
      (should (eq (condition-case nil
                      (progn
                        (lispm-ui-form-modal
                         "Login" '((user :type text :label "User" :value "ada")))
                        nil)
                    (quit 'quitted))
                  'quitted))))
  ;; 2. `lispm-ui-form-prompt' forwards `:on-change' into `:value' field:
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (opened-buffer nil)
        (observed nil))
    (cl-letf (((symbol-function 'widget-image-find)
               (lambda (image) (and (eq (car-safe image) 'image) image)))
              (lispm-ui-form-prompt-function nil)
              (lispm-ui-form-modal-show-function
               (lambda (buffer) (setq opened-buffer buffer) nil))
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (with-current-buffer opened-buffer
                   (lispm-ui-form--changed :value "typed")
                   (lispm-ui-form-submit)))))
      (should (equal (lispm-ui-form-prompt
                      "Find:" :on-change (lambda (v) (push v observed)))
                     "typed"))
      (should (equal observed '("typed")))))
  ;; 3. `lispm-ui-choose-directory' and `lispm-ui-save-file':
  (let ((asked nil))
    (let ((lispm-ui-choose-file-function
           (lambda (&rest args) (setq asked args) "/tmp/")))
      (should (equal (lispm-ui-choose-directory :title "Folder" :directory "/tmp/") "/tmp/"))
      (should (eq (plist-get asked :predicate) #'file-directory-p)))
    (let ((lispm-ui-save-file-function
           (lambda (&rest args) (setq asked args) "/tmp/out.txt")))
      (should (equal (lispm-ui-save-file :title "Export" :directory "/tmp/" :name "out.txt")
                     "/tmp/out.txt"))
      (should (equal (plist-get asked :name) "out.txt")))
    (let ((lispm-ui-save-file-function nil))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (_prompt dir _def _mustmatch init)
                   (expand-file-name init dir))))
        (should (equal (lispm-ui-save-file :directory "/tmp/" :name "note.txt")
                       (expand-file-name "note.txt" "/tmp/")))))))

(ert-deftest lispm-ui-test-choose-default-grouped-search ()
  "Verify `lispm-ui-choose-default' groups >30 choices and supports Search…."
  (let ((choices (mapcar (lambda (i) (cons i (format "Item %02d" i)))
                         (number-sequence 1 35)))
        (lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (seen-items nil)
        (menu-answers (list (list :label "Search…" :value :lispm-ui-choose-search)))
        (lispm-ui-form-prompt-function (lambda (&rest _) "item 24")))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
              ((symbol-function 'lispm-ui-menu-choose)
               (lambda (items &rest _)
                 (push items seen-items)
                 (pop menu-answers))))
      (should (equal (lispm-ui-choose-default choices nil nil "Pick:") '(24)))
      (let ((top-items (car seen-items)))
        (should (equal (plist-get (car top-items) :label) "Search…"))
        (should (eq (nth 1 top-items) 'separator))
        (should (= (length (nthcdr 2 top-items)) 2))
        (should (= (length (plist-get (nth 2 top-items) :submenu)) 20))
        (should (= (length (plist-get (nth 3 top-items) :submenu)) 15))))))

(ert-deftest lispm-ui-test-form-select-paste-replace ()
  "Selecting and pasting into a form field replaces its text and leaves point
at the end for editing, even when `delete-selection-mode' is nil."
  (let* ((lispm-ui-current-palette nil)
         (transient-mark-mode t)
         (delete-selection-mode nil)
         (paste-text "grok-5.5")
         (paste-sym 'lispm-ui-test--paste-stub)
         (buffer (lispm-ui-form "Model Setup"
                                '((model :type text :label "Model" :value "gpt-6-sol")
                                  (secret :type password :label "The key" :value "old-secret")))))
    (defalias paste-sym (lambda () (interactive) (insert-for-yank paste-text)))
    (put paste-sym 'delete-selection (lambda () 'yank))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (keymap-local-set "M-v" paste-sym)
          (let* ((model (alist-get 'model lispm-ui-form--widgets))
                 (start (widget-field-start model)))
            ;; M-a selects full field text rather than running backward-sentence.
            (goto-char start)
            (execute-kbd-macro (kbd "M-a"))
            (should (region-active-p))
            (should (= (region-beginning) start))
            (should (= (region-end) (+ start (length "gpt-6-sol"))))
            ;; Pasting via C-y replaces selection cleanly and places point at end.
            (kill-new "grok-5.5")
            (execute-kbd-macro (kbd "C-y"))
            (should (equal (lispm-ui-form-value 'model) "grok-5.5"))
            (should (= (point) (widget-field-text-end model)))
            ;; Deleting character-by-character removes newly pasted characters, leaving nothing of old value.
            (execute-kbd-macro (kbd "DEL DEL"))
            (should (equal (lispm-ui-form-value 'model) "grok-5"))
            (should (= (point) (widget-field-text-end model)))
            ;; Double-click select + M-v paste replaces full field value.
            (lispm-ui-test--form-mouse 'double-mouse-1 (1+ start))
            (should (region-active-p))
            (setq paste-text "gpt-5.4")
            (execute-kbd-macro (kbd "M-v"))
            (should (equal (lispm-ui-form-value 'model) "gpt-5.4"))
            (should (= (point) (widget-field-text-end model)))
            (execute-kbd-macro (kbd "DEL"))
            (should (equal (lispm-ui-form-value 'model) "gpt-5."))
            ;; Mouse drag starting in padding to before field start clamps selection inside editable bounds.
            (let ((pad (+ start 20)))
              (lispm-ui-test--form-mouse 'drag-mouse-1 pad (max (point-min) (- start 4)))
              (should (region-active-p))
              (should (= (region-beginning) start))
              (should (= (region-end) (widget-field-text-end model)))
              (setq paste-text (propertize "grok-5.5" 'face 'bold 'lispm-ui-form-padding t))
              (execute-kbd-macro (kbd "M-v"))
              (should (equal (lispm-ui-form-value 'model) "grok-5.5"))
              (should-not (get-text-property start 'face))
              (should-not (get-text-property start 'lispm-ui-form-padding)))
            ;; Selecting and typing replaces instead of prepending.
            (execute-kbd-macro (kbd "M-a"))
            (execute-kbd-macro (kbd "x"))
            (should (equal (lispm-ui-form-value 'model) "x"))
            ;; Password field replacement preserves masking and replaces value cleanly.
            (let* ((secret (alist-get 'secret lispm-ui-form--widgets))
                   (sec-start (widget-field-start secret)))
              (goto-char sec-start)
              (execute-kbd-macro (kbd "M-a"))
              (kill-new "new-secret")
              (execute-kbd-macro (kbd "C-y"))
              (should (equal (lispm-ui-form-value 'secret) "new-secret"))
              (should (equal (lispm-ui-test--form-text 'secret) (make-string 10 ?*)))
              (execute-kbd-macro (kbd "DEL DEL"))
              (should (equal (lispm-ui-form-value 'secret) "new-secr")))))
      (fmakunbound paste-sym)
      (setplist paste-sym nil)
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-phase0-modal-look-and-controls ()
  "Verify Phase 0 modal ESC/Meta, look cache watcher, and disabled button fixes."
  ;; 1. Modal keymap preserves M-a while binding <escape>, ESC ESC, and quit:
  (let ((buf (lispm-ui-form "Modal" '((name :type text :label "Name" :value "hi")))))
    (unwind-protect
        (with-current-buffer buf
          (lispm-ui-form--setup-modal-keymap)
          (should (eq (key-binding (kbd "M-a")) #'lispm-ui-form-select-field))
          (should (eq (lookup-key (current-local-map) [remap keyboard-quit]) #'lispm-ui-form-cancel))
          (should (eq (lookup-key (current-local-map) (kbd "<escape>")) #'lispm-ui-form-escape))
          (should (eq (lookup-key (current-local-map) (kbd "ESC ESC")) #'lispm-ui-form-cancel)))
      (kill-buffer buf)))
  ;; 2. `lispm-ui-look' variable watcher keeps `lispm-ui-look-signal' synced,
  ;;    `lispm-ui-look-define' copies properties non-destructively, and
  ;;    `lispm-ui-look-image' isolates images across looks:
  (let ((saved-look lispm-ui-look)
        (props (list :title "Temp" :family 'classic))
        (lispm-ui--images (make-hash-table :test #'equal))
        (lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (drawn 0))
    (unwind-protect
        (progn
          (lispm-ui-look-define 'phase0-temp (car props) (cadr props) (caddr props) (cadddr props))
          (plist-put props :title "Mutated")
          (should (equal (lispm-ui-look-get :title 'phase0-temp) "Temp"))
          (setq lispm-ui-look 'phase0-temp)
          (should (eq (lispm-ui-signal-get lispm-ui-look-signal) 'phase0-temp))
          (cl-letf (((symbol-function 'lispm-ui-svg-image) (lambda (svg &rest _) svg)))
            (let ((a (lispm-ui-look-image '(p0-test) (lambda () (cl-incf drawn) (svg-create 4 4))))
                  (_ (setq lispm-ui-look 'classic))
                  (b (lispm-ui-look-image '(p0-test) (lambda () (cl-incf drawn) (svg-create 4 4)))))
              (should-not (eq a b))
              (should (= drawn 2)))))
      (setq lispm-ui-looks (assq-delete-all 'phase0-temp lispm-ui-looks))
      (setq lispm-ui-look saved-look)))
  ;; 3. Disabled default push button preserves `:default' and omits `action':
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
        seen)
    (cl-letf (((symbol-function 'lispm-ui-push-button)
               (lambda (label &rest args)
                 (push (cons label args) seen)
                 (propertize " " 'display `(image :type svg :data ,label)))))
      (with-temp-buffer
        (lispm-ui-insert-push-button "Save" #'ignore :default t :disabled t)
        (should (equal (car seen) '("Save" :default t :state disabled)))
        (should-not (button-at (point-min)))))))

(ert-deftest lispm-ui-test-phase0-form-regressions ()
  "Verify Phase 0 form validation, password copy, text-area, SPC, and status redraw."
  ;; 1. `:validate' runs once per submit; status `:on-change' redraws in place:
  (let* ((val-calls 0)
         (status-key-widget nil)
         (buf (lispm-ui-form
               "Form"
               `((name :type text :label "Name" :value "ada"
                       :validate ,(lambda (_) (cl-incf val-calls) "bad")
                       :on-change ,(lambda (v) (lispm-ui-form-set 'note (concat "v=" v))))
                 (flag :type check :text "Check")
                 (note :type status :value "init")
                 (area :type text :label "Notes" :lines 3 :value "one\ntwo")
                 (pw :type password :label "Secret" :value "topsecret")))))
    (unwind-protect
        (with-current-buffer buf
          (should-error (lispm-ui-form-submit) :type 'user-error)
          (should (= val-calls 1))
          (setq status-key-widget (alist-get 'name lispm-ui-form--widgets))
          (lispm-ui-form--changed 'name "grace")
          (should (memq 'note lispm-ui-form--stale-status))
          (lispm-ui-form--flush-deferred nil)
          (should-not lispm-ui-form--stale-status)
          (should (eq (alist-get 'name lispm-ui-form--widgets) status-key-widget))
          (should (string-match-p "v=grace" (buffer-string)))
          ;; `C-x h' inside multi-line `area' excludes trailing synthetic newlines:
          (let* ((aw (alist-get 'area lispm-ui-form--widgets))
                 (astart (widget-field-start aw)))
            (goto-char astart)
            (lispm-ui-form-select-all)
            (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                           "one\ntwo")))
          ;; `SPC' on focused checkbox toggles value:
          (let* ((fw (alist-get 'flag lispm-ui-form--widgets))
                 (fstart (overlay-start (widget-get fw :button-overlay))))
            (goto-char fstart)
            (lispm-ui-form-activate-or-space)
            (should (lispm-ui-form-value 'flag)))
          ;; Copying masked password strips `'secret' text:
          (let* ((pw (alist-get 'pw lispm-ui-form--widgets))
                 (copied (filter-buffer-substring (widget-field-start pw)
                                                  (widget-field-text-end pw))))
            (should-not (string-match-p "topsecret" copied))))
      (kill-buffer buf)))
  ;; 2. Ask validation emits clean single-prefix messages:
  (let ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
        (seen-validate nil))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
              ((symbol-function 'lispm-ui-form-prompt)
               (lambda (_p &rest args)
                 (setq seen-validate (plist-get args :validate))
                 (or (plist-get args :initial) "42"))))
      (should (equal (lispm-ui-read-passwd "PIN:" t) "42"))
      (should (equal (funcall seen-validate "wrong") "Passwords do not match"))
      (should (= (lispm-ui-read-number "Port:") 42))
      (should (equal (funcall seen-validate "nan") "Enter a valid number"))
      (let ((chosen (lispm-ui--prompt-project-directory "Dir:" nil nil)))
        (should (stringp chosen))
        (should (equal (funcall seen-validate "/nonexistent-phase0-path-xyz")
                       "Choose an existing folder"))))))

(ert-deftest lispm-ui-test-phase0-frp-scope-list-and-helpers ()
  "Verify Phase 0 FRP scope/cycle/batch fixes, list/dialog updates, and new public APIs."
  ;; 1. `lispm-ui-frp-batch' drops error flush and recovers stale derived signals:
  (let* ((src (lispm-ui-signal 1))
         (der (lispm-ui-signal-derived (list src) (lambda (n) (* n 10))))
         (bad nil))
    (should (= (lispm-ui-signal-get der) 10))
    (should-error
     (lispm-ui-frp-batch
       (lispm-ui-signal-set src 2)
       (when (zerop (lispm-ui-signal-get der)) (setq bad t))
       (error "Abort batch")))
    (should (= lispm-ui-frp--batch-depth 0))
    (lispm-ui-signal-set src 3)
    (should (= (lispm-ui-signal-get der) 30)))
  ;; 2. Cycle guard triggers `lispm-ui-frp-error':
  (let* ((lispm-ui-frp-max-flush-steps 5)
         (a (lispm-ui-signal 0))
         (eff (lispm-ui-effect a (lambda (n) (lispm-ui-signal-set a (1+ n))))))
    (unwind-protect
        (should-error (lispm-ui-signal-set a 1) :type 'lispm-ui-frp-error)
      (lispm-ui-effect-dispose eff)))
  ;; 3. `lispm-ui-scope' disposes effects and combinators on kill-buffer:
  (let* ((raw (lispm-ui-stream))
         (sig (lispm-ui-signal "a"))
         (hits 0)
         (buf (generate-new-buffer " *p0-scope*"))
         (scope (lispm-ui-scope-attach-buffer (lispm-ui-scope-create) buf)))
    (lispm-ui-with-scope scope
      (let* ((mapped (lispm-ui-stream-map #'upcase raw))
             (folded (lispm-ui-stream-fold #'concat "" mapped)))
        (lispm-ui-effect (list sig folded) (lambda (_s _f) (cl-incf hits)) t)
        (lispm-ui-stream-emit raw "x")
        (should (= hits 2))
        (should (equal (lispm-ui-signal-get folded) "X"))))
    (kill-buffer buf)
    (lispm-ui-stream-emit raw "y")
    (should (= hits 2)))
  ;; 4. List derive `:filter-when`, `list-header`, and public helpers:
  (let* ((items (lispm-ui-signal '("alpha" "beta" "apricot")))
         (filt (lispm-ui-signal "all"))
         (der (lispm-ui-list-derive items :filter-signal filt
                                     :filter-when (lambda (f) (and f (not (equal f "all"))))
                                     :predicate (lambda (x f) (string-prefix-p f x))))
         (palette (lispm-ui-test--classic-palette))
         (lispm-ui-current-palette palette))
    (should (equal (lispm-ui-signal-get der) '("alpha" "beta" "apricot")))
    (lispm-ui-signal-set filt "a")
    (should (equal (lispm-ui-signal-get der) '("alpha" "apricot")))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
      (should (string-match-p "↑" (lispm-ui-list-header '(("Name" 80 t)) nil t)))
      (should (string-match-p "↓" (lispm-ui-list-header '(("Name" 80 t)) nil nil))))
    (should (equal (lispm-ui-color-hex "#abc") "#aabbcc"))
    (should (equal (lispm-ui-without-gui-action lispm-ui-in-gui-action) nil))
    (cl-letf (((symbol-function 'lispm-ui-text-width) (lambda (s &optional _) (* 8 (length s)))))
      (should (equal (lispm-ui-text-wrap-pixels "hi\nthere friend" 56) '("hi" "there" "friend"))))
    (should (eq (car-safe (lispm-ui-image-well nil 32 32)) 'image))
    (should (fboundp 'lispm-ui-menu-rows))
    (should (fboundp 'lispm-ui-menu-width))
    (should (fboundp 'lispm-ui-menu-item-enabled-p)))
  ;; 5. `directory-only` file dialog chooses current folder via `M-return` or `C-@`:
  (lispm-ui-test--with-pictures
    (lispm-ui-test--with-file-dialog-keys
      (let ((unread-command-events '(M-return)))
        (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                       (file-name-as-directory (expand-file-name folder)))))
      (let ((unread-command-events '(?\C-@ return)))
        (should (equal (lispm-ui-file-dialog :directory folder :predicate #'file-directory-p)
                       (file-name-as-directory (expand-file-name folder))))))))

(provide 'lispm-ui-frp-test)
;;; lispm-ui-frp-test.el ends here
