;;; lispm-ui-form-display-test.el --- Form display, mouse and settings tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

(ert-deftest lispm-ui-test-form-mouse-selection ()
  "A repeated click selects a whole one-line value, without its padding;
a text area still selects words, and a drag still selects text."
  (let* ((lispm-ui-current-palette nil)
         (transient-mark-mode nil)
         (buffer (lispm-ui-form "Pet" '((name :type text :label "Name" :value "Good dog")
                                         (secret :type password :label "Secret" :value "a b*c")
                                         (notes :type text-area :label "Notes" :value "Good dog.")))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (dolist (key '(name secret))
            (let* ((field (alist-get key lispm-ui-form--widgets))
                   (start (widget-field-start field))
                   (end (+ start (length (widget-value field)))))
              (dolist (type '(double-down-mouse-1 double-mouse-1
                             triple-down-mouse-1 triple-mouse-1))
                (deactivate-mark)
                (lispm-ui-test--form-mouse type (1+ start))
                (should (region-active-p))
                (should (= (region-beginning) start))
                (should (= (region-end) end))
                (should (= (point) end))
                (should (get-text-property end 'lispm-ui-form-padding)))))
          (let ((start (widget-field-start (alist-get 'notes lispm-ui-form--widgets))))
            (lispm-ui-test--form-mouse 'double-mouse-1 (1+ start))
            (should (= (region-beginning) start))
            (should (= (region-end) (+ start 4))))
          (let ((start (widget-field-start (alist-get 'name lispm-ui-form--widgets))))
            (lispm-ui-test--form-mouse 'mouse-1 (1+ start))
            (should (= (point) (1+ start)))
            (lispm-ui-test--form-mouse 'drag-mouse-1 (1+ start) (+ start 6))
            (should (= (region-beginning) (1+ start)))
            (should (= (region-end) (+ start 6)))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-mouse-keeps-point ()
  "A click on a control that draws the form again leaves point in the
field it was in, where it was; pointer movement or frame focus events
during the press do not abort the first click."
  (let* ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
         (clicked 0)
         (buffer (cl-letf (((symbol-function 'widget-image-find)
                            (lambda (image) (and (eq (car-safe image) 'image) image))))
                   (lispm-ui-form "Pet" `((name :type text :label "Name" :value "Rex")
                                          (check :type check :label "Check")
                                          (act :type buttons
                                               :buttons (("Choose…" . ,(lambda () (cl-incf clicked))))))))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (let ((here (+ 2 (widget-field-start (alist-get 'name lispm-ui-form--widgets))))
                (box (alist-get 'check lispm-ui-form--widgets))
                (btn (alist-get 'act lispm-ui-form--widgets)))
            (goto-char here)
            (lispm-ui-test--form-mouse 'down-mouse-1 (widget-get box :from))
            (should (lispm-ui-form-value 'check))
            (should (= (point) here))
            (should (eq (lispm-ui-form--key-at (point)) 'name))
            ;; Even when `switch-frame' and `mouse-movement' arrive before
            ;; `mouse-1', the button activates on the first click.
            (let* ((btn (alist-get 'act lispm-ui-form--widgets))
                   (pos (overlay-start (widget-get btn :button-overlay)))
                   (start (list (selected-window) pos '(0 . 0) 0 nil pos))
                   (moved (list (selected-window) pos '(2 . 1) 0 nil pos))
                   (event (list 'down-mouse-1 start))
                   (last-input-event event)
                   (unread-command-events
                    (list (list 'switch-frame (selected-frame))
                          (list 'mouse-movement moved)
                          (list 'drag-mouse-1 start moved))))
              (lispm-ui-form--mouse event)
              (should (= clicked 1))
              (should (= (point) here)))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-mouse-empty ()
  "Clicks and drags on titles, labels, help and empty space leave point
and the region where they were."
  (let* ((lispm-ui-current-palette nil)
         (buffer (lispm-ui-form "Pet" '((name :type text :label "Name" :value "Rex"
                                               :help "Anything.")))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (let ((here (point))
                (positions (cons (point-min)
                                 (mapcar (lambda (text)
                                           (save-excursion
                                             (goto-char (point-min))
                                             (search-forward text)
                                             (1- (point))))
                                         '("Pet" "Name:" "Anything.")))))
            (dolist (position positions)
              (dolist (type '(down-mouse-1 mouse-1 drag-mouse-1
                             double-down-mouse-1 double-mouse-1
                             triple-down-mouse-1 triple-mouse-1))
                (push-mark (1+ here) t t)
                (lispm-ui-test--form-mouse type position
                                          (and (eq type 'drag-mouse-1) here))
                (should (= (point) here))
                (should (= (mark) (1+ here)))
                (should mark-active)))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-mouse-cursor ()
  "Buttons work with the mouse, with a cursor only in a dressed form's
text fields; a form without a palette or on a terminal keeps its cursor."
  (dolist (style '(dressed plain terminal))
    (let ((lispm-ui-current-palette
           (unless (eq style 'plain)
             (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
          (widget-button-click-moves-point t)
          (lispm-ui-form-choose-function (lambda (&rest _) '(big)))
          (pressed nil))
      (cl-letf (((symbol-function 'lispm-ui-tty-p)
                 (lambda (&optional _) (eq style 'terminal)))
                ((symbol-function 'widget-image-find)
                 (lambda (image) (and (eq (car-safe image) 'image) image))))
        (let ((buffer (lispm-ui-form
                       "Pet" `((name :type text :label "Name" :value "Rex")
                               (secret :type password :label "Secret" :value "abc")
                               (notes :type text-area :label "Notes" :value "Sits.")
                               (actions :type buttons :buttons (("Test" . ,(lambda () (setq pressed t)))))
                               (check :type check :label "Check")
                               (kind :type radio :label "Kind" :value dog
                                     :choices ((cat . "Cat") (dog . "Dog")))
                               (size :type choice :label "Size" :choices ((small . "Small") (big . "Big")))))))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer buffer)
                (dolist (key '(actions check kind size))
                  (let* ((button (seq-find (lambda (widget)
                                            (eq (widget-get widget :lispm-form-key) key))
                                          (lispm-ui-test--form-buttons)))
                         (position (overlay-start (widget-get button :button-overlay))))
                    (lispm-ui-test--form-mouse 'down-mouse-1 position)
                    (should (widget-at (point)))
                    (if (eq style 'dressed)
                        (should-not cursor-type)
                      (should cursor-type))))
                (should pressed)
                (should (lispm-ui-form-value 'check))
                (should (eq (lispm-ui-form-value 'kind) 'cat))
                (should (eq (lispm-ui-form-value 'size) 'big))
                (dolist (key '(name secret notes))
                  (lispm-ui-test--form-mouse
                   'mouse-1 (widget-field-start (alist-get key lispm-ui-form--widgets)))
                  (should cursor-type)
                  (should (equal cursor-type (default-value 'cursor-type)))))
            (kill-buffer buffer)))))))

(ert-deftest lispm-ui-test-form-no-line-highlight ()
  "A form opts out of global line highlighting; dressing a foreign form
also turns off its local line highlighting."
  (let* ((global-hl-line-mode t)
         (buffer (lispm-ui-form "Pet" '((name :type text :label "Name")))))
    (unwind-protect
        (with-current-buffer buffer
          (should (local-variable-p 'global-hl-line-mode))
          (should-not global-hl-line-mode)
          (global-hl-line-highlight)
          (should-not global-hl-line-overlay))
      (kill-buffer buffer)))
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
    (with-temp-buffer
      (insert "Settings\n")
      (hl-line-mode 1)
      (setq-local global-hl-line-mode t)
      (lispm-ui-form-dress)
      (should (local-variable-p 'global-hl-line-mode))
      (should-not global-hl-line-mode)
      (should-not hl-line-mode)
      (should-not hl-line-overlay))))

(defvar-local lispm-ui-test--settings-note nil
  "What the settings of `lispm-ui-test-form-instant' say, set before they are drawn.")

(define-derived-mode lispm-ui-test-settings-mode lispm-ui-form-mode "Settings"
  "Settings, a form of a mode of its own, for `lispm-ui-test-form-instant'.")

(ert-deftest lispm-ui-test-form-instant ()
  "A form applying its changes at once has no Cancel button, and a button
closing it only when it names one; C-c C-c and C-c C-k close it.  It
may be put in a mode of its own, derived from the form's, and set up in
its buffer before it is drawn."
  (let* ((closed nil)
         (fields `((wrap :type check :text "Wrap lines"
                         :help ,(lambda (_) lispm-ui-test--settings-note))))
         (make (lambda (&rest more)
                 (apply #'lispm-ui-form "Settings" fields :instant t
                        :mode #'lispm-ui-test-settings-mode
                        :setup (lambda () (setq lispm-ui-test--settings-note "Long lines wrap."))
                        :on-submit (lambda (_) (push 'submit closed))
                        :on-cancel (lambda () (push 'cancel closed))
                        more))))
    (let ((buffer (funcall make)))
      (with-current-buffer buffer
        (should (eq major-mode 'lispm-ui-test-settings-mode))
        (should (string-match-p "Long lines wrap\\." (buffer-string)))
        (should (string-match-p "changes take effect at once · C-c C-c closes" (buffer-string)))
        (should-not (string-match-p "Cancel\\|OK" (buffer-string)))
        (should-not (seq-filter (lambda (widget) (eq (car-safe (widget-get widget :lispm-form-control)) 'button))
                                (lispm-ui-test--form-buttons)))
        (lispm-ui-form-cancel))
      (should-not (buffer-live-p buffer)))
    (let ((buffer (funcall make :submit "Done")))
      (with-current-buffer buffer
        (should (equal (delq nil (mapcar (lambda (widget) (widget-get widget :lispm-form-control))
                                         (lispm-ui-test--form-buttons)))
                       '(check (button default "Done"))))
        (lispm-ui-form-submit))
      (should-not (buffer-live-p buffer)))
    (should (equal closed '(submit cancel))))
  (should-error (lispm-ui-form "Settings" nil :mode #'fundamental-mode)))

(ert-deftest lispm-ui-test-form-rows ()
  "A list of things is drawn a row each: its columns lined up, the last
cut to the room its buttons leave, which stand at the right and do what
each says; a help under a row; what the field says when there are none.
It is asked again each time the form is drawn, and has no value."
  (let* ((pressed nil)
         (rows (list (list :text (list "Home" "me@home.example")
                           :buttons `(("Edit…" . ,(lambda () (push 'edit-home pressed)))
                                      ("Remove" . ,(lambda () (push 'remove-home pressed)))))
                     (list :text (list "Work account" (concat "me@work.example · default " (make-string 80 ?x)))
                           :help (propertize "Not answering" 'face 'error)
                           :buttons `(("Edit…" . ,(lambda () (push 'edit-work pressed)))
                                      ("Remove" . ,(lambda () (push 'remove-work pressed)))))))
         (submitted nil)
         (lispm-ui-form-width 60)
         (buffer (lispm-ui-form "Accounts"
                                `((accounts :type rows :rows ,(lambda (_values) rows) :empty "No account yet")
                                  (name :type text :label "Name")
                                  (more :type rows :label "More" :rows ((:text "Only one")))
                                  (sign-in :type rows :label "Sign in"
                                           :rows ((:buttons (("Sign In…" . ignore))) (:text "Signed in"))))
                                :on-submit (lambda (values) (setq submitted values)))))
    (unwind-protect
        (with-current-buffer buffer
          (should (memq 'rows lispm-ui-form-types))
          (let ((text (buffer-string))
                (geometry lispm-ui-form--geometry))
            (should (string-match-p "Home +me@home\\.example +\\[Edit…\\] \\[Remove\\]$" text))
            (should (string-match-p "Work account +me@work\\.example · default x+… +\\[Edit…\\] \\[Remove\\]$" text))
            ;; The help is in its own face beneath the help's.
            (goto-char (point-min))
            (search-forward "Not answering")
            (should (equal (get-text-property (1- (point)) 'face) '(error lispm-ui-form-help)))
            ;; Without a label, a list starts where the labels do; with
            ;; one, where the controls do; its columns are lined up.
            (cl-flet ((at (text)
                        (goto-char (point-min))
                        (search-forward text)
                        (plist-get (cdr (get-text-property (- (point) (length text) 1) 'display))
                                   :align-to)))
              (should (equal (at "Home") (list (plist-get geometry :start))))
              (should (equal (at "Work account") (list (plist-get geometry :start))))
              (should (equal (at "me@home") (at "me@work")))
              (should (equal (at "Only one") (list (plist-get geometry :control))))
              ;; A row of buttons alone has them where its text would be.
              (should (equal (at "[Sign In…]") (list (plist-get geometry :control))))
              (should (equal (at "Signed in") (list (plist-get geometry :control)))))
            ;; The form widened to hold its rows, half as wide again at most.
            (should (= (plist-get geometry :right)
                       (+ (plist-get geometry :control) (/ (* 3 60 (plist-get geometry :em)) 2))))
            ;; What is cut fits before the buttons.
            (goto-char (point-min))
            (search-forward "x…")
            (should (<= (lispm-ui-form--measure (buffer-substring (line-beginning-position) (point)))
                        (- (plist-get geometry :right)
                           (lispm-ui-form--buttons-width (plist-get (cadr rows) :buttons))
                           (plist-get geometry :em)))))
          ;; It starts at its first button, each a button of the field.
          (lispm-ui-form--first-field)
          (should (eq (lispm-ui-form--key-at (point)) 'accounts))
          (dotimes (n 4) (lispm-ui-test--form-press 'accounts n))
          (should (equal pressed '(remove-work edit-work remove-home edit-home)))
          ;; Asked again when drawn: none left, it says so.
          (setq rows nil)
          (lispm-ui-form-redraw)
          (should (string-match-p "^ No account yet$" (buffer-string)))
          (lispm-ui-form-submit)
          (should (equal submitted '((name)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest lispm-ui-test-form-status ()
  "A status is said again where it stands, of one line or several, the
rest of the form left as it is: what is being typed, where point is,
its buttons, another status after it; those who dress it are told.
Not shown, it is kept for when it is."
  (let* ((drawn 0)
         (tested 0)
         (lispm-ui-form-drawn-hook (list (lambda () (cl-incf drawn))))
         (lispm-ui-form-group-function
          (lambda (part &rest args) (pcase part ('top (format "[%s]" (cadr args))) ('bottom "[end]") ('side "|"))))
         (buffer (lispm-ui-form
                  "Server"
                  `((address :type text :label "Address")
                    (connection :type heading :label "Connection")
                    (status :type status :label "Status" :value "Not tested yet." :help "Both\nservers.")
                    (also :type status :label "Also" :value "One")
                    (hidden :type status :label "Hidden" :when ,(lambda (_) nil))
                    (test :type buttons :buttons (("Test" . ,(lambda () (cl-incf tested)))))))))
    (unwind-protect
        (with-current-buffer buffer
          (should (memq 'status lispm-ui-form-types))
          (should (string-match-p "^ | Status: Not tested yet\\. *|\n | *Both *|\n | *servers\\. *|\n | Also: One *|$"
                                  (buffer-string)))
          (lispm-ui-test--form-type 'address "imap.exam")
          (let ((field (alist-get 'address lispm-ui-form--widgets))
                (here (point)))
            (lispm-ui-form-set 'status (concat (propertize "●" 'face 'success) " Incoming: logged in\n"
                                               "● Outgoing: refused"))
            (should (= drawn 2))
            ;; Not drawn again: its fields and point are as they were.
            (should (eq (alist-get 'address lispm-ui-form--widgets) field))
            (should (= (point) here))
            (should (string-match-p (concat "^ | Status: ● Incoming: logged in *|\n | *● Outgoing: refused *|\n"
                                            " | *Both *|\n | *servers\\. *|\n | Also: One *|$")
                                    (buffer-string)))
            (goto-char (point-min))
            (search-forward "●")
            (should (eq (get-text-property (1- (point)) 'face) 'success))
            (goto-char here)
            (insert "ple.com")
            (should (equal (lispm-ui-form-value 'address) "imap.example.com"))
            (lispm-ui-form-set 'also "Two")
            (lispm-ui-form-set 'status "Logging in…")
            (should (string-match-p "^ | Status: Logging in… *|\n | *Both *|\n | *servers\\. *|\n | Also: Two *|$"
                                    (buffer-string)))
            (should (equal (lispm-ui-form-value 'address) "imap.example.com"))
            (lispm-ui-test--form-press 'test)
            (should (= tested 1))
            ;; Not shown, it is kept.
            (lispm-ui-form-set 'hidden "Later")
            (should (equal (lispm-ui-form-value 'hidden) "Later"))
            (should-not (string-match-p "Later" (buffer-string)))
            ;; A status is said, not given.
            (should (equal (lispm-ui-form-values) '((address . "imap.example.com"))))
            ;; Wider than the form, it widens the form, drawn anew.
            (let ((right (plist-get lispm-ui-form--geometry :right)))
              (lispm-ui-form-set 'status (make-string (+ lispm-ui-form-width 10) ?x))
              (should (> (plist-get lispm-ui-form--geometry :right) right))
              (should (string-match-p "Status: x+ *|$" (buffer-string)))
              (should (equal (lispm-ui-form-value 'address) "imap.example.com")))))
      (kill-buffer buffer))))

(defun lispm-ui-test--images-shown ()
  "The images the current buffer displays, in order."
  (let ((images nil))
    (dotimes (index (- (point-max) (point-min)))
      (let ((display (get-text-property (+ (point-min) index) 'display)))
        (when (and (eq (car-safe display) 'image) (not (eq display (car images))))
          (push display images))))
    (nreverse images)))

(ert-deftest lispm-ui-test-form-undressed ()
  "Until LispM UI has a palette, a form is drawn as text, as it was: no
pictures, no group boxes, its faces its own, nothing drawn focused."
  (let* ((lispm-ui-current-palette nil)
         (buffer (cl-letf (((symbol-function 'widget-image-find)
                            (lambda (image) (and (eq (car-safe image) 'image) image))))
                   (lispm-ui-form "Pet" '((looks :type heading :label "Looks")
                                          (name :type text :label "Name")
                                          (kind :type radio :label "Kind" :choices ((cat . "Cat")))
                                          (avatar :type picture :label "Picture"))))))
    (unwind-protect
        (with-current-buffer buffer
          (should-not (lispm-ui-form-glyph 'button nil "OK"))
          (should-not (lispm-ui-form-group 'side))
          (should-not (lispm-ui-test--images-shown))
          (goto-char (point-min))
          (search-forward "Looks")
          (should (eq (get-text-property (1- (point)) 'face) 'lispm-ui-form-title))
          (should-not face-remapping-alist)
          (should-not (memq #'lispm-ui-form--follow post-command-hook))
          (should (eq (overlay-get (widget-get (alist-get 'name lispm-ui-form--widgets) :field-overlay) 'face)
                      'widget-field)))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-dressed ()
  "With a palette, a form is drawn in LispM UI's controls and group boxes,
on the chrome's ground, what the keyboard is on drawn focused as it
moves; a check box's or a radio button's picture leaves its centring to
Emacs's widgets.  On a text terminal its controls are text, its group
boxes lines, and its faces its own."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
    (let ((check (lispm-ui-form-glyph 'check 'on nil))
          (button (lispm-ui-form-glyph 'button 'default "OK")))
      (should (eq (car check) 'image))
      (should-not (plist-member (cdr check) :ascent))
      (should (eq (plist-get (cdr button) :ascent) 'center))
      (should (eq (car (lispm-ui-form-glyph 'picture nil nil)) 'image)))
    (cl-letf (((symbol-function 'widget-image-find)
               (lambda (image) (and (eq (car-safe image) 'image) image))))
      (let ((buffer (lispm-ui-form "Pet" '((looks :type heading :label "Looks")
                                           (name :type text :label "Name")
                                           (cat :type check :label "Cat")))))
        (unwind-protect
            (with-current-buffer buffer
              (should (equal (alist-get 'default face-remapping-alist)
                             `((lispm-ui-list (:background ,(lispm-ui-color :chrome))) default)))
              (should (memq #'lispm-ui-form--follow post-command-hook))
              ;; Its group box, its push buttons and its check box are drawn.
              (should (>= (length (lispm-ui-test--images-shown)) 5))
              ;; It starts in its first field, ringed in the focus colour
              ;; as the command showing it ends.
              (let ((name (widget-get (alist-get 'name lispm-ui-form--widgets) :field-overlay))
                    (cat (alist-get 'cat lispm-ui-form--widgets)))
                (run-hooks 'post-command-hook)
                (should (eq (overlay-get name 'face) 'lispm-ui-field-focused))
                ;; Gone on to the check box, it rings that instead.
                (widget-forward 1)
                (run-hooks 'post-command-hook)
                (should (eq (overlay-get name 'face) 'widget-field))
                (should (eq (widget-at (point)) cat))
                (should (eq (get-text-property (point) 'display) (lispm-ui-form--image 'check 'off nil t)))
                ;; Gone on again, it is drawn plain.
                (widget-forward 1)
                (run-hooks 'post-command-hook)
                (should (eq (get-text-property (widget-get cat :from) 'display)
                            (lispm-ui-form--image 'check 'off nil)))))
          (kill-buffer buffer))))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
      (should-not (lispm-ui-form-glyph 'button nil "OK"))
      (should (equal (lispm-ui-form-group 'side) "│"))
      (should (equal (lispm-ui-form-group 'top 20 "Looks") "┌─ Looks ──────────┐"))
      (with-temp-buffer
        (lispm-ui-form--faces)
        (should-not face-remapping-alist)))))

(ert-deftest lispm-ui-test-form-group-side-is-two-distinct-rules ()
  "Two adjacent strokes must not share a single display replacement."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-golden--classic)))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) #'ignore))
      (let ((side (lispm-ui-form-group 'side)))
        (should (= (length side) 2))
        (should-not (eq (get-text-property 0 'display side)
                        (get-text-property 1 'display side)))))))

(ert-deftest lispm-ui-test-form-help-uses-legible-secondary-text ()
  "Help text should stay readable on light and dark chrome."
  (dolist (pair '(("#DDDDDD" "#555555") ("#242424" "#999999")))
    (with-temp-buffer
      (let ((lispm-ui-current-palette
             (list :chrome (car pair) :content "#ffffff" :light "#ffffff"
                   :text "#000000" :outline "#000000" :dim "#555555" :muted "#999999")))
        (cl-letf (((symbol-function 'lispm-ui-tty-p) #'ignore))
          (lispm-ui-form--faces)
          (should (equal (lispm-ui--face-attribute
                          (cadr (assq 'lispm-ui-form-help face-remapping-alist)) :foreground)
                         (cadr pair))))))))

(ert-deftest lispm-ui-test-form-dressed-elsewhere ()
  "A form an application draws with Emacs's widgets itself is dressed as
LispM UI's are once it calls `lispm-ui-form-dress', its controls found
by the properties `lispm-ui-form-control-properties' names, its text
areas white panels."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
        (lispm-ui-form-control-properties '(:lispm-form-control :pet-control)))
    (cl-letf (((symbol-function 'widget-image-find)
               (lambda (image) (and (eq (car-safe image) 'image) image))))
      (with-temp-buffer
        (widget-insert "Notes:\n")
        (let ((notes (widget-create 'text :format "%v" :value "Sits.\n"))
              (check (progn (widget-insert "\n")
                            (widget-create 'toggle :format "%[%v%]" :on "[X]" :off "[ ]"
                                           :on-glyph (lispm-ui-form-glyph 'check 'on nil)
                                           :off-glyph (lispm-ui-form-glyph 'check 'off nil)
                                           :pet-control 'check :value t))))
          (widget-insert "\n")
          (widget-setup)
          (lispm-ui-form-dress)
          (should (assq 'default face-remapping-alist))
          (should (eq (overlay-get (widget-get notes :field-overlay) 'face) 'lispm-ui-form-text-area))
          (goto-char (widget-get check :from))
          (run-hooks 'post-command-hook)
          (should (eq (get-text-property (point) 'display) (lispm-ui-form--image 'check 'on nil t))))))))

(ert-deftest lispm-ui-test-form-redrawn ()
  "Every form is drawn again when the palette changes, once what shows
LispM UI has set its faces in it, its faces remapped to the new colours,
and when the language changes."
  (should (memq #'lispm-ui-form-redraw-all lispm-ui-language-changed-hook))
  (let* ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name"))))
         (hook (default-toplevel-value 'lispm-ui-palette-changed-hook)))
    (unwind-protect
        (lispm-ui-test--with-theme '("#282a36" "#f8f8f2" "#6272a4" "#bd93f9")
          (let ((order nil))
            (setq lispm-ui-palette-changed-hook hook)
            (add-hook 'lispm-ui-palette-changed-hook (lambda () (push 'faces order)))
            (let ((lispm-ui-form-drawn-hook (cons (lambda () (push 'drawn order)) lispm-ui-form-drawn-hook)))
              (lispm-ui-palette-update))
            (should (equal (nreverse order) '(faces drawn)))
            (with-current-buffer buffer
              (should (equal (alist-get 'default face-remapping-alist)
                             '((lispm-ui-list (:background "#1e2028")) default))))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-former-names ()
  "A program written for LispM's forms before they moved here works by
their former names: the functions, the variables that dress them, its
buffer's own, the faces, and the mode, as `derived-mode-p' asks."
  (require 'lispm-form)
  (let* ((drawn 0)
         (lispm-form-drawn-hook (list (lambda () (setq drawn (1+ drawn)))))
         (buffer (lispm-form "Pet" '((name :type text :label "Name" :value "Rex")))))
    (unwind-protect
        (with-current-buffer buffer
          (should (eq major-mode 'lispm-ui-form-mode))
          (should (derived-mode-p 'lispm-form-mode))
          (should (= drawn 1))
          (should (equal lispm-form--title "Pet"))
          (should (equal (lispm-form-value 'name) "Rex"))
          (should (assq 'name lispm-form--widgets))
          (should (eq (widget-get (alist-get 'name lispm-form--widgets) :lispm-form-key) 'name))
          (should (equal (lispm-form-values) '((name . "Rex"))))
          (should (memq 'buttons lispm-form-types))
          (should (eq (get 'lispm-form-help 'face-alias) 'lispm-ui-form-help))
          (lispm-form-redraw)
          (should (= drawn 2)))
      (kill-buffer buffer))))

(provide 'lispm-ui-form-display-test)
;;; lispm-ui-form-display-test.el ends here
