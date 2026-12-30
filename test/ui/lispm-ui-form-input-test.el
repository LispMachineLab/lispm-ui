;;; lispm-ui-form-input-test.el --- Form fields and keyboard input tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-form

(ert-deftest lispm-ui-test-form ()
  "A form written as data is drawn, filled in, checked and submitted."
  (let* ((submitted nil)
         (glyphs nil)
         (drawn 0)
         (lispm-ui-form-glyph-function (lambda (kind state label) (push (list kind state label) glyphs) nil))
         (lispm-ui-form-drawn-hook (list (lambda () (cl-incf drawn))))
         (buffer (lispm-ui-form
                  "Pet"
                  `((name :type text :label "Name" :required t)
                    (notes :type text-area :label "Notes" :lines 3 :help "Anything.")
                    (kind :type radio :label "Kind" :choices ((cat . "Cat") (dog . "Dog")) :value cat)
                    (barks :type check :text "Barks"
                           :when ,(lambda (values) (eq (alist-get 'kind values) 'dog)))
                    (size :type choice :label "Size" :choices ((small . "Small") (big . "Big")))
                    (age :type text :label "Age"
                         :validate ,(lambda (value) (and value (not (string-match-p "\\`[0-9]+\\'" value))
                                                         "a number"))))
                  :submit "Adopt"
                  :on-submit (lambda (values) (setq submitted values)))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (should (eq major-mode 'lispm-ui-form-mode))
            (let ((text (buffer-string)))
              (should (string-prefix-p " Pet\n" text))
              (should (string-match-p "^ Name: " text))
              (should (string-match-p "^ Anything\\.$" text))
              (should (string-match-p "^ Kind: (\\*) Cat\n ( ) Dog$" text))
              (should (string-match-p "Choose… ▾" text))
              (should (string-match-p "\\[Cancel\\] \\[Adopt\\]" text))
              (should-not (string-match-p "Barks" text)))
            ;; Those who dress it are asked for pictures, and told when it is drawn.
            (should (member '(radio on nil) glyphs))
            (should (member '(button default "Adopt") glyphs))
            (should (member '(popup nil "Choose…") glyphs))
            ;; Each control says what it is, to be drawn otherwise, as focused.
            (should (equal (delq nil (mapcar (lambda (widget) (widget-get widget :lispm-form-control))
                                             (lispm-ui-test--form-buttons)))
                           '(radio radio (popup nil "Choose…") (button nil "Cancel") (button default "Adopt"))))
            (should (= drawn 1))
            ;; It starts in its first field.
            (should (eq (lispm-ui-form--key-at (point)) 'name))
            ;; A required field left empty is refused, and point goes there.
            (lispm-ui-test--form-field 'notes)
            (should-error (lispm-ui-form-submit) :type 'user-error)
            (should (eq (lispm-ui-form--key-at (point)) 'name))
            (lispm-ui-test--form-type 'name "Rex")
            (lispm-ui-test--form-type 'notes "Good boy.\nVery good.")
            (should (equal (lispm-ui-form-value 'name) "Rex"))
            (should (equal (lispm-ui-form-value 'notes) "Good boy.\nVery good."))
            ;; Choosing shows the fields that depend on it, keeping what was typed.
            (lispm-ui-test--form-press 'kind 1)
            (should (eq (lispm-ui-form-value 'kind) 'dog))
            (should (string-match-p "( ) Cat\n (\\*) Dog" (buffer-string)))
            (should (string-match-p "\\[ \\] Barks" (buffer-string)))
            (should (equal (lispm-ui-form-value 'name) "Rex"))
            (lispm-ui-test--form-press 'barks)
            (should (eq (lispm-ui-form-value 'barks) t))
            ;; Whatever shows the form shows a pop-up menu's choices.
            (let* ((asked nil)
                   (lispm-ui-form-choose-function
                    (lambda (label choices value _event) (setq asked (list label choices value)) '(big))))
              (lispm-ui-test--form-press 'size)
              (should (equal asked '("Size" ((small . "Small") (big . "Big")) nil))))
            (should (eq (lispm-ui-form-value 'size) 'big))
            (should (string-match-p "Big ▾" (buffer-string)))
            ;; Drawn again, as when the look changes, it keeps its values.
            (lispm-ui-form-redraw)
            (should (= drawn 5))
            (should (equal (lispm-ui-form-value 'name) "Rex"))
            (should (string-match-p "Big ▾" (buffer-string)))
            ;; A value its check refuses is refused.
            (lispm-ui-test--form-type 'age "two")
            (should (equal (cadr (should-error (lispm-ui-form-submit) :type 'user-error)) "Age: a number"))
            (lispm-ui-test--form-field 'age)
            (delete-region (point) (+ (point) 3))
            (insert "2")
            (lispm-ui-form-submit))
          (should (equal submitted '((name . "Rex") (notes . "Good boy.\nVery good.") (kind . dog)
                                     (barks . t) (size . big) (age . "2"))))
          (should-not (buffer-live-p buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest lispm-ui-test-form-buttons ()
  "A row of push buttons does what each says, in the form's buffer, and a
help that is a function says how things stand each time the form is drawn."
  (let* ((pressed nil)
         (stands "Not asked")
         (glyphs nil)
         (submitted nil)
         (lispm-ui-form-glyph-function (lambda (kind state label) (push (list kind state label) glyphs) nil))
         (buffer (lispm-ui-form
                  "Server"
                  `((address :type text :label "Address" :value "http://a:1"
                             :help ,(lambda (values) (format "%s: %s" (alist-get 'address values) stands)))
                    (actions :type buttons
                             :buttons (("Test" . ,(lambda () (push (cons 'test (lispm-ui-form-value 'address)) pressed)))
                                       ("Open" . ,(lambda () (push 'open pressed))))))
                  :on-submit (lambda (values) (setq submitted values)))))
    (unwind-protect
        (progn
          (should (memq 'buttons lispm-ui-form-types))
          (with-current-buffer buffer
            (let ((text (buffer-string)))
              (should (string-match-p "\\[Test\\] \\[Open\\]" text))
              (should (string-match-p "http://a:1: Not asked" text)))
            (should (member '(button nil "Test") glyphs))
            (should (member '(button nil "Open") glyphs))
            ;; Each button is the field's, as the keyboard and a focus ring find it.
            (lispm-ui-test--form-press 'actions 0)
            (lispm-ui-test--form-press 'actions 1)
            (should (equal pressed '(open (test . "http://a:1"))))
            ;; Drawn again, its help says how things stand now.
            (setq stands "Answers")
            (lispm-ui-form-redraw)
            (should (string-match-p "http://a:1: Answers" (buffer-string)))
            (should-not (string-match-p "Not asked" (buffer-string)))
            (lispm-ui-form-submit))
          ;; Buttons have no value of their own.
          (should (equal submitted '((address . "http://a:1")))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest lispm-ui-test-form-layout ()
  "A form is laid out as a dialog: its labels end in one column, its
controls start in the next, its fields reach one right edge; a heading's
fields are framed in a group box whose edges whatever shows the form
gives, a text area is a panel with a side on each of its lines, and the
title goes where the window shows it instead."
  (let* ((parts nil)
         (lispm-ui-form-group-function
          (lambda (part &rest args)
            (push (cons part args) parts)
            (pcase part ('top (format "[%s]" (cadr args))) ('bottom "[end]") ('side "|"))))
         (buffer (with-temp-buffer
                   (lispm-ui-form "Pet" '((who :type heading :label "Pet")
                                       (name :type text :label "Name")
                                       (notes :type text-area :label "Notes" :lines 2)
                                       (kind :type choice :label "Kind" :choices ((cat . "Cat"))))))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((geometry lispm-ui-form--geometry)
                (text (buffer-substring-no-properties (point-min) (point-max))))
            (should (< (plist-get geometry :left) (plist-get geometry :label)
                       (plist-get geometry :control) (plist-get geometry :right)
                       (plist-get geometry :outer)))
            (should (= (plist-get geometry :right)
                       (+ (plist-get geometry :control) (* lispm-ui-form-width (plist-get geometry :em)))))
            ;; The group box, its sides on the rows of its fields.
            (should (string-match-p "^ \\[Pet\\]$" text))
            (should (string-match-p "^ | Name:  .*|$" text))
            (should (string-match-p "^ \\[end\\]$" text))
            (should (assq 'top parts))
            ;; Each label ends where the column does, as its space says.
            (goto-char (point-min))
            (search-forward "Name:")
            (let ((space (get-text-property (- (point) 6) 'display)))
              (should (equal (car space) 'space))
              (should (= (+ (car (plist-get (cdr space) :align-to)) (lispm-ui-form--measure (lispm-ui-form--label-text "Name")))
                         (plist-get geometry :label))))
            ;; A text field reaches the right edge, its padding one blank.
            (let ((field (alist-get 'name lispm-ui-form--widgets)))
              (should (equal (get-text-property (1- (widget-field-end field)) 'display)
                             `(space :align-to (,(plist-get geometry :right)))))
              (should (eq (get-text-property (widget-field-text-end field) 'invisible) t))
              (lispm-ui-test--form-type 'name "Rex")
              (should (equal (get-text-property (1- (widget-field-end field)) 'display)
                             `(space :align-to (,(plist-get geometry :right)))))
              (should-not (get-text-property (- (widget-field-text-end field) 1) 'display))
              (should-not (get-text-property (- (widget-field-text-end field) 1) 'invisible))
              (should (equal (lispm-ui-form-value 'name) "Rex")))
            ;; A text area: its later lines lined up, a side at each line's end.
            (let* ((area (alist-get 'notes lispm-ui-form--widgets))
                   (pads (widget-get area :lispm-form-pads)))
              (should (= (length pads) 2))
              (should (string-match-p "|\\'" (overlay-get (car pads) 'before-string)))
              (should (string-prefix-p " |" (overlay-get (widget-get area :field-overlay) 'line-prefix)))
              ;; Each of its lines starts at its side, the last one too.
              (save-excursion
                (goto-char (overlay-start (widget-get area :field-overlay)))
                (dotimes (_ 2)
                  (should (get-char-property (point) 'line-prefix))
                  (forward-line 1)))
              ;; Typed in, it is shaped again.
              (lispm-ui-test--form-type 'notes "a\nb")
              (should (= (length (widget-get area :lispm-form-pads)) 3)))
            ;; A check box's long text widens it, half as wide again at most.
            (dolist (case `((10 . 0) (,(+ lispm-ui-form-width 4) . 8) (,(* 2 lispm-ui-form-width) . 17)))
              (let ((buffer (lispm-ui-form "Pet" `((long :type check :text ,(make-string (car case) ?x))))))
                (unwind-protect
                    (with-current-buffer buffer
                      (should (= (plist-get lispm-ui-form--geometry :right)
                                 (+ (plist-get lispm-ui-form--geometry :control) lispm-ui-form-width
                                    (min (cdr case) (/ lispm-ui-form-width 2))))))
                  (kill-buffer buffer))))
            ;; Shown where its window is titled with it, it shows no title.
            (setq lispm-ui-form-show-header nil)
            (lispm-ui-form-redraw)
            (should-not (string-match-p "^ Pet\n" (buffer-string)))
            (should-not (string-match-p "TAB goes" (buffer-string)))))
      (kill-buffer buffer))))

;; Keys go through the command loop, which moves point after each
;; command out of what is displayed otherwise, as a field's padding.
(ert-deftest lispm-ui-test-form-typing ()
  "What is typed into a form, key by key, goes where point is: a text
field keeps what is typed together, its blanks too, and point does not
wander into its padding; a text area takes its lines."
  (let ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name")
                                    (motto :type text :label "Motto")
                                    (notes :type text-area :label "Notes" :lines 2)))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (execute-kbd-macro (kbd "R e x TAB G o o d SPC d o g C-f C-f ! TAB"))
          (execute-kbd-macro (kbd "S i t s . RET S t a y s ."))
          (should (equal (lispm-ui-form-value 'name) "Rex"))
          (should (equal (lispm-ui-form-value 'motto) "Good dog!"))
          (should (equal (lispm-ui-form-value 'notes) "Sits.\nStays."))
          ;; Typed into a text area, its text takes no face of its frame.
          (let ((area (widget-get (alist-get 'notes lispm-ui-form--widgets) :field-overlay)))
            (should-not (text-property-not-all (overlay-start area) (overlay-end area) 'face nil)))
          ;; What is shown of a field ends where its text does.
          (let ((field (alist-get 'motto lispm-ui-form--widgets)))
            (should (eq (get-text-property (widget-field-text-end field) 'invisible) t))
            (should-not (get-text-property (1- (widget-field-text-end field)) 'invisible))))
      (kill-buffer buffer))))

(defun lispm-ui-test--form-shown (key)
  "What the text field KEY of the form in this buffer shows of its text."
  (let ((field (alist-get key lispm-ui-form--widgets))
        (shown ""))
    (dotimes (i (- (widget-field-text-end field) (widget-field-start field)))
      (let ((position (+ (widget-field-start field) i)))
        (unless (get-text-property position 'invisible)
          (setq shown (concat shown (string (char-after position)))))))
    shown))

(ert-deftest lispm-ui-test-form-long-text ()
  "A text field is as wide as the form's fields, whatever is pasted into it:
it keeps to one line, shows what its width holds, scrolled to show
point while point is in it, and its start once point has left it."
  (let ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name")
                                    (motto :type text :label "Motto"))))
        (text "abcdefghij0123456789ABCDEFGHIJ0123456789klmnopqrst")
        (room (1- lispm-ui-form-width)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (lispm-ui-test--form-field 'name)
          (kill-new (concat text "\n"))
          (execute-kbd-macro (kbd "C-y"))
          ;; The line break pasted is taken out: the field stays one line.
          (should (equal (lispm-ui-form-value 'name) text))
          (let ((field (alist-get 'name lispm-ui-form--widgets)))
            (should-not (string-match-p "\n" (buffer-substring (widget-field-start field)
                                                               (widget-field-end field))))
            ;; Its end is shown, as much as fits, point after it.
            (should (= (point) (widget-field-text-end field)))
            (should (equal (lispm-ui-test--form-shown 'name) (substring text (- room))))
            ;; Back at its start, its start is shown.
            (execute-kbd-macro (kbd "C-a"))
            (should (= (point) (widget-field-start field)))
            (should (equal (lispm-ui-test--form-shown 'name) (substring text 0 room)))
            ;; Moved past what is shown, it scrolls by as much.
            (execute-kbd-macro (make-vector (1+ room) ?\C-f))
            (should (equal (lispm-ui-test--form-shown 'name) (substring text 1 (1+ room))))
            ;; Drawn again, it still shows point.
            (lispm-ui-form-redraw)
            (should (equal (lispm-ui-test--form-shown 'name) (substring text 1 (1+ room)))))
          ;; Left, it shows its start.
          (execute-kbd-macro (kbd "TAB"))
          (should (equal (lispm-ui-test--form-shown 'name) (substring text 0 room)))
          ;; Back at its end, text taken away brings back what was
          ;; scrolled out.
          (lispm-ui-test--form-field 'name)
          (execute-kbd-macro (kbd "C-e"))
          (should (equal (lispm-ui-test--form-shown 'name) (substring text (- room))))
          (execute-kbd-macro (make-vector 30 ?\d))
          (should (equal (lispm-ui-form-value 'name) (substring text 0 20)))
          (should (equal (lispm-ui-test--form-shown 'name) (substring text 0 20))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-accessors ()
  "What a form shows is read by its accessors, from its buffer or another."
  (let ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name")))))
    (unwind-protect
        (progn
          (should (equal (lispm-ui-form-title buffer) "Pet"))
          (should (assq 'name (lispm-ui-form-widgets buffer)))
          (should (plist-get (lispm-ui-form-geometry buffer) :right))
          (with-current-buffer buffer
            (should (equal (lispm-ui-form-title) "Pet"))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-password ()
  "A password is typed into a field showing stars, never its text, drawn
again too; its value is what was typed, a star or a blank in it kept,
the line break of a paste taken out."
  (let* ((submitted nil)
         (buffer (lispm-ui-form "Account" '((user :type text :label "User")
                                            (password :type password :label "Password"))
                                :values '((password . "old"))
                                :on-submit (lambda (values) (setq submitted values)))))
    (unwind-protect
        (with-current-buffer buffer
          (should (memq 'password lispm-ui-form-types))
          (should (equal (lispm-ui-test--form-text 'password) "***"))
          ;; As wide as a text field, its padding one blank.
          (let ((field (alist-get 'password lispm-ui-form--widgets)))
            (should (equal (get-text-property (1- (widget-field-end field)) 'display)
                           `(space :align-to (,(plist-get lispm-ui-form--geometry :right))))))
          (should (string-match-p "Password: \\*\\*\\*" (buffer-string)))
          (should (equal (lispm-ui-form-value 'password) "old"))
          (let ((field (alist-get 'password lispm-ui-form--widgets)))
            (delete-region (widget-field-start field) (widget-field-text-end field)))
          (lispm-ui-test--form-type 'password " a*b\nc")
          (should (equal (lispm-ui-form-value 'password) " a*bc"))
          (should (equal (lispm-ui-test--form-text 'password) "*****"))
          (lispm-ui-form-redraw)
          (should (equal (lispm-ui-test--form-text 'password) "*****"))
          (should (equal (widget-value (alist-get 'password lispm-ui-form--widgets)) " a*bc"))
          (lispm-ui-test--form-type 'user "me")
          (lispm-ui-form-submit)
          (should (equal submitted '((user . "me") (password . " a*bc")))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest lispm-ui-test-form-password-characters ()
  "A password keeps any character typed or pasted, its buffer holding stars."
  (let ((buffer (lispm-ui-form "Account" '((password :type password :label "Password"))
                               :values '((password . "ä中* "))))
        (kill-ring nil)
        (kill-ring-yank-pointer nil)
        (text "pä中* "))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (should (equal (lispm-ui-test--form-text 'password) "****"))
          (let ((field (alist-get 'password lispm-ui-form--widgets)))
            (should (equal (widget-value field) "ä中* "))
            (delete-region (widget-field-start field) (widget-field-text-end field))
            (execute-kbd-macro (vconcat text))
            (should (equal (lispm-ui-form-value 'password) text))
            (should (equal (widget-value field) text))
            (should (equal (lispm-ui-test--form-text 'password) "*****"))
            ;; A paste in the middle keeps its spaces and loses its line breaks.
            (execute-kbd-macro (kbd "C-a C-f"))
            (kill-new "é\n中\r* ")
            (execute-kbd-macro (kbd "C-y"))
            (setq text "pé中* ä中* ")
            (should (equal (lispm-ui-form-value 'password) text))
            (should (equal (widget-value field) text))
            (should (equal (lispm-ui-test--form-text 'password) (make-string (length text) ?*)))
            ;; More than its padded size still scrolls to show point.
            (execute-kbd-macro (kbd "C-e"))
            (kill-new (concat (make-string 210 ?中) " \n"))
            (execute-kbd-macro (kbd "C-y"))
            (setq text (concat text (make-string 210 ?中) " "))
            (should (equal (lispm-ui-form-value 'password) text))
            (should (equal (widget-value field) text))
            (should (equal (lispm-ui-test--form-text 'password) (make-string (length text) ?*)))
            (should (= (point) (widget-field-text-end field)))
            (should (equal (lispm-ui-test--form-shown 'password) (make-string (1- lispm-ui-form-width) ?*)))
            (lispm-ui-form-redraw)
            (setq field (alist-get 'password lispm-ui-form--widgets))
            (should (equal (widget-value field) text))
            (should (equal (lispm-ui-test--form-text 'password) (make-string (length text) ?*)))
            ;; Copying and killing the field gives only its stars.
            (copy-region-as-kill (widget-field-start field) (widget-field-text-end field))
            (should (equal (current-kill 0) (make-string (length text) ?*)))
            (kill-region (widget-field-start field) (widget-field-text-end field))
            (should (equal (current-kill 0) (make-string (length text) ?*)))
            (should (equal (widget-value field) ""))
            (should-not (lispm-ui-form-value 'password))))
      (kill-buffer buffer))))

(ert-deftest lispm-ui-test-form-on-change ()
  "A field's :on-change is called with its value each time it is changed,
and may change the others: the form is drawn again once a text's change
is done, at once after a choice; `lispm-ui-form-set' from elsewhere draws
it again at once."
  (let* ((changes nil)
         (drawn 0)
         (lispm-ui-form-drawn-hook (list (lambda () (cl-incf drawn))))
         (buffer (lispm-ui-form
                  "Server"
                  `((address :type text :label "Address"
                             :on-change ,(lambda (value)
                                           (push (cons 'address value) changes)
                                           (when (equal value "a@b")
                                             (lispm-ui-form-set 'host "mail.b"))))
                    (host :type text :label "Server")
                    (security :type choice :label "Security"
                              :choices ((tls . "SSL/TLS") (none . "None")) :value tls
                              :on-change ,(lambda (value)
                                            (push (cons 'security value) changes)
                                            (lispm-ui-form-set 'port (if (eq value 'tls) "993" "143"))))
                    (port :type text :label "Port" :value "993")
                    (keep :type check :text "Keep"
                          :on-change ,(lambda (value) (push (cons 'keep value) changes)))))))
    (unwind-protect
        (with-current-buffer buffer
          (should (= drawn 1))
          (lispm-ui-test--form-type 'address "a@")
          (should (equal changes '((address . "a@"))))
          (lispm-ui-test--form-type 'address "b")
          (should (equal (car changes) '(address . "ba@")))
          (let ((field (alist-get 'address lispm-ui-form--widgets)))
            (delete-region (widget-field-start field) (widget-field-text-end field)))
          (lispm-ui-test--form-type 'address "a@b")
          (should (equal (car changes) '(address . "a@b")))
          ;; Not drawn while the text is being changed: once it is done.
          (should (= drawn 1))
          (should lispm-ui-form--stale)
          (should (equal (lispm-ui-form-value 'host) "mail.b"))
          (should (lispm-ui-test--wait (lambda () (not lispm-ui-form--stale))))
          (should (= drawn 2))
          (should (equal (widget-value (alist-get 'host lispm-ui-form--widgets)) "mail.b"))
          (should (equal (lispm-ui-form-value 'address) "a@b"))
          ;; A choice is drawn again once, with what its :on-change set.
          (let ((lispm-ui-form-choose-function (lambda (&rest _) '(none))))
            (lispm-ui-test--form-press 'security))
          (should (equal (car changes) '(security . none)))
          (should (= drawn 3))
          (should (equal (widget-value (alist-get 'port lispm-ui-form--widgets)) "143"))
          (should-not lispm-ui-form--stale)
          (lispm-ui-test--form-press 'keep)
          (should (equal (car changes) '(keep . t)))
          ;; From elsewhere, as a reply come back, it is drawn again at
          ;; once, once for all it sets.
          (lispm-ui-form-set 'host "imap.b" 'port "995")
          (should (= drawn 5))
          (should (equal (widget-value (alist-get 'host lispm-ui-form--widgets)) "imap.b"))
          (should (equal (widget-value (alist-get 'port lispm-ui-form--widgets)) "995")))
      (kill-buffer buffer))
    (with-temp-buffer
      (should-error (lispm-ui-form-set 'host "x") :type 'user-error))))

(ert-deftest lispm-ui-test-form-keys-in-fields ()
  "The form's keys work in its text fields and text areas too, as C-c C-c
and those of a mode of its own, while what is typed there goes in."
  (let ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name")
                                       (secret :type password :label "Secret")
                                       (notes :type text-area :label "Notes" :lines 2)
                                       (kind :type choice :label "Kind" :choices ((cat . "Cat")))))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (dolist (key '(name secret notes kind))
            (lispm-ui-test--form-field key)
            (should (eq (key-binding (kbd "C-c C-c")) #'lispm-ui-form-submit))
            (should (eq (key-binding (kbd "C-c C-k")) #'lispm-ui-form-cancel))
            (should (eq (key-binding (kbd "TAB")) #'widget-forward)))
          (lispm-ui-test--form-field 'name)
          (should (eq (key-binding (kbd "C-k")) #'widget-kill-line))
          (should (eq (key-binding "a") #'self-insert-command))
          ;; The last line of a text area too.
          (let ((area (alist-get 'notes lispm-ui-form--widgets)))
            (goto-char (1- (widget-field-end area)))
            (should (eq (key-binding (kbd "C-c C-c")) #'lispm-ui-form-submit))))
      (kill-buffer buffer))))

(provide 'lispm-ui-form-input-test)
;;; lispm-ui-form-input-test.el ends here
