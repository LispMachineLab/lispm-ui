;;; lispm-ui-test-support.el --- Fixtures shared by UI tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Provide a common environment and helpers for rendering and input tests.

;;; Code:

(require 'ert)
(require 'hl-line)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'wid-edit)
(require 'lispm-ui)
(require 'lispm-kit-i18n-check)

;; Stubbing a subr with `cl-letf' makes Emacs install a trampoline for that
;; subr to be called from compiled code, which takes seconds the first time
;; in a process for each subr.  The tests stub subrs, and what they stub is
;; called from Emacs Lisp, which reads the stubs.
(setq native-comp-enable-subr-trampolines nil)
(when (boundp 'comp-enable-subr-trampolines)
  (setq comp-enable-subr-trampolines nil))

(defconst lispm-ui-test--directory
  (file-name-as-directory
   (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name))))
  "The directory of LispM UI's sources.")

(defun lispm-ui-test--wait (predicate &optional seconds)
  "Run the event loop until PREDICATE holds or SECONDS (default 5) pass."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defmacro lispm-ui-test--with-faces-uncoloured (&rest body)
  "Run BODY with LispM UI's text faces in no colour of their own, as
before a palette colours them: what is drawn then takes its colours from
the palette alone, whatever tests before coloured the faces in."
  (declare (indent 0))
  `(let ((saved (mapcar (lambda (face) (cons face (face-attribute face :foreground)))
                        (seq-filter #'facep '(lispm-ui-title lispm-ui-list lispm-ui-small
                                                             lispm-ui-menu-item lispm-ui-menu-item-highlight
                                                             lispm-ui-menu-item-disabled)))))
     (unwind-protect
         (progn
           (dolist (entry saved) (set-face-attribute (car entry) nil :foreground 'unspecified))
           ,@body)
       (dolist (entry saved) (set-face-attribute (car entry) nil :foreground (cdr entry))))))

(defmacro lispm-ui-test--with-theme (colors &rest body)
  "Run BODY with the theme's faces giving COLORS, (CONTENT TEXT DIM
ACCENT), LispM UI's palette, its faces and its hooks as they are kept
apart from the rest of Emacs."
  (declare (indent 1))
  `(pcase-let ((`(,content ,text ,dim ,accent) ,colors))
     (let ((lispm-ui-current-palette nil)
           (lispm-ui-palette-generation 0)
           (lispm-ui-palette-functions nil)
           (lispm-ui-palette-changed-hook nil)
           (faces (mapcar (lambda (face) (cons face (copy-sequence (face-all-attributes face))))
                          '(lispm-ui-title lispm-ui-title-inactive lispm-ui-small lispm-ui-field lispm-ui-field-focused
                            lispm-ui-button lispm-ui-button-pressed))))
       (cl-letf (((symbol-function 'face-background)
                  (lambda (face &rest _) (and (eq face 'default) content)))
                 ((symbol-function 'face-foreground)
                  (lambda (face &rest _)
                    (pcase face ('default text) ('shadow dim) ('font-lock-constant-face accent)))))
         (unwind-protect (progn ,@body)
           (pcase-dolist (`(,face . ,attributes) faces)
             (apply #'set-face-attribute face nil
                    (apply #'append (mapcar (pcase-lambda (`(,key . ,value)) (list key value))
                                            attributes)))))))))

(defmacro lispm-ui-test--keeping-faces (faces &rest body)
  "Run BODY, then give FACES back the attributes they had before it."
  (declare (indent 1))
  `(let ((kept (mapcar (lambda (face) (cons face (copy-sequence (face-all-attributes face))))
                       ,faces)))
     (unwind-protect (progn ,@body)
       (pcase-dolist (`(,face . ,attributes) kept)
         (apply #'set-face-attribute face nil
                (apply #'append (mapcar (pcase-lambda (`(,key . ,value)) (list key value))
                                        attributes)))))))

(defun lispm-ui-test--text-fills (svg)
  "Return the text SVG holds, each piece with the colour it is drawn in."
  (mapcar (lambda (text) (cons (dom-text text) (dom-attr text 'fill)))
          (dom-by-tag svg 'text)))

(defmacro lispm-ui-test--on-tty (&rest body)
  "Run BODY as on a text terminal, in a classic palette."
  (declare (indent 0))
  `(let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
     (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
       ,@body)))

(defun lispm-ui-test--pixel (svg x y)
  "Return the colour SVG paints the pixel at X, Y with, upcased, or nil.
Only rectangles count, the last painted over the pixel winning, as the
drawing functions draw their pixels as rectangles."
  (let ((color nil))
    (dolist (node (dom-children svg))
      (when (and (consp node) (eq (dom-tag node) 'rect))
        (let ((x0 (dom-attr node 'x)) (y0 (dom-attr node 'y))
              (fill (dom-attr node 'fill)))
          (when (and (numberp x0) (stringp fill) (not (equal fill "none"))
                     (<= x0 (+ x 0.5) (+ x0 (dom-attr node 'width)))
                     (<= y0 (+ y 0.5) (+ y0 (dom-attr node 'height))))
            (setq color (upcase fill))))))
    color))

(defun lispm-ui-test--size (svg)
  "Return the width and height of SVG as a cons."
  (cons (dom-attr svg 'width) (dom-attr svg 'height)))

(defun lispm-ui-test--form-field (key)
  "Move to the start of the field KEY of the form in this buffer."
  (let ((widget (alist-get key lispm-ui-form--widgets)))
    (goto-char (or (widget-field-start widget) (widget-get widget :from)))))

(defun lispm-ui-test--form-type (key text)
  "Type TEXT into the field KEY of the form in this buffer."
  (lispm-ui-test--form-field key)
  (insert text))

(defun lispm-ui-test--form-press (key &optional nth)
  "Press the NTH (default first) widget of the field KEY, as Return would."
  (let ((widgets (seq-filter (lambda (widget) (eq (widget-get widget :lispm-form-key) key))
                             (lispm-ui-test--form-buttons))))
    (widget-apply-action (nth (or nth 0) widgets))))

(defun lispm-ui-test--form-buttons ()
  "The buttons of the form in this buffer, in order."
  (let (buttons)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((widget (widget-at (point))))
          (unless (memq widget buttons) (push widget buttons)))
        (forward-char 1)))
    (nreverse buttons)))

(defun lispm-ui-test--form-text (key)
  "The text the field KEY of the form in this buffer holds, as it is shown."
  (let ((field (alist-get key lispm-ui-form--widgets)))
    (buffer-substring-no-properties (widget-field-start field) (widget-field-text-end field))))

(defun lispm-ui-test--form-mouse (type position &optional end)
  "Run the mouse command of TYPE at POSITION, dragged to END when given."
  (let* ((position (if (markerp position) (marker-position position) position))
         (start (list (selected-window) position '(0 . 0) 0 nil position))
         (finish (and end (list (selected-window) end '(10 . 0) 0 nil end)))
         (count (cond ((memq 'triple (event-modifiers type)) 3)
                      ((memq 'double (event-modifiers type)) 2)))
         (event (append (list type start) (when (or finish count) (list (or finish count)))))
         (last-input-event event)
         (unread-command-events (list (list 'mouse-1 start)))
         (command (key-binding (vector type) nil nil position)))
    (should (commandp command))
    (call-interactively command nil (vector event))
    (run-hooks 'post-command-hook)))

(defconst lispm-ui-test--classic '("#DDDDDD" "#000000" "#777777" "#6363CE")
  "The colours a classic theme gives a palette.")

(defun lispm-ui-test--classic-palette ()
  "Return the palette a classic theme gives."
  (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE"))

(defmacro lispm-ui-test--with-pictures (&rest body)
  "Run BODY with `folder' a folder of pictures and others: ada.png,
bob.jpg, notes.txt, a hidden .secret.png and a folder albums holding
cover.png, ada.png the latest; `picture-p' takes the pictures."
  (declare (indent 0))
  `(let* ((folder (file-name-as-directory (make-temp-file "lispm-ui-file-dialog" t)))
          (picture-p (lambda (file) (string-match-p "\\.\\(png\\|jpg\\)\\'" file)))
          (lispm-ui-choose-recent nil))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "albums" folder))
           (dolist (file '("bob.jpg" "notes.txt" ".secret.png" "albums/cover.png" "ada.png"))
             (write-region "" nil (expand-file-name file folder) nil 'silent))
           (set-file-times (expand-file-name "bob.jpg" folder) (time-subtract nil 86400))
           (set-file-times (expand-file-name "albums" folder) (time-subtract nil 3600))
           ,@body)
       (delete-directory folder t))))

(defmacro lispm-ui-test--with-file-dialog-keys (&rest body)
  "Run BODY where `lispm-ui-file-dialog' reads the events queued in
`unread-command-events', its dialog drawn nowhere.  In BODY, `shown'
holds each state of the dialog drawn, the latest first."
  (declare (indent 0))
  `(let ((shown nil))
     (cl-letf (((symbol-function 'lispm-ui-popup-graphic-p) (lambda () t))
               ;; The events queued, and no waiting for more.
               ((symbol-function 'lispm-ui-modal-read-event)
                (lambda (&optional _timeout)
                  (or (pop unread-command-events) (error "The dialog waits for more events"))))
               ((symbol-function 'lispm-ui-popup-make-frame) (lambda (&rest _) 'dialog))
               ((symbol-function 'lispm-ui-file-dialog--show)
                (lambda (_frame dialog)
                  (push (list (lispm-ui-file-dialog--dialog-directory dialog)
                              (car (lispm-ui-file-dialog--item dialog))
                              (lispm-ui-file-dialog--dialog-pressed dialog))
                        shown)))
               ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
               ((symbol-function 'lispm-ui-popup-show) #'ignore)
               ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
               ((symbol-function 'sit-for) #'ignore)
               ((symbol-function 'redisplay) #'ignore))
              ,@body)))

(provide 'lispm-ui-test-support)
;;; lispm-ui-test-support.el ends here
