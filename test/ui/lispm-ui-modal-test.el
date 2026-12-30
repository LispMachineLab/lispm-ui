;;; lispm-ui-modal-test.el --- Modal, popup and alert tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-modal

(ert-deftest lispm-ui-test-modal-key-roles ()
  "Every role of a key in a modal panel has a key the HHKB types: C-i for
Tab, C-m for Return, C-[ and C-g for Escape, DEL for Back, and C-f, C-b,
C-n and C-p for the arrows, which stay as well."
  (should (eq (lispm-ui-modal-role ?\C-i) 'next))
  (should (eq (lispm-ui-modal-role 'backtab) 'previous))
  (should (eq (lispm-ui-modal-role ?\C-m) 'confirm))
  (should (eq (lispm-ui-modal-role ?\C-\[) 'cancel))
  (should (eq (lispm-ui-modal-role ?\C-g) 'cancel))
  (should (eq (lispm-ui-modal-role ?\M-.) 'cancel))
  (should (eq (lispm-ui-modal-role ?\d) 'back))
  (should (eq (lispm-ui-modal-role ?\s) 'press))
  (should (equal (mapcar #'lispm-ui-modal-step '(?\C-f ?\C-n tab right ?\C-b ?\C-p backtab up ?a))
                 '(1 1 1 1 -1 -1 -1 -1 nil)))
  (should-not (lispm-ui-modal-role ?a)))

(ert-deftest lispm-ui-test-modal-cycle ()
  "A focus ring wraps around; from no control it goes to the first or the
last, and it passes over the controls it is told to."
  (should (= (lispm-ui-modal-cycle 2 1 3) 0))
  (should (= (lispm-ui-modal-cycle 0 -1 3) 2))
  (should (= (lispm-ui-modal-cycle nil 1 3) 0))
  (should (= (lispm-ui-modal-cycle nil -1 3) 2))
  (should (= (lispm-ui-modal-cycle 1 4 6) 5))
  (should (= (lispm-ui-modal-cycle 0 1 4 (lambda (index) (/= index 1))) 2))
  (should-not (lispm-ui-modal-cycle 0 1 4 #'ignore))
  (should-not (lispm-ui-modal-cycle nil 1 0)))

(ert-deftest lispm-ui-test-modal-hit ()
  "A click is on a control when it lies in its rectangle, the left and top
edges in, the right and bottom out."
  (let ((layout '((a 10 10 20 10) (b 30 10 20 10) (c 0 0 0 0))))
    (should (eq (lispm-ui-modal-hit layout 10 10) 'a))
    (should (eq (lispm-ui-modal-hit layout 29 19) 'a))
    (should (eq (lispm-ui-modal-hit layout 30 10) 'b))
    (should-not (lispm-ui-modal-hit layout 50 10))
    (should-not (lispm-ui-modal-hit layout 20 20))
    (should-not (lispm-ui-modal-hit layout 0 0))
    (should-not (lispm-ui-modal-inside-p nil 0 0))))

(ert-deftest lispm-ui-test-modal-flash ()
  "A control chosen blinks for its kind's time: a button eight ticks, a
menu item three, drawn back as it was when asked."
  (let ((log nil))
    (cl-letf (((symbol-function 'sit-for) (lambda (seconds) (push (list 'wait seconds) log)))
              ((symbol-function 'redisplay) #'ignore))
      (lispm-ui-modal-flash 'button (lambda () (push 'pressed log)))
      (should (equal (reverse log) '(pressed (wait 0.133))))
      (setq log nil)
      (lispm-ui-modal-flash 'menu-item (lambda () (push 'off log)) (lambda () (push 'on log)))
      (should (equal (reverse log) '(off (wait 0.05) on))))))

(ert-deftest lispm-ui-test-modal-hold ()
  "A control held with the mouse is drawn pushed in only while the mouse
is over it, and chosen only when the button rises over it; Escape gives
up."
  (let ((draws nil))
    (cl-flet ((hold (events)
                (setq draws nil)
                (let ((unread-command-events events))
                  (lispm-ui-modal-hold (lambda (event) (eq (cadr event) 'on))
                                       (lambda (in) (push in draws))))))
      (should (hold '((mouse-movement off) (mouse-movement on) (mouse-1 on))))
      (should (equal (reverse draws) '(t nil t nil)))
      (should-not (hold '((mouse-movement off) (mouse-1 off))))
      (should (equal (reverse draws) '(t nil)))
      (should-not (hold '(escape)))
      (should (equal (reverse draws) '(t nil))))))

(ert-deftest lispm-ui-test-modal-moved-p ()
  "A move of the mouse by more than `double-click-fuzz' is a drag; less is
a hand's jitter in a click.  In a text terminal's cells, of which Emacs
reads the fuzz as eighths, a cell is a drag."
  (let ((double-click-fuzz 3))
    (should-not (lispm-ui-modal-moved-p '(3 . -3)))
    (should (lispm-ui-modal-moved-p '(4 . 0)))
    (should (lispm-ui-modal-moved-p '(0 . -4)))
    (should-not (lispm-ui-modal-moved-p nil))
    (should (lispm-ui-modal-moved-p '(1 . 0) t))
    (should (lispm-ui-modal-moved-p '(0 . -1) t))
    (should-not (lispm-ui-modal-moved-p '(0 . 0) t))
    (should-not (lispm-ui-modal-moved-p nil t)))
  (let ((double-click-fuzz 16))
    (should-not (lispm-ui-modal-moved-p '(2 . 0) t))
    (should (lispm-ui-modal-moved-p '(3 . 0) t))))

;;;; lispm-ui-popup, lispm-ui-alert

(ert-deftest lispm-ui-test-popups-fall-back ()
  "Without a palette, or a display to pop up on, an alert asks in the
minibuffer, a letter a button, as LispM UI's alert does by default."
  (should (eq lispm-ui-alert-function #'lispm-ui-alert-default))
  (should-not (lispm-ui-popup-available-p))
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
    (should-not (lispm-ui-popup-available-p)))
  (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?s "Save"))))
    (should (eq (lispm-ui-alert-default 'caution "Save?" '(("Cancel" cancel cancel)
                                                           ("Save" save default)))
                'save))
    (should (eq (lispm-ui-alert 'caution "Save?" '(("Cancel" cancel cancel) ("Save" save default)))
                'save))))

(ert-deftest lispm-ui-test-confirm-by-default ()
  "A question to agree to is an alert once LispM UI has a palette to draw
it in, or an interface draws alerts its own way; before, it is asked as
yes or no, as LispM UI asked before it drew alerts."
  (let ((asked nil))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push (cons 'yes-or-no prompt) asked) t))
              ((symbol-function 'read-multiple-choice)
               (lambda (prompt choices &rest _) (push (cons 'choice prompt) asked) (cadr choices))))
      (let ((lispm-ui-current-palette nil))
        (should-not (lispm-ui--alert-shown-p))
        (should (lispm-ui-confirm "Delete Ada?" nil "Delete"))
        (should (equal (car asked) '(yes-or-no . "Delete Ada? "))))
      (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
        (should (lispm-ui--alert-shown-p))
        ;; No display to pop up on: the alert itself asks in the minibuffer.
        (should (lispm-ui-confirm "Delete Ada?" nil "Delete"))
        (should (equal (car asked) '(choice . "Delete Ada?"))))
      (let ((lispm-ui-current-palette nil)
            (lispm-ui-alert-function (lambda (&rest _) t)))
        (should (lispm-ui--alert-shown-p)))
      (let ((lispm-ui-alert-function nil)
            (lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
        (should-not (lispm-ui--alert-shown-p))))))

(ert-deftest lispm-ui-test-popup-holds-size ()
  "A popup frame keeps the size it was given as its font changes, when
Emacs sizes a frame anew to whole lines and columns of the new font, no
less than its window's minimum: the popup's buffer asks its window for a
line and a column, not four lines and ten columns, and has its frame
sized back."
  (with-temp-buffer
    (setq-local mode-line-format nil)
    (lispm-ui-popup-hold-size)
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (should (= (window-min-size nil nil nil t) (frame-char-height)))
      (should (= (window-min-size nil t nil t) (frame-char-width)))))
  (let ((frame (selected-frame))
        (text '(80 . 25))
        (sized nil))
    (cl-letf (((symbol-function 'set-frame-size)
               (lambda (_frame width height &optional _pixelwise)
                 (push (cons width height) sized)
                 (setq text (cons width height))))
              ((symbol-function 'frame-text-width) (lambda (&optional _frame) (car text)))
              ((symbol-function 'frame-text-height) (lambda (&optional _frame) (cdr text))))
      (unwind-protect
          (progn
            ;; A frame `lispm-ui-popup-set-size' never sized is left alone.
            (lispm-ui-popup--keep-size (selected-window))
            (should-not sized)
            (lispm-ui-popup-set-size frame 256 24)
            (should (equal sized '((256 . 24))))
            ;; A larger font: Emacs made it whole columns, and four lines.
            (setq text '(288 . 76) sized nil)
            (lispm-ui-popup--keep-size (selected-window))
            (should (equal sized '((256 . 24))))
            (setq sized nil)
            (lispm-ui-popup--keep-size (selected-window))
            (should-not sized))
        (set-frame-parameter frame 'lispm-ui-popup-size nil)))))

(ert-deftest lispm-ui-test-popup-make-frame-initial-size ()
  "Popup frames accept initial pixel or cell dimensions at creation time."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
        (captured nil)
        (frame-params nil)
        (created-buffers nil))
    (unwind-protect
        (cl-letf (((symbol-function 'make-frame)
                   (lambda (params)
                     (setq captured params)
                     'fake-frame))
                  ((symbol-function 'set-frame-parameter)
                   (lambda (_f key val) (push (cons key val) frame-params)))
                  ((symbol-function 'frame-root-window) (lambda (_) 'fake-win))
                  ((symbol-function 'set-window-buffer)
                   (lambda (_w buf) (push buf created-buffers)))
                  ((symbol-function 'set-window-dedicated-p) #'ignore)
                  ((symbol-function 'set-window-fringes) #'ignore)
                  ((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil)))
          (lispm-ui-popup-make-frame 'parent)
          (should (equal (alist-get 'width captured) 20))
          (should (equal (alist-get 'height captured) 2))
          (should-not (assq 'lispm-ui-popup-size frame-params))
          (lispm-ui-popup-make-frame 'parent 180 96)
          (should (equal (alist-get 'width captured) '(text-pixels . 180)))
          (should (equal (alist-get 'height captured) '(text-pixels . 96)))
          (should (equal (alist-get 'lispm-ui-popup-size frame-params) '(180 . 96)))
          (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
            (lispm-ui-popup-make-frame 'parent 24 8)
            (should (equal (alist-get 'width captured) 24))
            (should (equal (alist-get 'height captured) 8))))
      (dolist (buf created-buffers)
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest lispm-ui-test-popup-pgtk-skips-shadow-and-repaints ()
  "PGTK skips overlapping shadows; PGTK and X11 schedule and cancel repaints."
  (dolist (case '((pgtk nil t) (x t t) (ns t nil)))
    (pcase-let* ((`(,backend ,expect-shadow ,expect-timers) case)
                 (shadowed nil)
                 (timers nil)
                 (cancelled nil)
                 (params (list (cons 'lispm-ui-popup-size '(160 . 80)))))
      (cl-letf (((symbol-function 'frame-parent) (lambda (_) 'parent))
                ((symbol-function 'framep) (lambda (_) backend))
                ((symbol-function 'frame-live-p) (lambda (f) (eq f 'popup)))
                ((symbol-function 'frame-visible-p) (lambda (_) t))
                ((symbol-function 'frame-pixel-width) (lambda (_) 400))
                ((symbol-function 'frame-pixel-height) (lambda (_) 300))
                ((symbol-function 'frame-parameter)
                 (lambda (_f key) (alist-get key params)))
                ((symbol-function 'set-frame-parameter)
                 (lambda (_f key val) (setf (alist-get key params) val)))
                ((symbol-function 'set-frame-position) #'ignore)
                ((symbol-function 'make-frame-visible) #'ignore)
                ((symbol-function 'raise-frame) #'ignore)
                ((symbol-function 'redisplay) #'ignore)
                ((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil))
                ((symbol-function 'lispm-ui-popup--shadow)
                 (lambda (_f kind) (setq shadowed kind)))
                ((symbol-function 'run-with-timer)
                 (lambda (secs _rep fn &rest args)
                   (let ((tok (list :timer secs fn args)))
                     (push tok timers)
                     tok)))
                ((symbol-function 'timerp)
                 (lambda (obj) (eq (car-safe obj) :timer)))
                ((symbol-function 'cancel-timer)
                 (lambda (tok) (push tok cancelled)))
                ((symbol-function 'frame-root-window) (lambda (_) 'win))
                ((symbol-function 'window-buffer) (lambda (_) 'buf))
                ((symbol-function 'delete-frame) #'ignore)
                ((symbol-function 'kill-buffer) #'ignore))
        (let ((noninteractive nil))
          (lispm-ui-popup-show 'popup 10 20 'menu)
          (should (equal (not (null shadowed)) expect-shadow))
          (should (equal (not (null timers)) expect-timers))
          (lispm-ui-popup-dispose 'popup)
          (should (= (length cancelled) (length timers)))))))
  ;; Deferred repaint restores drifted size and redraws the visible frame.
  (let ((sized nil)
        (redrawn nil)
        (redisplayed nil))
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_) t))
              ((symbol-function 'frame-visible-p) (lambda (_) t))
              ((symbol-function 'frame-parameter)
               (lambda (_f key) (when (eq key 'lispm-ui-popup-size) '(180 . 96))))
              ((symbol-function 'frame-text-width) (lambda (_) 120))
              ((symbol-function 'frame-text-height) (lambda (_) 32))
              ((symbol-function 'lispm-ui-popup-set-size)
               (lambda (_f w h) (setq sized (cons w h))))
              ((symbol-function 'redraw-frame) (lambda (f) (push f redrawn)))
              ((symbol-function 'redisplay) (lambda (&optional force) (push force redisplayed))))
      (lispm-ui-popup--repaint 'popup)
      (should (equal sized '(180 . 96)))
      (should (equal redrawn '(popup)))
      (should (equal redisplayed '(t))))))

(ert-deftest lispm-ui-test-menu-open-passes-pixel-size ()
  "Opening a menu creates its popup frame at the menu's pixel dimensions."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
        (make-args nil))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil))
              ((symbol-function 'lispm-ui-menu--width) (lambda (_) 192))
              ((symbol-function 'lispm-ui-menu--content) (lambda (&rest _) " "))
              ((symbol-function 'lispm-ui-popup-make-frame)
               (lambda (parent &optional w h)
                 (setq make-args (list parent w h))
                 'popup))
              ((symbol-function 'lispm-ui-popup-fill) #'ignore)
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'lispm-ui-popup-show) #'ignore))
      (lispm-ui-menu-open '((:label "Open" :action ignore)
                            (:label "Quit" :action ignore))
                          10 20)
      (should (equal (cdr make-args) (list 192 (* 2 lispm-ui-menu-item-height)))))))

(ert-deftest lispm-ui-test-alert-text ()
  "An alert shows its message, its detail and a button per choice, framed
as Mac OS 9 framed its alerts."
  (lispm-ui-test--with-faces-uncoloured
    (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
           (lispm-ui-current-palette palette)
           (buttons '(("Don’t Save" discard nil) ("Cancel" cancel cancel) ("Save" save default)))
           (svg (lispm-ui-draw-alert palette 'caution "Save?" "Changes will be lost."
                                     buttons nil nil))
           (texts (mapcar #'dom-text (dom-by-tag svg 'text))))
      (should (seq-find (lambda (text) (string-search "Save?" text)) texts))
      (should (seq-find (lambda (text) (string-search "Changes will be lost." text)) texts))
      (cl-flet ((at (x y) (lispm-ui-test--pixel svg x y))
                (color (key) (upcase (plist-get palette key)))
                (grey (level) (upcase (lispm-ui-grey palette level))))
        (should (equal (at 0 30) (color :alert)))
        (should (equal (at 1 30) (grey #xFF)))
        (should (equal (at 30 1) (grey #xFF)))
        (should (equal (at 50 40) (grey #xDD)))
        (should (equal (at (- lispm-ui-alert-width 2) 30) (grey #x99)))
        (should (equal (at (- lispm-ui-alert-width 1) 30) (color :alert-dark))))
      (when (fboundp 'libxml-parse-xml-region)
        ;; The caution sign, embedded.
        (should (dom-by-tag svg 'path))))))

(ert-deftest lispm-ui-test-alert-layout ()
  "Don't Save stands apart under the message; Cancel and the default button
stand at the right, ten pixels apart, the default's ring twelve pixels
from the edge."
  (let* ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
         (layout (lispm-ui-alert-layout
                  "Save changes to the document before closing?" nil
                  '(("Don’t Save" discard nil) ("Cancel" cancel cancel) ("Save" save default))))
         (buttons (plist-get layout :buttons))
         (w lispm-ui-alert-width))
    (should (equal (mapcar #'cadr buttons) '(discard cancel save)))
    (pcase-let ((`(,_ ,_ ,_ ,dont ,_ ,_) (nth 0 buttons))
                (`(,_ ,_ ,_ ,cancel ,_ ,cancel-width) (nth 1 buttons))
                (`(,_ ,_ ,_ ,save ,_ ,save-width) (nth 2 buttons)))
      (should (= dont (- lispm-ui-alert-text-x 4)))
      (should (= (+ save save-width 3) (- w 12)))
      (should (= (- (- save 3) (+ cancel cancel-width)) lispm-ui-alert-button-gap)))
    (cl-letf (((symbol-function 'lispm-ui-modal-over)
               (lambda (event _frame) (event-start event)))
              ((symbol-function 'frame-parameter) (lambda (&rest _) buttons)))
      (pcase-let ((`(,_ ,_ ,_ ,x ,y ,_) (nth 1 buttons)))
        (should (eq (lispm-ui-alert--button-at
                     (list 'mouse-1 (list (selected-window) 1 (cons (+ x 5) (+ y 5)) 0))
                     nil)
                    'cancel))))))

(ert-deftest lispm-ui-test-alert-widens-for-long-words ()
  "An alert whose buttons' words are too long for Mac OS 9's width, as in
German, is just wide enough for the button standing apart to keep clear
of Cancel; one whose words fit keeps the width."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic)))
    (cl-letf (((symbol-function 'lispm-ui-push-button-width)
               (lambda (label) (+ 24 (* 6 (length label))))))
      (should-not (plist-get (lispm-ui-alert-layout
                              "Uninstall?" nil '(("Uninstall All" all nil) ("Cancel" cancel cancel)
                                                 ("Uninstall" item default)))
                             :width))
      (let* ((layout (lispm-ui-alert-layout
                      "„Test“ deinstallieren?" nil
                      '(("Alles deinstallieren" all nil) ("Abbrechen" cancel cancel)
                        ("Deinstallieren" item default))))
             (w (plist-get layout :width))
             (buttons (plist-get layout :buttons)))
        (should (> w lispm-ui-alert-width))
        (pcase-let ((`(,_ ,_ ,_ ,apart ,_ ,apart-width) (nth 0 buttons))
                    (`(,_ ,_ ,_ ,cancel ,_ ,_) (nth 1 buttons))
                    (`(,_ ,_ ,_ ,default ,_ ,default-width) (nth 2 buttons)))
          (should (= (- cancel (+ apart apart-width)) (* 2 lispm-ui-alert-button-gap)))
          (should (= (+ default default-width 3) (- w 12))))))))

(defmacro lispm-ui-test--with-alert-keys (&rest body)
  "Run BODY where `lispm-ui-alert-default' reads the events queued in
`unread-command-events', its popup drawn nowhere.  In BODY, `draws' holds
the (PRESSED FOCUSED) of each drawing, the latest first."
  (declare (indent 0))
  `(let ((draws nil))
     (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
               ((symbol-function 'lispm-ui-alert-open) (lambda (&rest _) 'alert))
               ((symbol-function 'lispm-ui-alert--draw)
                (lambda (_frame _icon _message _detail _buttons pressed focused)
                  (push (list pressed focused) draws)))
               ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
               ((symbol-function 'sit-for) #'ignore)
               ((symbol-function 'redisplay) #'ignore))
       ,@body)))

(ert-deftest lispm-ui-test-alert-keys ()
  "An alert answers from the keyboard: Return presses its default button,
Escape its Cancel, or its default when it has none; Tab and Shift-Tab,
C-f and C-b move the focus ring from button to button, and Space presses
the button ringed; a button's own keys press it."
  (let ((buttons '(("Don’t Save" discard nil ?\M-d) ("Cancel" cancel cancel) ("Save" save default))))
    (lispm-ui-test--with-alert-keys
      (cl-flet ((answer (events &optional given)
                  (let ((unread-command-events events))
                    (lispm-ui-alert-default 'caution "Save?" (or given buttons)))))
        (should (eq (answer '(return)) 'save))
        (should (eq (answer '(?\r)) 'save))
        (should (eq (answer '(escape)) 'cancel))
        (should (eq (answer '(?\C-g)) 'cancel))
        (should (eq (answer '(escape) '(("OK" ok default))) 'ok))
        (should (eq (answer '(?\M-d)) 'discard))
        (should (eq (answer '(tab ?\s)) 'discard))
        (should (eq (answer '(tab tab ?\s)) 'cancel))
        (should (eq (answer '(?\C-f ?\C-f ?\C-f ?\s)) 'save))
        (should (eq (answer '(backtab ?\s)) 'save))
        (should (eq (answer '(?\C-b ?\C-b ?\s)) 'cancel))
        ;; Space with no button ringed presses nothing.
        (should (eq (answer '(?\s return)) 'save))
        ;; C-n and C-p ring the buttons as Tab and Shift-Tab do.
        (should (eq (answer '(?\C-n ?\s)) 'discard))
        (should (eq (answer '(?\C-p ?\s)) 'save))
        (should (eq (answer '(S-iso-lefttab ?\s)) 'save))))))

(ert-deftest lispm-ui-test-alert-nil-answers ()
  "Nil-valued buttons remain individually focusable and clickable."
  (lispm-ui-test--with-alert-keys
    (let ((buttons '(("Cancel" nil cancel ?n) ("Skip" nil nil) ("Save" t default)))
          (frame (selected-frame))
          (win (selected-window))
          (old (frame-parameter nil 'lispm-ui-popup-buttons)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-ui-alert-open)
                     (lambda (_icon _message controls &optional _detail)
                       ;; Draw a hit box for each button on a real frame.
                       (set-frame-parameter
                        frame 'lispm-ui-popup-buttons
                        (cl-loop for (label value role) in controls for x from 1
                                 collect (list label value role x 1 1)))
                       frame)))
            (cl-flet ((answer (events &optional given)
                        (let ((unread-command-events (append events '(return))))
                          (prog1 (lispm-ui-alert-default 'caution "Save?" (or given buttons))
                            (should (equal unread-command-events '(return)))))))
              (dolist (events '((escape) (7) (?n) (tab 32) (tab tab 32)))
                (should-not (answer events)))
              (should-not (answer (list (list 'down-mouse-1 (list win 1 '(1 . 1) 0))
                                        (list 'mouse-1 (list win 1 '(1 . 1) 1)))))
              ;; Dragging between two different nil-valued controls cancels
              ;; the press.  Return should still activate the third button.
              (should (answer (list (list 'down-mouse-1 (list win 1 '(1 . 1) 0))
                                    (list 'mouse-1 (list win 1 '(2 . 1) 1))
                                    'return)))
              (should-not (answer '(return) '(("Cancel" back cancel) ("None" nil default))))
              (should draws)))
        (set-frame-parameter frame 'lispm-ui-popup-buttons old)))))

(ert-deftest lispm-ui-test-alert-fallback-keys ()
  "An alert asked in the minibuffer has a letter for each button, typed
without an input method: one of its label, else of its value's name,
as for labels in Chinese, else a digit.  It is asked there even from a
timer, where Emacs would pop up a dialog box."
  (should (equal (lispm-ui--alert-keys '(("Later" later cancel) ("Restart" restart default)))
                 '((?l "Later" later) (?r "Restart" restart))))
  (should (equal (lispm-ui--alert-keys '(("Save" save) ("Same" same)))
                 '((?s "Save" save) (?a "Same" same))))
  (should (equal (mapcar #'car (lispm-ui--alert-keys
                                '(("\u7a0d\u540e" later cancel) ("\u91cd\u65b0\u542f\u52a8" restart default))))
                 '(?l ?r)))
  (should (equal (mapcar #'car (lispm-ui--alert-keys '(("\u662f" 1) ("\u5426" 2))))
                 '(?1 ?2)))
  ;; Asked from a timer, as after an agent's turn, still in the
  ;; minibuffer, never in a dialog box.
  (let ((dialog 'unset))
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (setq dialog use-dialog-box) (cadr choices))))
      (let ((use-dialog-box t))
        (should (eq (lispm-ui--alert-in-minibuffer
                     "Restart?" '(("Later" later cancel) ("Restart" restart default)) nil 'later)
                    'restart))))
    (should-not dialog)))

(ert-deftest lispm-ui-test-tty-alert ()
  "On a text terminal an alert is laid out in cells: the default button at
the right, Cancel to its left, a button coming before Cancel standing
apart under the message, none overlapping, every line as wide."
  (lispm-ui-test--on-tty
    (let* ((buttons '(("Don’t Save" discard nil) ("Cancel" cancel cancel) ("Save" save default)))
           (layout (lispm-ui-alert--text-layout
                    "Save changes to the document “notes.org” before closing?"
                    "If you don’t save, your changes will be lost." buttons))
           (w (plist-get layout :width)))
      (pcase-let ((`((,_ discard ,_ ,dx ,_ ,dw) (,_ cancel ,_ ,cx ,_ ,cw) (,_ save ,_ ,sx ,_ ,sw))
                   (plist-get layout :buttons)))
        (should (= (+ sx sw) (- w 2)))
        (should (< (+ cx cw) sx))
        (should (= dx lispm-ui-alert--text-x))
        (should (< (+ dx dw) cx)))
      (let ((lines (split-string (lispm-ui-alert--text
                                  'caution "Save changes?" "Detail." buttons nil 'cancel)
                                 "\n")))
        (should (seq-every-p (lambda (line) (= (string-width line) lispm-ui-text-alert-width)) lines))
        (should (string-match-p "\\[ Save \\]" (car (last lines 2))))))))

;;;; lispm-ui-ask

(ert-deftest lispm-ui-test-ask-in-minibuffer ()
  "Without an interface drawing them, an alert is a letter a button in the
minibuffer, quitting choosing Cancel; a question to agree to, `yes-or-no-p';
choices, completion; a file, `read-file-name', never in a dialog box."
  (let ((buttons '(("Don’t Save" discard nil) ("Cancel" cancel cancel) ("Save" save default)))
        (lispm-ui-alert-function nil)
        (lispm-ui-choose-function nil)
        (lispm-ui-choose-file-function nil)
        (asked nil))
    (should (equal (lispm-ui--alert-keys buttons) '((?d "Don’t Save" discard) (?c "Cancel" cancel)
                                                    (?s "Save" save))))
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?s "Save"))))
      (should (eq (lispm-ui-alert 'caution "Save?" buttons) 'save)))
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (signal 'quit nil))))
      (should (eq (lispm-ui-alert 'caution "Save?" buttons) 'cancel)))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push (list prompt use-dialog-box) asked) t)))
      (should (lispm-ui-confirm "Delete Ada?" "Her memory goes too." "Delete"))
      (should (equal asked '(("Delete Ada? Her memory goes too. " nil)))))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Big")))
      (should (equal (lispm-ui-choose '((small . "Small") (big . "Big")) 'small) '(big))))
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (prompt directory &rest _) (push (list prompt directory use-dialog-box) asked)
                 (expand-file-name "lispm-ui.el" lispm-ui-directory))))
      (setq asked nil)
      (should (equal (lispm-ui-choose-file :directory lispm-ui-directory)
                     (expand-file-name "lispm-ui.el" lispm-ui-directory)))
      (should (equal asked `(("Choose a File: " ,lispm-ui-directory nil)))))))

(ert-deftest lispm-ui-test-ask-drawn ()
  "An interface drawing what is asked is called with what was asked, and
its answer is the answer; a question to agree to is an alert, Cancel
beside the default button its ACTION names."
  (let* ((called nil)
         (lispm-ui-alert-function
          (lambda (&rest args)
            (push (cons 'alert args) called)
            (nth 1 (seq-find (lambda (button) (eq (nth 2 button) 'default)) (nth 2 args)))))
         (lispm-ui-choose-function (lambda (&rest args) (push (cons 'choose args) called) '(big)))
         (lispm-ui-choose-file-function (lambda (&rest args) (push (cons 'file args) called) "/tmp/ada.png")))
    (should (eq (lispm-ui-alert 'note "Done." '(("OK" ok default))) 'ok))
    (should (lispm-ui-confirm "Delete Ada?" nil "Delete"))
    (should (equal (car called) '(alert caution "Delete Ada?" (("Cancel" cancel cancel) ("Delete" agree default))
                                        nil)))
    (should (equal (lispm-ui-choose '((big . "Big")) nil 1 "Size") '(big)))
    (should (equal (car called) '(choose ((big . "Big")) nil 1 "Size")))
    (should (equal (lispm-ui-choose-file :title "Choose a Picture" :directory "/tmp/" :preview t) "/tmp/ada.png"))
    (should (equal (car called) '(file :title "Choose a Picture" :file nil :directory "/tmp/"
                                       :predicate nil :preview t)))))

(ert-deftest lispm-ui-test-confirm-escape ()
  "Escape never agrees even with a legacy backend treating nil as no Cancel."
  (let* ((lispm-ui-alert-function
          (lambda (_icon _message buttons _detail)
            ;; Escape, as an alert with no Cancel is dismissed by its default.
            (let ((value (lambda (role) (nth 1 (seq-find (lambda (button) (eq (nth 2 button) role))
                                                         buttons)))))
              (or (funcall value 'cancel) (funcall value 'default))))))
    (should-not (lispm-ui-confirm "Throw this note away?" "Its text will be lost." "Throw Away"))
    (should-not (lispm-ui-confirm "Delete Ada?"))))

(provide 'lispm-ui-modal-test)
;;; lispm-ui-modal-test.el ends here
