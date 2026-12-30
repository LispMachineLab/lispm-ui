;;; lispm-ui-field-menu-test.el --- Text field and menu tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-field

(defmacro lispm-ui-test--fields (&rest body)
  "Run BODY with a window's frame, ASKING, drawn inside another, and with
its field, FIELD, made: neither is a frame Emacs made, and FRAME's
minibuffer is FIELD's window once it has one.  `made' holds what
`make-frame' was given, `height' FIELD's pixel height, `placed' where
FIELD was put last, and `visible' whether it shows."
  (declare (indent 0))
  `(let ((lispm-ui-field--fields nil)
         (lispm-ui-field--before nil)
         (lispm-ui-field--echo-timer nil)
         (parameters '((asking . ((minibuffer . shared-mini)))))
         (height 15)
         (placed nil)
         (visible nil)
         (made nil)
         ;; Cleanup such as killing a buffer asks whether Emacs's own
         ;; windows are live; let it see them as Emacs does.
         (real-window-live-p (symbol-function 'window-live-p)))
     (cl-letf (((symbol-function 'make-frame)
                (lambda (params) (push params made) 'field))
               ((symbol-function 'frame-live-p)
                (lambda (frame) (and (memq frame '(asking field)) t)))
               ((symbol-function 'frame-parameter)
                (lambda (frame parameter)
                  (alist-get parameter (alist-get frame parameters))))
               ((symbol-function 'set-frame-parameter)
                (lambda (frame parameter value)
                  (setf (alist-get parameter (alist-get frame parameters)) value)))
               ((symbol-function 'modify-frame-parameters)
                (lambda (frame params)
                  (dolist (param params)
                    (setf (alist-get (car param) (alist-get frame parameters))
                          (cdr param)))))
               ((symbol-function 'frame-parent) (lambda (&rest _) 'asking))
               ((symbol-function 'frame-text-width) (lambda (&rest _) 402))
               ((symbol-function 'frame-char-height) (lambda (&rest _) 15))
               ((symbol-function 'frame-pixel-height)
                (lambda (frame) (if (eq frame 'field) height 300)))
               ((symbol-function 'minibuffer-window)
                (lambda (&optional frame)
                  (pcase (or frame 'asking)
                    ('field 'field-mini)
                    (asked (or (alist-get 'minibuffer (alist-get asked parameters))
                               'shared-mini)))))
               ((symbol-function 'window-frame)
                (lambda (window) (if (eq window 'field-mini) 'field 'asking)))
               ((symbol-function 'window-live-p)
                (lambda (window)
                  (or (eq window 'field-mini) (funcall real-window-live-p window))))
               ((symbol-function 'window-text-pixel-size) (lambda (&rest _) (cons 100 45)))
               ((symbol-function 'active-minibuffer-window) (lambda () nil))
               ((symbol-function 'selected-frame) (lambda () 'asking))
               ((symbol-function 'frame-visible-p) (lambda (&rest _) visible))
               ((symbol-function 'make-frame-visible) (lambda (&rest _) (setq visible t)))
               ((symbol-function 'make-frame-invisible) (lambda (&rest _) (setq visible nil)))
               ((symbol-function 'set-frame-width) (lambda (&rest _) nil))
               ((symbol-function 'set-frame-height)
                (lambda (frame value &rest _)
                  (when (eq frame 'field) (setq height value))))
               ((symbol-function 'set-frame-position)
                (lambda (frame x y) (when (eq frame 'field) (setq placed (list x y)))))
               ((symbol-function 'delete-frame) (lambda (&rest _) nil)))
       ,@body)))

(ert-deftest lispm-ui-test-field-is-a-child-frame-at-the-bottom ()
  "A frame drawn inside another reads from a field: a hidden,
minibuffer-only child frame of its own, as wide as it, which the frame
takes as its minibuffer window and which is kept as tall as what it
shows, at the frame's bottom; made twice, a frame has one field."
  (lispm-ui-test--fields
    (should-not (lispm-ui-field 'asking))
    (should (eq (lispm-ui-field-make 'asking) 'field))
    (should (= (length made) 1))
    (let ((params (car made)))
      (should (eq (alist-get 'parent-frame params) 'asking))
      (should (eq (alist-get 'minibuffer params) 'only))
      (should (eq (alist-get 'visibility params) nil))
      (should (equal (alist-get 'width params) '(text-pixels . 402))))
    (should (eq (lispm-ui-field 'asking) 'field))
    (should (lispm-ui-field-p 'field))
    (should-not (lispm-ui-field-p 'asking))
    ;; What it shows is 45 pixels: the field is that tall, at the bottom of
    ;; its frame.
    (should (= height 45))
    (should (equal placed '(0 255)))
    (should (eq (lispm-ui-field-make 'asking) 'field))
    (should (= (length made) 1))))

(ert-deftest lispm-ui-test-field-shows-and-hides ()
  "A field shows, as tall as what is read from it, and hides again; it is
never taller than `lispm-ui-field-max-lines', nor than the frame it is
under."
  (lispm-ui-test--fields
    (lispm-ui-field-make 'asking)
    (should-not visible)
    (lispm-ui-field-show 'asking)
    (should visible)
    (let ((lispm-ui-field-max-lines 2))
      (lispm-ui-field-show 'asking 5)
      (should (= height 30)))
    (lispm-ui-field-hide 'asking)
    (should-not visible)))

(ert-deftest lispm-ui-test-field-disposes ()
  "Disposed of, a field's frame is deleted and the frame it was the
minibuffer of reads from where it read before."
  (lispm-ui-test--fields
    (lispm-ui-field-make 'asking)
    (should (eq (frame-parameter 'asking 'minibuffer) 'field-mini))
    (lispm-ui-field-dispose 'asking)
    (should-not (lispm-ui-field 'asking))
    (should-not (lispm-ui-field-p 'field))
    (should (eq (frame-parameter 'asking 'minibuffer) 'shared-mini))
    (should-not (assq 'asking lispm-ui-field--before))))

(ert-deftest lispm-ui-test-field-takes-no-frame-with-a-minibuffer-of-its-own ()
  "A frame showing a minibuffer of its own cannot read in a field: Emacs
cannot change it, so no field is made and none is left behind."
  (lispm-ui-test--fields
    (setf (alist-get 'minibuffer (alist-get 'asking parameters)) nil)
    (cl-letf (((symbol-function 'minibuffer-window)
               (lambda (&optional _) 'asking-mini))
              ((symbol-function 'window-frame)
               (lambda (window) (if (eq window 'asking-mini) 'asking 'field))))
      (should-error (lispm-ui-field-make 'asking) :type 'user-error))
    (should-not made)
    (should-not (lispm-ui-field 'asking))))

(ert-deftest lispm-ui-test-field-echoes-a-message ()
  "A message meant for a frame with a field shows in it for
`lispm-ui-field-echo-seconds', a field as tall as the message's lines; a
frame without one shows its message as Emacs does, and so the function
returns nil either way, for Emacs to show it."
  (lispm-ui-test--fields
    (should-not (lispm-ui-field-echo "Nothing asks"))
    (should-not visible)
    (lispm-ui-field-make 'asking)
    (should-not (lispm-ui-field-echo "Your move?"))
    (should visible)
    (should (= height 15))
    (should (timerp lispm-ui-field--echo-timer))
    (cancel-timer lispm-ui-field--echo-timer)
    (setq lispm-ui-field--echo-timer nil)
    (should-not (lispm-ui-field-echo "One\ntwo\nthree"))
    (should (= height 45))))

(ert-deftest lispm-ui-test-field-setup ()
  "What is read from a frame with a field shows in that field, as tall as
what it shows, and is kept so as what it shows changes."
  (lispm-ui-test--fields
    (lispm-ui-field-make 'asking)
    (with-temp-buffer
      (lispm-ui-field-setup))
    (should visible)
    (should (= height 45))))

(ert-deftest lispm-ui-test-field-arranges-messages-and-reads ()
  "Turned on, messages and what is read are shown in fields; turned off,
they are Emacs's again."
  (let ((set-message-functions nil)
        (minibuffer-setup-hook nil)
        (minibuffer-exit-hook nil))
    (lispm-ui-field-enable)
    (lispm-ui-field-enable)
    (should (eq (car set-message-functions) #'lispm-ui-field-echo))
    (should (= (length set-message-functions) 1))
    (should (memq #'lispm-ui-field-setup minibuffer-setup-hook))
    (should (memq #'lispm-ui-field-exit minibuffer-exit-hook))
    (should (= (length minibuffer-setup-hook) 1))
    (lispm-ui-field-disable)
    (should-not set-message-functions)
    (should-not minibuffer-setup-hook)
    (should-not minibuffer-exit-hook)))

;;;; lispm-ui-menu

(defconst lispm-ui-test--dark '("#282a36" "#f8f8f2" "#6272a4" "#bd93f9")
  "The colours a dark theme gives a palette.")

(ert-deftest lispm-ui-test-modal-typed-p ()
  "A character or a function key was typed; a mouse event was not, nor the
symbol of the part of the frame one comes over."
  (should (lispm-ui-modal-typed-p ?a))
  (should (lispm-ui-modal-typed-p 'return))
  (should (lispm-ui-modal-typed-p 'f10))
  (should-not (lispm-ui-modal-typed-p 'mode-line))
  (should-not (lispm-ui-modal-typed-p '(mouse-1 nil)))
  (should-not (lispm-ui-modal-typed-p nil)))

(ert-deftest lispm-ui-test-menu-falls-back ()
  "Without a palette, or a display to pop up on, a menu asks in the
minibuffer, its submenus' items after their labels, and runs what is
chosen; choices are read there too, as LispM UI reads them by default."
  (should (eq lispm-ui-choose-function #'lispm-ui-choose-default))
  (let ((ran nil) (offered nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (setq offered (mapcar #'car choices)) "More › Two")))
      (should (equal (plist-get (lispm-ui-menu `((:label "One" :action ignore)
                                                 (:label "Off" :action ignore :enabled nil)
                                                 separator
                                                 (:label "More" :submenu ((:label "Two" :action ,(lambda () (setq ran t)))))))
                                :label)
                     "Two"))
      (should ran)
      (should (equal offered '("One" "More › Two")))))
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Big")))
    (should (equal (lispm-ui-choose '((small . "Small") (big . "Big")) 'small) '(big)))))

(ert-deftest lispm-ui-test-choose-in-a-menu ()
  "Where a menu can be drawn, choices are its items, the current one
checked, opened under the place they are chosen for; the item chosen
gives its value, child-frame offsets are translated to the top or bound
parent frame, top-clipped rows adjust their drop, and nil point
positions fall back to the mouse position."
  (let ((offered nil)
        (parent-saw nil)
        (vis-result t)
        (posn-result 'posn-42))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
              ((symbol-function 'lispm-ui-menu-choose)
               (lambda (items &rest place)
                 (setq offered (cons items place)
                       parent-saw lispm-ui-menu-parent)
                 (nth 1 items))))
      (with-temp-buffer
        (should (equal (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small) '(big)))
        (should (equal (car offered) '((:label "Small" :value small :checked t)
                                       (:label "Big" :value big :checked nil)))))
      (cl-letf (((symbol-function 'window-frame) (lambda (_w) 'inner-frame))
                ((symbol-function 'framep) (lambda (f) (memq f '(inner-frame outer-frame screen-frame))))
                ((symbol-function 'frame-live-p) (lambda (f) (memq f '(inner-frame outer-frame screen-frame))))
                ((symbol-function 'frame-parent)
                 (lambda (f)
                   (pcase f
                     ('inner-frame 'outer-frame)
                     ('outer-frame 'screen-frame))))
                ((symbol-function 'frame-position)
                 (lambda (f)
                   (pcase f
                     ('inner-frame '(10 . 24))
                     ('outer-frame '(100 . 200))
                     (_ '(0 . 0)))))
                ((symbol-function 'window-inside-pixel-edges) (lambda (_w) '(4 6 300 400)))
                ((symbol-function 'pos-visible-in-window-p) (lambda (pt _w &optional _p) (and (eql pt 42) vis-result)))
                ((symbol-function 'posn-at-point) (lambda (pt _w) (and (eql pt 42) posn-result)))
                ((symbol-function 'posn-x-y)
                 (lambda (p)
                   (pcase p
                     ('posn-42 '(15 . 30))
                     (_ '(50 . 60))))))
        (with-temp-buffer
          ;; Unbound parent walks up to top-level screen-frame.
          (let ((lispm-ui-menu-parent nil))
            (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small 42)
            (should (eq parent-saw 'screen-frame))
            (should (equal (cdr offered) (list (+ 10 100 4 15)
                                               (+ 24 200 6 30 lispm-ui-button-height)))))
          ;; Explicitly bound ancestor frame still translates descendant offsets.
          (let ((lispm-ui-menu-parent 'screen-frame))
            (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small 42)
            (should (eq parent-saw 'screen-frame))
            (should (equal (cdr offered) (list (+ 10 100 4 15)
                                               (+ 24 200 6 30 lispm-ui-button-height)))))
          ;; Partially top-clipped row (rtop = 8) subtracts clipped pixels from button height.
          (setq vis-result '(15 0 8 0 12 0))
          (let ((lispm-ui-menu-parent nil))
            (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small 42)
            (should (equal (cdr offered) (list (+ 10 100 4 15)
                                               (+ 24 200 6 30 (- lispm-ui-button-height 8))))))
          ;; When posn-at-point returns nil despite non-nil visibility, fall back to mouse event start.
          (setq posn-result nil)
          (let ((lispm-ui-menu-parent nil)
                (mouse-ev (list 'down-mouse-1 (list (selected-window) 42 '(50 . 60) 0))))
            (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small mouse-ev)
            (should (equal (cdr offered) (list (+ 10 100 4 50)
                                               (+ 24 200 6 60)))))))
      (cl-letf (((symbol-function 'lispm-ui-menu-choose) #'ignore))
        (should-not (lispm-ui-choose-default '((small . "Small")) nil))))))

(defmacro lispm-ui-test--with-menu-keys (&rest body)
  "Run BODY where menus read the events queued in `unread-command-events',
drawn nowhere.  In BODY, `opened' lists the items of each level opened,
the latest first."
  (declare (indent 0))
  `(let ((opened nil))
     (cl-letf (((symbol-function 'lispm-ui-menu--level)
                (lambda (items x y &optional _align)
                  (push items opened)
                  (list :frame nil :items items :width 100 :highlight nil :x (or x 0) :y (or y 0))))
               ((symbol-function 'lispm-ui-menu--draw-level) #'ignore)
               ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
               ((symbol-function 'sit-for) #'ignore)
               ((symbol-function 'redisplay) #'ignore))
       ,@body)))

(ert-deftest lispm-ui-test-menu-keys-choose ()
  "A menu is walked from the keyboard: opened from it, it starts on its
first item; C-n and C-p pass over separators and what cannot be chosen;
a letter goes to the item it starts; C-f enters the submenu of the item
it is on, as Return does, and C-b leaves it; Return chooses, Escape and
C-g cancel.  Walking the menu bar, C-b and C-f at the top level step to
the menus beside it."
  (let ((items '((:label "Undo" :action ignore) separator (:label "Cut" :action ignore :enabled nil)
                 (:label "Paste" :action ignore)
                 (:label "More" :submenu ((:label "Inner" :action ignore) (:label "Other" :action ignore))))))
    (lispm-ui-test--with-menu-keys
      (cl-flet ((choose (events)
                  (let ((unread-command-events events)
                        (last-input-event ?\C-c))
                    (plist-get (lispm-ui-menu-choose items 0 0) :label))))
        (should (equal (choose '(return)) "Undo"))
        (should (equal (choose '(?\C-n return)) "Paste"))
        (should (equal (choose '(?\C-n ?\C-n ?\C-n return)) "Undo"))
        ;; Return on an item holding a submenu enters it.
        (should (equal (choose '(?\C-p return return)) "Inner"))
        (should (equal (choose '(?p return)) "Paste"))
        (should (equal (choose '(?m ?\C-f return)) "Inner"))
        (should (equal (choose '(?m ?\C-f ?\C-n return)) "Other"))
        (should (equal (choose '(?m ?\C-f ?\C-b ?\C-p return)) "Paste"))
        (should (equal (choose '(?m return return)) "Inner"))
        (should-not (choose '(escape)))
        (should-not (choose '(?\C-g)))
        (let ((lispm-ui-menu-bar-step t))
          (should (eql (catch 'lispm-ui-menu-bar-step (choose '(?\C-b))) -1))
          (should (eql (catch 'lispm-ui-menu-bar-step (choose '(?\C-f))) 1))
          (should (equal (catch 'lispm-ui-menu-bar-step (choose '(?m ?\C-f return))) "Inner")))))))

(ert-deftest lispm-ui-test-menu-outside-click ()
  "Hand the opener exactly one complete outside click, consuming its release."
  (lispm-ui-test--with-menu-keys
    (let* ((noninteractive nil)
           (pos (list (selected-frame) 'tab-bar '(40 . 4) 100))
           (down (list 'double-down-mouse-1 pos 2))
           (up (list 'double-mouse-1 pos 2))
           (last-input-event down)
           (calls nil)
           (lispm-ui-menu-outside-click-function
            (lambda (press release) (push (list press release) calls))))
      (cl-letf (((symbol-function 'display-graphic-p) #'always))
        (cl-flet ((dismiss (event)
                    (let ((unread-command-events
                           (list 'tab-bar down (list 'mouse-movement pos) 'tab-bar event ?a 'escape)))
                      (should-not (lispm-ui-menu-choose '((:label "One" :action ignore)) 0 0))
                      unread-command-events)))
          (should (equal (dismiss up) '(?a escape)))
          (should (equal calls (list (list down up))))
          (setq calls nil)
          (should (equal (dismiss (list 'drag-mouse-1 pos pos)) '(?a escape)))
          (should (equal (dismiss 'escape) '(?a escape)))
          (should (equal (dismiss ?x) '(?x ?a escape)))
          (should-not calls))))))

(ert-deftest lispm-ui-test-menu-runs-the-item ()
  "A menu runs the action of the item chosen, a command interactively, as
a menu of its own, not a step of a menu bar walk."
  (let ((ran nil))
    (lispm-ui-test--with-menu-keys
      (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t)))
        (let ((unread-command-events '(return))
              (last-input-event ?\C-c)
              (lispm-ui-menu-bar-step t)
              (lispm-ui-menu-outside-click-function #'ignore)
              (lispm-ui-menu-small t))
          (lispm-ui-menu `((:label "Go" :action ,(lambda () (setq ran (list lispm-ui-menu-bar-step
                                                                            lispm-ui-menu-outside-click-function
                                                                            lispm-ui-menu-small))))))
          (should (equal ran '(nil nil nil))))))))

(ert-deftest lispm-ui-test-menu-text ()
  "A menu is drawn as Mac OS 9's: lit and shaded edges, items sixteen pixels
tall, separators engraved, checks marked, the item under the mouse in the
variation colour, disabled items greyed."
  (lispm-ui-test--with-faces-uncoloured
    (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
           (lispm-ui-current-palette palette)
           (items '((:label "One" :action ignore :checked t)
                    separator
                    (:label "Two" :action ignore :enabled nil)
                    (:label "Three" :action ignore)
                    (:label "More" :submenu (( :label "Four" :action ignore)))))
           (svg (lispm-ui-draw-menu palette items 200 3))
           (texts (dom-by-tag svg 'text)))
      (should (equal (car (lispm-ui-menu--rows items)) '(0 16 22 38 54)))
      (should (equal (lispm-ui-test--size svg) '(200 . 70)))
      (cl-flet ((at (x y) (lispm-ui-test--pixel svg x y))
                (ink (label) (dom-attr (seq-find (lambda (text) (string-search label (dom-text text))) texts)
                                       'fill))
                (color (key) (upcase (plist-get palette key)))
                (grey (level) (upcase (lispm-ui-grey palette level))))
        (should (equal (at 50 0) (grey #xFF)))
        (should (equal (at 0 8) (grey #xFF)))
        (should (equal (at 199 8) (grey #x99)))
        (should (equal (at 50 69) (grey #x99)))
        ;; The separator, engraved across the whole width.
        (should (equal (at 0 18) (grey #x88)))
        (should (equal (at 199 19) (grey #xFF)))
        ;; Three, under the mouse.
        (should (equal (at 50 45) (color :highlight)))
        (should (equal (at 0 45) (color :thumb-dark)))
        (should (equal (at 199 45) (color :highlight-dark)))
        (should (equal (upcase (ink "Three")) (color :highlight-text)))
        (should (equal (upcase (ink "Two")) (color :dim)))
        ;; SVG text carries non-ASCII characters as references.
        (should (ink (format "&#%d;" ?✓)))
        ;; More's submenu triangle.
        (should (equal (at 190 61) "#000000")))
      ;; The item under a y.
      (should (= (lispm-ui-menu--index-at items 40) 3))
      (should-not (lispm-ui-menu--index-at items 18))
      (should-not (lispm-ui-menu--index-at items 25))
      ;; Moving down from One skips the separator and the disabled Two.
      (should (= (lispm-ui-menu--step items 0 1) 3))
      (should (= (lispm-ui-menu--step items 3 1) 4))
      ;; A dark theme greys disabled items in its own dim colour.
      (let* ((dracula (apply #'lispm-ui-derive-palette lispm-ui-test--dark))
             (dark (lispm-ui-draw-menu dracula items 200 nil)))
        (should (equal (dom-attr (seq-find (lambda (text) (string-search "Two" (dom-text text)))
                                           (dom-by-tag dark 'text))
                                 'fill)
                       (plist-get dracula :dim)))))))

(ert-deftest lispm-ui-test-small-menu ()
  "A small menu, as the Control Strip's, has items 13 pixels tall in the
small system font, labels 15 pixels in."
  (lispm-ui-test--with-faces-uncoloured
    (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
           (lispm-ui-current-palette palette)
           (lispm-ui-menu-small t)
           (items '((:label "One" :action ignore) (:label "Two" :action ignore)))
           (svg (lispm-ui-draw-menu palette items 100 1)))
      (should (equal (lispm-ui-test--size svg) '(100 . 26)))
      (should (equal (lispm-ui-test--pixel svg 50 20) (upcase (plist-get palette :highlight))))
      (should (= (lispm-ui-menu--width items)
                 (+ 15 (lispm-ui-text-width "Two" 'lispm-ui-small) 11)))
      (should (seq-every-p (lambda (text) (= (dom-attr text 'x) 15))
                           (seq-remove (lambda (text) (string-search "&#" (dom-text text)))
                                       (dom-by-tag svg 'text)))))))

(ert-deftest lispm-ui-test-menu-icons ()
  "A menu whose items have icons shows each before its label, as Mac OS 9's
Apple menu did: the labels move over to make room."
  (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
         (lispm-ui-current-palette palette)
         (icon `(image :type png :data ,(base64-decode-string "iVBORw0KGgo=")))
         (items `((:label "Blocker" :action ignore :icon ,icon) (:label "Store" :action ignore)))
         (svg (lispm-ui-draw-menu palette items 200 nil))
         (images (dom-by-tag svg 'image)))
    (should (= (length images) 1))
    (should (= (dom-attr (car images) 'x) (lispm-ui-menu--label-x)))
    (should (seq-every-p (lambda (text) (= (dom-attr text 'x) (+ (lispm-ui-menu--label-x) 20)))
                         (dom-by-tag svg 'text)))
    (should (= (lispm-ui-menu--width items)
               (+ 20 (lispm-ui-menu--width (mapcar (lambda (item) (plist-put (copy-sequence item) :icon nil))
                                                   items)))))))

(ert-deftest lispm-ui-test-menu-highlighted-ink ()
  "The item under the mouse is drawn, its check mark and key too, in the
highlight's text colour, though the palette colours the items' face in
its text colour, as the other items are drawn."
  (lispm-ui-test--keeping-faces '(lispm-ui-menu-item lispm-ui-menu-item-highlight
                                  lispm-ui-menu-item-disabled)
    (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
           (lispm-ui-current-palette palette)
           (lit (plist-get palette :highlight-text))
           (text (plist-get palette :text)))
      (lispm-ui-menu--apply-faces)
      (should-not (equal lit text))
      ;; The check mark, the label and the key of the first, the label of
      ;; the second.
      (should (equal (mapcar #'cdr (lispm-ui-test--text-fills
                                    (lispm-ui-draw-menu palette '((:label "Open" :action ignore :checked t :key "C-o")
                                                                  (:label "Close" :action ignore))
                                                        120 0)))
                     (list lit lit lit text))))))

(ert-deftest lispm-ui-test-submenu-turns-at-the-edge ()
  "A submenu opens beside its item, or on the menu's left when the right
has no room, as Mac OS 9's did at the screen's edge."
  (let* ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
         (items '((:label "One" :action ignore) (:label "More" :submenu ((:label "Two" :action ignore)))))
         (submenu (lispm-ui-menu--submenu (nth 1 items)))
         (level (list :items items :x 100 :y 20 :width 80))
         (width (lispm-ui-menu--width submenu)))
    (should (equal (lispm-ui-menu--submenu-place level 1 submenu 1000) '(178 35 nil)))
    (should (equal (lispm-ui-menu--submenu-place level 1 submenu (+ 178 width 1)) '(102 35 right)))))

(ert-deftest lispm-ui-test-menu-keys ()
  "Key equivalents are keyboard sequences only."
  (should (lispm-ui-menu-keyboard-p (kbd "C-c a l")))
  (should-not (lispm-ui-menu-keyboard-p [C-M-drag-mouse-1]))
  (should-not (lispm-ui-menu-keyboard-p [menu-bar file open])))

(ert-deftest lispm-ui-test-menu-typed-keys ()
  "Menus are walked from the keyboard: a typed letter goes to the next
enabled item it starts, and the keys shown beside items can be typed:
no function keys, and no Super keys where no key is Super."
  (let ((items '((:label "Undo" :action ignore) separator (:label "Paste" :action ignore)
                 (:label "Print" :action ignore :enabled nil)
                 (:label " paste again" :action ignore))))
    (should (= (lispm-ui-menu--item-starting items nil ?p) 2))
    (should (= (lispm-ui-menu--item-starting items 2 ?P) 4))
    (should (= (lispm-ui-menu--item-starting items 4 ?p) 2))
    (should-not (lispm-ui-menu--item-starting items nil ?z)))
  (should (lispm-ui-menu-keyboard-p (kbd "C-x h")))
  (should (lispm-ui-menu-keyboard-p (kbd "M-RET")))
  (should-not (lispm-ui-menu-keyboard-p (kbd "<f10>")))
  (should-not (lispm-ui-menu-keyboard-p (kbd "<open>")))
  (should-not (lispm-ui-menu-keyboard-p (kbd "M-<down>")))
  (should-not (lispm-ui-menu-keyboard-p (kbd "<mouse-1>")))
  (let ((window-system 'ns) (ns-command-modifier 'meta) (ns-alternate-modifier 'none))
    (should-not (lispm-ui-menu-keyboard-p (kbd "s-a"))))
  (should (lispm-ui-menu-keyboard-p (kbd "M-c"))))

(ert-deftest lispm-ui-test-tty-menu ()
  "On a text terminal a menu is text, a line an item as wide as the menu: a
check mark before the checked, the key equivalent flush right, a rule
for a separator; the item highlighted and those disabled in their faces."
  (lispm-ui-test--on-tty
    (let* ((items `((:label "Open" :action ,(lambda () nil) :key "C-x C-f")
                    separator
                    (:label "Saved" :action ,(lambda () nil) :checked t)
                    (:label "Gone" :enabled nil)))
           (lines (split-string (lispm-ui-menu--text items 24 0) "\n")))
      (should (= (length lines) 4))
      (should (seq-every-p (lambda (line) (= (string-width line) 24)) lines))
      (should (string-match-p "\\`  Open +C-x C-f \\'" (nth 0 lines)))
      (should (equal (substring-no-properties (nth 1 lines)) (make-string 24 ?─)))
      (should (string-prefix-p "✓ Saved" (nth 2 lines)))
      (should (memq 'lispm-ui-menu-item-highlight (ensure-list (get-text-property 2 'face (nth 0 lines)))))
      (should (memq 'lispm-ui-menu-item-disabled (ensure-list (get-text-property 2 'face (nth 3 lines))))))
    (should (= (lispm-ui-menu--item-height) 1))
    (should (equal (cdr (lispm-ui-menu--rows '((:label "a") separator (:label "b")))) 3))))

(ert-deftest lispm-ui-test-choose-without-menus ()
  "Where no menu can be drawn, a pop-up menu's choices are read in the
minibuffer."
  (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'ignore)
            ((symbol-function 'completing-read) (lambda (&rest _) "Big")))
    (should (equal (lispm-ui-choose-default '((small . "Small") (big . "Big")) 'small) '(big)))))

(provide 'lispm-ui-field-menu-test)
;;; lispm-ui-field-menu-test.el ends here
