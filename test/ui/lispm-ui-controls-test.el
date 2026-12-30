;;; lispm-ui-controls-test.el --- Controls, tabs, windows and scroll bars tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-controls

(defmacro lispm-ui-test--with-controls (&rest body)
  "Run BODY in a buffer of its own, controls drawn in the classic palette."
  (declare (indent 0))
  `(let ((lispm-ui-current-palette (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE"))
         (lispm-ui-palette-generation 1)
         (lispm-ui--images (make-hash-table :test #'equal)))
     (with-temp-buffer
       ,@body)))

(ert-deftest lispm-ui-test-controls-in-buffer ()
  "Controls inserted in a buffer are buttons Tab goes between, past a
disabled push button; the control point is on is drawn focused, the one
it left plain again."
  (lispm-ui-test--with-controls
    (let ((pressed nil))
      (lispm-ui-insert-push-button "OK" (lambda () (push 'ok pressed)) :default t)
      (insert " ")
      (lispm-ui-insert-push-button "No" #'ignore :disabled t)
      (insert " ")
      (lispm-ui-insert-radio-button "Red" t (lambda () (push 'red pressed)))
      (insert " ")
      (lispm-ui-insert-check-box "Bold" nil (lambda () (push 'bold pressed)))
      (goto-char (point-min))
      (should (button-at (point)))
      (should (equal (get-text-property (point) 'lispm-ui-label) "OK"))
      (let ((ok (point)))
        (should (equal (get-text-property ok 'display) (get-text-property ok 'lispm-ui-plain)))
        (lispm-ui-show-focus)
        (should (equal (get-text-property ok 'display) (get-text-property ok 'lispm-ui-focused)))
        (should (= lispm-ui-focus ok))
        (forward-button 1)
        ;; The disabled button is passed by.
        (should (string-prefix-p " Red" (buffer-substring (1+ (point)) (line-end-position))))
        (lispm-ui-show-focus)
        (should (equal (get-text-property ok 'display) (get-text-property ok 'lispm-ui-plain)))
        (should (equal (get-text-property (point) 'display) (get-text-property (point) 'lispm-ui-focused)))
        (push-button)
        (should (equal pressed '(red)))
        (forward-button 1)
        (push-button)
        (should (equal pressed '(bold red)))))))

(ert-deftest lispm-ui-test-push-from-keyboard ()
  "Return and Space press a push button, C-m being Return as the HHKB
types it: drawn pushed in for a button's blink, then plain again, its
action called."
  (should (eq (keymap-lookup lispm-ui-push-button-map "RET") #'lispm-ui-push))
  (should (eq (lookup-key lispm-ui-push-button-map (kbd "C-m")) #'lispm-ui-push))
  (should (eq (keymap-lookup lispm-ui-push-button-map "SPC") #'lispm-ui-push))
  (lispm-ui-test--with-controls
    (let ((pressed 0) (shown nil))
      (lispm-ui-insert-push-button "OK" (lambda () (setq pressed (1+ pressed))))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'redisplay) #'ignore)
                ((symbol-function 'sit-for)
                 (lambda (seconds)
                   (push (list seconds (get-text-property (point-min) 'display)) shown))))
        (let ((last-input-event ?\r))
          (lispm-ui-push)))
      (should (= pressed 1))
      (should (equal shown (list (list (alist-get 'button lispm-ui-modal-flashes)
                                       (get-text-property (point-min) 'lispm-ui-pressed)))))
      (should (equal (get-text-property (point-min) 'display)
                     (get-text-property (point-min) 'lispm-ui-plain))))))

(ert-deftest lispm-ui-test-push-replaced-button ()
  "A refresh during a press cannot repaint or run a replacement button."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((pos (list (selected-window) 1 '(10 . 5) 0))
             (last-input-event (list 'down-mouse-1 pos))
             called)
        (insert-text-button " " 'display "One" 'lispm-ui-pressed "Down"
                            'action (lambda (_) (setq called 'one)))
        (cl-letf (((symbol-function 'lispm-ui-modal-read)
                   (lambda ()
                     (erase-buffer)
                     (insert-text-button " " 'display "Two" 'lispm-ui-pressed "Down"
                                         'action (lambda (_) (setq called 'two)))
                     (list 'mouse-1 pos))))
          (lispm-ui-push 1))
        (should-not called)
        (should (equal (get-text-property 1 'display) "Two"))))))

(ert-deftest lispm-ui-test-push-moved-button ()
  "Restore the shifted button after an edit during a keyboard press."
  (with-temp-buffer
    (let ((last-input-event ?\r) called)
      (insert-text-button " " 'display "One" 'lispm-ui-pressed "Down"
                          'action (lambda (_) (setq called t)))
      (cl-letf (((symbol-function 'sit-for)
                 (lambda (_)
                   (goto-char (point-min))
                   (insert "x"))))
        (lispm-ui-push 1))
      (should-not called)
      (should-not (get-text-property 1 'display))
      (should (equal (get-text-property 2 'display) "One")))))

(ert-deftest lispm-ui-test-press-target-and-hold ()
  "A bar button held with `lispm-ui-press' sets `lispm-ui-pressed' on its
window while the mouse stays over it, ignores `switch-frame', area
prefixes and pointer jitter, and runs its command on the first click."
  (let* ((win (selected-window))
         (btn-str (propertize " " 'lispm-ui-target '(mode-line confirm)))
         (other-str (propertize " " 'lispm-ui-target '(mode-line cancel)))
         (on-pos (list win 'mode-line '(10 . 5) 0 (cons btn-str 0) nil))
         (off-pos (list win 'mode-line '(40 . 5) 0 (cons other-str 0) nil))
         (ran 0)
         (states nil))
    (cl-letf (((symbol-function 'redisplay)
               (lambda (&rest _)
                 (push (lispm-ui-pressed-p '(mode-line confirm) win) states))))
      (let ((unread-command-events
             (list (list 'switch-frame (selected-frame))
                   'mode-line
                   (list 'mouse-movement off-pos)
                   (list 'mouse-movement on-pos)
                   'mode-line
                   (list 'mouse-1 on-pos))))
        (lispm-ui-press on-pos (lispm-ui-same-target-p on-pos)
                        (lambda () (cl-incf ran))))
      (should (= ran 1))
      (should (equal (nreverse states) '(t nil t)))
      (should-not (lispm-ui-pressed-p '(mode-line confirm) win)))))

(ert-deftest lispm-ui-test-popup-in-buffer ()
  "A pop-up menu in a buffer asks with `lispm-ui-choose', its current
choice checked, forwarding point from the keyboard or the mouse event
from the pointer, and gives its action the value chosen; nothing when
none is."
  (lispm-ui-test--with-controls
    (let ((chosen nil)
          (asked nil)
          (answer '(blue))
          (mouse-ev (list 'down-mouse-1 (list (selected-window) 1 '(12 . 8) 0))))
      (lispm-ui-insert-popup-button "Red" '((red . "Red") (blue . "Blue"))
                                    (lambda (value) (push value chosen))
                                    :current 'red :help "Colour")
      (goto-char (point-min))
      (should (eq (get-text-property (point) 'keymap) lispm-ui-push-button-map))
      (let ((lispm-ui-choose-function (lambda (&rest args) (push args asked) answer)))
        (let ((last-input-event ?\r))
          (push-button))
        (setq answer nil)
        (let ((last-input-event mouse-ev))
          (push-button)))
      (should (equal chosen '(blue)))
      (should (equal (cadr asked) '(((red . "Red") (blue . "Blue")) red 1 "Colour")))
      (should (equal (car asked) (list '((red . "Red") (blue . "Blue")) 'red mouse-ev "Colour"))))))

(ert-deftest lispm-ui-test-controls-as-text ()
  "On a text terminal controls are text: a button between brackets, the
default one in the highlight; radio buttons and check boxes in
brackets; a group box's edges in lines; the focused control ringed in
the focus colour."
  (lispm-ui-test--with-controls
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&rest _) t)))
      (let ((button (get-text-property 0 'display (lispm-ui-push-button "OK" :default t))))
        (should (equal button "[ OK ]"))
        (should (equal (plist-get (get-text-property 1 'face button) :background)
                       (lispm-ui-color :highlight))))
      (should (equal (get-text-property 0 'display (lispm-ui-radio t)) "(•)"))
      (should (equal (get-text-property 0 'display (lispm-ui-check-box nil)) "[ ]"))
      (should (equal (get-text-property 0 'display (lispm-ui-list-check-box 'mixed)) "[-]"))
      (should (equal (get-text-property 0 'display (lispm-ui-popup-button "Red")) "[ Red ▾ ]"))
      (should (equal (lispm-ui-group-edge 12 "Box") "┌─ Box ────┐"))
      (should (equal (lispm-ui-group-edge 6 nil t) "└────┘"))
      (should (equal (lispm-ui-group-side 20) "│"))
      (let ((focused (lispm-ui-text-control "[x]" t)))
        (should (equal (plist-get (get-text-property 0 'face focused) :background)
                       (lispm-ui-color :focus)))))))

;;;; lispm-ui-list

(ert-deftest lispm-ui-test-list-header ()
  "A list's headings are as wide as their columns and the sort-direction
button; a disclosure triangle is an image, or a character on a text
terminal, pointing down when open."
  (lispm-ui-test--with-controls
    (let ((header (lispm-ui-draw-list-header lispm-ui-current-palette
                                             '(("Name" 150 nil 28) ("Date Modified" 96 t 6)))))
      (should (equal (dom-attr header 'width) 262))
      (should (equal (dom-attr header 'height) lispm-ui-list-header-height)))
    (should (eq (car (get-text-property 0 'display (lispm-ui-triangle t))) 'image))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&rest _) t)))
      (should (equal (lispm-ui-triangle t) "▾"))
      (should (equal (lispm-ui-triangle nil) "▸")))))

;;;; lispm-ui-scroll

(ert-deftest lispm-ui-test-scroll-thumb ()
  "The thumb is as long as the share shown, and as far down as the start;
the arrows take the bar's bottom.  Everything shown, or a track too
short, has no thumb."
  (let ((arrows (1+ (* 2 lispm-ui-scroll-arrow))))
    (should-not (lispm-ui-scroll-thumb 400 1 1000 1 1000))
    (should-not (lispm-ui-scroll-thumb (+ 24 arrows) 1 2 1 100))
    (should (equal (lispm-ui-scroll-thumb (+ 300 arrows) 1 101 1 1001) '(0 . 30)))
    (pcase-let ((`(,top . ,length) (lispm-ui-scroll-thumb (+ 300 arrows) 901 1001 1 1001)))
      (should (= (+ top length) 300)))
    ;; A short thumb is never shorter than an arrow's box.
    (should (= (cdr (lispm-ui-scroll-thumb 400 1 2 1 100000)) 16))
    (let ((layout (lispm-ui-scroll-layout (+ 300 arrows))))
      (should (= (plist-get layout :track-length) 300))
      (should (= (plist-get layout :up) 300))
      (should (= (plist-get layout :down) (+ 300 lispm-ui-scroll-arrow))))))

(ert-deftest lispm-ui-test-scroll-bar-drawn-by-look ()
  "A scroll bar is drawn in the look in use: its own method, where it has
one, before the classic look's."
  (let ((palette (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE"))
        (lispm-ui-looks nil))
    (lispm-ui-look-define 'test-flat :family 'test-flat)
    (cl-defmethod lispm-ui-scroll-layout (height &context (lispm-ui-look (lispm-ui-look-family test-flat)))
      (plist-put (cl-call-next-method) :track 16))
    (let ((lispm-ui-look 'test-flat))
      (should (= (plist-get (lispm-ui-scroll-layout 100) :track) 16)))
    (should (= (plist-get (lispm-ui-scroll-layout 100) :track) 0))
    (dolist (thumb '((40 . 30) nil))
      (dolist (active '(t nil))
        (let ((bar (lispm-ui-draw-scroll-bar palette 300 thumb active)))
          (should (equal (dom-attr bar 'width) lispm-ui-scroll-width))
          (should (equal (dom-attr bar 'height) 300)))))))

;;;; lispm-ui-window

(ert-deftest lispm-ui-test-title-layout ()
  "A short title sits in the middle of its bar, ridges either side, the
boxes spaced as Mac OS 9 spaced them; a title too wide is narrowed,
keeping ridges either side; a bar lacking boxes gives their room to the
title; margins stand the boxes nearest the ends that far in."
  (let* ((s lispm-ui-title-box-size)
         (margin lispm-ui-title-box-margin)
         (layout (lispm-ui-title-layout 600 100)))
    (should (= (plist-get layout :title) 100))
    (should (= (plist-get layout :label-x) 250))
    (should (= (plist-get layout :start) (+ 3 s)))
    (should (= (car (nth 0 (plist-get layout :ridges))) (+ 3 s 4)))
    (should (= (plist-get layout :end) (- 600 3 s 3 s)))
    (pcase-let* ((long (lispm-ui-title-layout 300 1000))
                 (`((,a . ,b) (,c . ,d)) (plist-get long :ridges)))
      (should (< (plist-get long :title) 300))
      (should (>= (- b a) 12))
      (should (>= (- d c) 12))
      (should (> (plist-get (lispm-ui-title-layout 300 1000 '(on nil nil)) :title)
                 (plist-get long :title))))
    (let ((dialog (lispm-ui-title-layout 448 100 '(nil nil nil))))
      (should (= (plist-get dialog :start) 0))
      (should (= (plist-get dialog :end) (- 448 margin)))
      (should (= (plist-get dialog :label-x) 174)))
    (let ((wide (lispm-ui-title-layout 600 100 nil '(12 . 15))))
      (should (equal (plist-get wide :margins) '(12 . 15)))
      (should (= (plist-get wide :start) (+ 12 s))))))

(ert-deftest lispm-ui-test-title-part ()
  "A stretch of title bar is as tall as a title bar; active, it is lit
along its top over the content's black line, and its label is drawn in
the titles' face; inactive, its label is in the muted colour of the
inactive title's face, which a dark theme's bar shows as it shows no
Mac OS 9 grey."
  (let* ((palette (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE"))
         (active (lispm-ui-draw-title-part palette 200 :active t :ridges '((10 . 60)) :label "Choose"
                                           :label-x 80 :lead t :trail t))
         (inactive (lispm-ui-draw-title-part palette 200 :label "Choose" :label-x 80))
         (dark (apply #'lispm-ui-derive-palette lispm-ui-golden--dark)))
    (should (equal (dom-attr active 'height) lispm-ui-title-bar-height))
    (should (equal (dom-attr (car (dom-by-tag active 'text)) 'fill) (plist-get palette :text)))
    (should (equal (dom-attr (car (dom-by-tag inactive 'text)) 'fill) (plist-get palette :muted)))
    (should (equal (dom-attr (car (dom-by-tag (lispm-ui-draw-title-part dark 200 :label "Choose" :label-x 80)
                                              'text))
                             'fill)
                   (plist-get dark :muted)))
    (should (< (length (dom-by-tag inactive 'rect)) (length (dom-by-tag active 'rect))))))

(ert-deftest lispm-ui-test-tabs-text-wrap-width-and-actions ()
  "Narrow text rows preserve each tab action, order and selected face."
  (let ((lispm-ui-current-palette '(:muted "grey")) activated)
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
      (let* ((tabs (mapcar (lambda (label)
                            (list label (equal label "Work")
                                  'button (make-symbol "tab") 'category 'default-button
                                  'keymap button-map 'lispm-ui-label label
                                  'action (lambda (_) (setq activated label))))
                          '("Work" "Mailbox" "Character")))
             (original (copy-tree tabs))
             (text (lispm-ui-tabs tabs 15)))
        (should (equal original tabs))
        (should (= (lispm-ui-tabs-width '("Work" "Mailbox" "Character")) 30))
        (should (= (length (split-string text "\n")) 2))
        (dolist (row (split-string text "\n")) (should (= (string-width row) 15)))
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (let ((position (text-property-any (point-min) (point-max) 'lispm-ui-label "Character")))
            ;; `text-property-any' uses eq: labels above are retained verbatim.
            (unless position
              (setq position (text-property-search-forward 'lispm-ui-label "Character" #'equal))
              (setq position (prop-match-beginning position)))
            (push-button position)
            (should (equal activated "Character"))))))))

(ert-deftest lispm-ui-test-tabs-graphical-width-and-properties ()
  "Graphical rows fit their requested width without losing hit targets."
  (let (drawn)
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil))
              ((symbol-function 'lispm-ui-text-width) (lambda (text &optional _) (* 7 (length text))))
              ((symbol-function 'lispm-ui-text-fit)
               (lambda (text width &optional _) (substring text 0 (min (length text) (/ width 7)))))
              ((symbol-function 'lispm-ui-image) (lambda (_key draw) (funcall draw)))
              ((symbol-function 'lispm-ui-draw-tab)
               (lambda (_palette label width &rest _) (push label drawn) (list 'tab width)))
              ((symbol-function 'lispm-ui-draw-tab-edge)
               (lambda (_palette width) (list 'edge width))))
      (let ((row (lispm-ui-tabs '(("Work" t lispm-ui-label work)
                                  ("Mailbox" nil lispm-ui-label mailbox)
                                  ("Character" nil lispm-ui-label character)) 110)))
        (should (= (length drawn) 3))
        (should (= (length (split-string row "\n")) 2))
        (dolist (line (split-string row "\n"))
          (let ((sum 0))
            (dotimes (position (length line))
              (cl-incf sum (cadr (get-text-property position 'display line))))
            (should (= sum 110))))
        (dolist (label '(work mailbox character))
          (should (text-property-any 0 (length row) 'lispm-ui-label label row)))))))

(ert-deftest lispm-ui-test-tabs-cache-follows-look-with-unchanged-palette ()
  "Tab and pane-edge images follow the look without losing cache reuse."
  (let ((lispm-ui--images (make-hash-table :test #'equal))
        (lispm-ui-current-palette '(:chrome "grey"))
        (lispm-ui-palette-generation 0)
        tabs-drawn edges-drawn)
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil))
              ((symbol-function 'lispm-ui-text-width)
               (lambda (text &optional _) (* 7 (length text))))
              ((symbol-function 'lispm-ui-svg-image) #'identity)
              ((symbol-function 'lispm-ui-draw-tab)
               (lambda (_palette _label width &rest _)
                 (push lispm-ui-look tabs-drawn)
                 (list 'tab lispm-ui-look width)))
              ((symbol-function 'lispm-ui-draw-tab-edge)
               (lambda (_palette width)
                 (push lispm-ui-look edges-drawn)
                 (list 'edge lispm-ui-look width))))
      (let* ((classic (let ((lispm-ui-look 'classic))
                        (lispm-ui-tabs '(("Work" t)) 100)))
             (alternate (let ((lispm-ui-look 'test-alternate))
                          (lispm-ui-tabs '(("Work" t)) 100)))
             (again (let ((lispm-ui-look 'classic))
                      (lispm-ui-tabs '(("Work" t)) 100))))
        ;; Check all rendered segments, including the leading, between-tab
        ;; and trailing edges; the palette, label and geometry stayed fixed.
        (dotimes (position (length classic))
          (let ((first (get-text-property position 'display classic))
                (other (get-text-property position 'display alternate)))
            (should (eq (cadr first) 'classic))
            (should (eq (cadr other) 'test-alternate))
            (should-not (eq first other))
            (should (eq first (get-text-property position 'display again)))))
        (should (equal (nreverse tabs-drawn) '(classic test-alternate)))
        (should (= (cl-count 'classic edges-drawn) 3))
        (should (= (cl-count 'test-alternate edges-drawn) 3))))))

(ert-deftest lispm-ui-test-tabs-drawing-and-empty-row ()
  "Tabs draw the pane edge with both active and inactive geometry."
  (let ((palette (lispm-ui-derive-palette "#cccccc" "#000000" "#777777" "#0000ff")))
    (dolist (active '(nil t))
      (let ((svg (lispm-ui-draw-tab palette "Work" 80 :front active)))
        (should (= (dom-attr svg 'width) 80))
        (should (= (dom-attr svg 'height) 24))))
    (should (equal (lispm-ui-tabs nil 100) ""))))

(ert-deftest lispm-ui-test-visual-controls-popup-focus ()
  "A PC pop-up rings the label area, clear of the divider and arrows."
  (dolist (look '(win3 os2))
    (let* ((lispm-ui-look look)
           (palette (lispm-ui-look-palette look))
           (ink (plist-get palette :text)))
      (dolist (width '(80 120 160 200))
        (should (equal (lispm-ui-test--size (lispm-ui-draw-popup-button
                                             palette "Auto" width :focused t))
                       (cons width lispm-ui-button-height)))
        (cl-flet ((draw (state focused)
                    (lispm-ui-draw-popup-button palette "Auto" width
                                                :pad 2 :state state :focused focused)))
          (let* ((plain (draw nil nil))
                 (focused (draw nil t))
                 (pressed (draw 'pressed nil))
                 (disabled (draw 'disabled nil)))
            (dolist (svg (list focused pressed disabled))
              (should (equal (lispm-ui-test--size svg) (lispm-ui-test--size plain))))
            (should (equal disabled (draw 'disabled t)))
            (should (equal (dom-attr (car (last (dom-by-tag pressed 'text))) 'fill) ink))
            (let ((y (+ 6 (lispm-ui-look-metric :button-focus))))
              (dolist (x (list 8 (- width 23)))
                (should (equal (lispm-ui-test--pixel focused x y) ink))
                (should-not (equal (lispm-ui-test--pixel plain x y) ink))))
            (dotimes (dx 22)
              (let ((x (+ width -20 dx)))
                (should (equal (lispm-ui-test--pixel focused x 10)
                               (lispm-ui-test--pixel plain x 10)))))))))))

(ert-deftest lispm-ui-test-visual-controls-win3-tab-selection-and-focus ()
  "The selected tab stays open into the pane after keyboard focus moves."
  (let* ((lispm-ui-look 'win3)
         (palette (lispm-ui-look-palette 'win3)))
    (dolist (front '(t nil))
      (let ((plain (lispm-ui-draw-tab palette "Files" 96 :front front))
            (focus (lispm-ui-draw-tab palette "Files" 96 :front front :focused t)))
        (dolist (svg (list plain focus))
          (should (equal (lispm-ui-test--size svg) '(96 . 24)))
          (should (equal (lispm-ui-test--pixel svg 10 10)
                         (plist-get palette (if front :content :chrome)))))
        (should (equal (lispm-ui-test--pixel focus 4 10) (plist-get palette :text)))
        (should-not (equal (lispm-ui-test--pixel plain 4 10)
                           (lispm-ui-test--pixel focus 4 10)))))))

(ert-deftest lispm-ui-test-visual-controls-win3-track-only ()
  "A tiny bar retains thumb travel without blank or one-dot arrows."
  (let* ((lispm-ui-look 'win3)
         (palette (lispm-ui-look-palette 'win3))
         (ink (plist-get palette :outline)))
    (cl-loop for height from 12 to 17 do
             (let* ((layout (lispm-ui-scroll-layout height))
                    (first (lispm-ui-scroll-thumb height 0 100 0 1000))
                    (last (lispm-ui-scroll-thumb height 900 1000 0 1000))
                    (svg (lispm-ui-draw-scroll-bar palette height first t)))
               (should (zerop (plist-get layout :arrow)))
               (should (and first last (< (car first) (car last))))
               (should (= (car first) 1))
               (should (= (+ (car last) (cdr last)) (1- height)))
               (should (equal (lispm-ui-test--pixel svg 7 (car first)) ink))
               (should (equal (lispm-ui-test--pixel svg 7 (- height 2))
                              (plist-get palette :chrome)))))
    ;; The first two-row arrows already point in opposite directions.
    (let* ((thumb (lispm-ui-scroll-thumb 18 0 100 0 1000))
           (svg (lispm-ui-draw-scroll-bar palette 18 thumb t)))
      (dolist (y '(3 14))
        (should (equal (lispm-ui-test--pixel svg 6 y) ink)))
      (dolist (y '(2 15))
        (should-not (equal (lispm-ui-test--pixel svg 6 y) ink))))))

(ert-deftest lispm-ui-test-visual-controls-win3-short-scroll-bars ()
  "A short bar keeps separate arrows, thumb and travel for overflow."
  (let* ((lispm-ui-look 'win3)
         (palette (lispm-ui-look-palette 'win3)))
    (dolist (height '(24 32 48 64 65 200))
      (let* ((layout (lispm-ui-scroll-layout height))
             (arrow (plist-get layout :arrow))
             (down (plist-get layout :down))
             (first (lispm-ui-scroll-thumb height 0 100 0 1000))
             (last (lispm-ui-scroll-thumb height 900 1000 0 1000))
             (live (lispm-ui-draw-scroll-bar palette height first t))
             (full (lispm-ui-draw-scroll-bar palette height nil t)))
        (should-not (lispm-ui-scroll-thumb height 0 100 0 100))
        (should (equal full (lispm-ui-draw-scroll-bar palette height first nil)))
        (should (equal (lispm-ui-test--size live) (cons 16 height)))
        (should (= (plist-get layout :up) 0))
        (should (= (+ down arrow) height))
        (should (< arrow down))
        (should (and first last (< (car first) (car last))))
        (should (= arrow (car first)))
        (should (= (+ (car last) (cdr last)) down))
        (when (>= height 64) (should (= (cdr first) lispm-ui-scroll-width)))
        (dolist (y (list (/ arrow 2) (+ down (/ arrow 2))))
          (should (equal (lispm-ui-test--pixel live 7 y) (plist-get palette :outline)))
          (should-not (equal (lispm-ui-test--pixel full 7 y)
                             (lispm-ui-test--pixel live 7 y))))))))

(provide 'lispm-ui-controls-test)
;;; lispm-ui-controls-test.el ends here
