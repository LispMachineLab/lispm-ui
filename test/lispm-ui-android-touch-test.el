;;; lispm-ui-android-touch-test.el --- Touch and Android input tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Regression tests for Android / touch-screen pointer translation,
;; nested modal touch lifetimes, touch-scroll compatibility, on-screen
;; keyboard triggers, and per-field `text-conversion-style' discipline.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-ui)
(require 'lispm-ui-menu)
(require 'lispm-ui-modal)
(require 'lispm-ui-view)
(require 'lispm-ui-input)
(require 'lispm-ui-form)

(defvar touch-screen-current-tool)
(defvar touch-screen-current-timer)
(defvar touch-screen-events-received)
(defvar text-conversion-style)
(defvar overriding-text-conversion-style)

(defun lispm-ui-android-test--posn (win pt &optional xy ts)
  "Build a minimal mouse/touch position list for WIN at PT, XY, and TS."
  (list win pt (or xy '(10 . 10)) (or ts 0) nil pt '(0 . 0) nil '(0 . 0) '(1 . 1)))

(ert-deftest lispm-ui-modal-touch-hold-chooses-and-clears-tool ()
  "Touch update and release complete `lispm-ui-modal-hold' and clear tool state."
  (let* ((win (selected-window))
         (pos-over (lispm-ui-android-test--posn win 5))
         (events (list (list 'touchscreen-update (list (cons 7 pos-over)))
                       (list 'touchscreen-end (cons 7 pos-over) nil)))
         (touch-screen-current-tool (list 7 win '(10 . 10) 'mouse-drag pos-over))
         (touch-screen-current-timer nil)
         (draws nil))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (should (lispm-ui-modal-hold
               (lambda (ev) (eql (posn-point (event-end ev)) 5))
               (lambda (in) (push in draws)))))
    (should (null touch-screen-current-tool))
    (should (null lispm-ui-modal--active-touch))
    (should (equal (nreverse draws) '(t nil)))))

(ert-deftest lispm-ui-modal-touch-hold-cancels-on-canceled-end ()
  "A canceled `touchscreen-end' aborts `lispm-ui-modal-hold' and clears tool state."
  (let* ((win (selected-window))
         (pos-over (lispm-ui-android-test--posn win 5))
         (events (list (list 'touchscreen-end (cons 7 pos-over) t)))
         (touch-screen-current-tool (list 7 win '(10 . 10) 'mouse-drag pos-over)))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (should-not (lispm-ui-modal-hold
                   (lambda (_ev) t)
                   (lambda (_in) nil))))
    (should (null touch-screen-current-tool))))

(ert-deftest lispm-ui-modal-touch-ignores-secondary-finger-and-late-release ()
  "Secondary touchpoints are ignored both during and after the primary touch."
  (let* ((win (selected-window))
         (pos-over (lispm-ui-android-test--posn win 5))
         (pos-other (lispm-ui-android-test--posn win 99))
         (events (list (list 'touchscreen-begin (cons 9 pos-other))
                       (list 'touchscreen-update (list (cons 7 pos-over)
                                                       (cons 9 pos-other)))
                       (list 'touchscreen-end (cons 7 pos-over) nil)
                       ;; Secondary finger lifts after primary already ended.
                       (list 'touchscreen-end (cons 9 pos-other) nil)
                       ;; A new primary touch begins cleanly.
                       (list 'touchscreen-begin (cons 11 pos-over))
                       (list 'touchscreen-end (cons 11 pos-over) nil)))
         (seen nil))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (let ((touch-screen-current-tool (list 7 win '(10 . 10) 'mouse-drag pos-over)))
        (should (lispm-ui-modal-hold
                 (lambda (ev) (eql (posn-point (event-end ev)) 5))
                 (lambda (_in) nil)))
        (should (null touch-screen-current-tool))
        ;; Late secondary release (ID 9) must be skipped, returning ID 11's begin.
        (push (car-safe (lispm-ui-modal-read-event)) seen)
        (push (car-safe (lispm-ui-modal-read-event)) seen)))
    (should (equal (nreverse seen) '(down-mouse-1 mouse-1)))))

(ert-deftest lispm-ui-modal-touch-reused-id-cancels-pending-hold ()
  "Reused touchpoint ID cancels the pending hold and replays the new begin."
  (let* ((win (selected-window))
         (pos (lispm-ui-android-test--posn win 5))
         (events (list (list 'touchscreen-begin (cons 7 pos))))
         (touch-screen-current-tool (list 7 win '(10 . 10) 'mouse-drag pos))
         (unread-command-events nil))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (should-not (lispm-ui-modal-hold
                   (lambda (_ev) t)
                   (lambda (_in) nil))))
    (should (null touch-screen-current-tool))
    (should (equal (car-safe (car unread-command-events)) 'touchscreen-begin))))

(ert-deftest lispm-ui-modal-canceled-touch-is-not-dialog-cancel ()
  "Canceled touch yields `lispm-ui-touch-cancel' and clears held alert buttons."
  (let* ((win (selected-window))
         (pos (lispm-ui-android-test--posn win 5))
         (lispm-ui-modal--active-touch 7)
         (ev (lispm-ui-modal--normalize-touch-event
              (list 'touchscreen-end (cons 7 pos) t))))
    (should (eq ev 'lispm-ui-touch-cancel))
    (should-not (lispm-ui-modal-cancel-p ev))
    (require 'lispm-ui-alert)
    (let* ((state (lispm-ui-alert--make-state :focused 'ok :held 'ok :pressed 'ok))
           (res (lispm-ui-alert--step state ev '(("OK" ok t)) 'ok nil (lambda (_e) nil)))
           (next (car res)))
      (should (null (lispm-ui-alert--state-held next)))
      (should (null (lispm-ui-alert--state-pressed next)))
      (should (equal (cdr res) '((:redraw)))))))

(ert-deftest lispm-ui-modal-touch-recovers-when-active-contact-vanishes ()
  "Missing active ID in `touchscreen-update' cancels pending hold and clears state."
  (let* ((win (selected-window))
         (pos (lispm-ui-android-test--posn win 5))
         (events (list (list 'touchscreen-update (list (cons 9 pos)))))
         (touch-screen-current-tool (list 7 win '(10 . 10) 'mouse-drag pos))
         (lispm-ui-modal--last-tap nil))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (should-not (lispm-ui-modal-hold
                   (lambda (_ev) t)
                   (lambda (_in) nil))))
    (should (null touch-screen-current-tool))
    (should (null lispm-ui-modal--active-touch))))

(ert-deftest lispm-ui-modal-read-event-preserves-timeout-across-ignored-touches ()
  "Ignored secondary touch events do not reset the timeout deadline."
  (let* ((now 100.0)
         (waits nil)
         (win (selected-window))
         (pos (lispm-ui-android-test--posn win 5))
         (lispm-ui-modal--active-touch 7)
         (lispm-ui-modal--last-tap nil))
    (cl-letf (((symbol-function 'float-time) (lambda () now))
              ((symbol-function 'read-event)
               (lambda (&optional _p _i secs)
                 (push secs waits)
                 (setq now (+ now 0.6))
                 (list 'touchscreen-begin (cons 9 pos)))))
      (should-not (lispm-ui-modal-read-event 1.0)))
    (let ((ordered (reverse waits)))
      (should (= (length ordered) 2))
      (should (< (abs (- (nth 0 ordered) 1.0)) 0.01))
      (should (< (abs (- (nth 1 ordered) 0.4)) 0.01)))))

(ert-deftest lispm-ui-modal-read-event-float-zero-polls-once ()
  "Floating-point 0.0 timeout polls queued events once instead of returning nil."
  (let ((calls 0))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&optional _p _i _s)
                 (setq calls (1+ calls))
                 ?a)))
      (should (eql (lispm-ui-modal-read-event 0.0) ?a)))
    (should (= calls 1))))

(ert-deftest lispm-ui-modal-double-tap-requires-same-row-and-stationary-tap ()
  "Two rapid stationary taps on the same target synthesize `lispm-ui-touch-double-tap',
while adjacent rows, dragged contacts, and a third tap stay single `mouse-1'."
  (let* ((now 200.0)
         (double-click-time 500)
         (win (selected-window))
         (row1 (lispm-ui-android-test--posn win 5 '(10 . 10)))
         (row2 (lispm-ui-android-test--posn win 5 '(10 . 30)))
         (far (lispm-ui-android-test--posn win 5 '(80 . 30)))
         (events (list (list 'touchscreen-begin (cons 1 row1))
                       (list 'touchscreen-end (cons 1 row1) nil)
                       ;; Adjacent row (20px away) -> single tap.
                       (list 'touchscreen-begin (cons 2 row2))
                       (list 'touchscreen-end (cons 2 row2) nil)
                       ;; Second stationary tap on row2 -> lispm-ui-touch-double-tap.
                       (list 'touchscreen-begin (cons 3 row2))
                       (list 'touchscreen-end (cons 3 row2) nil)
                       ;; Third tap must NOT rearm another double tap.
                       (list 'touchscreen-begin (cons 4 row2))
                       ;; Dragged away and back to row2 must NOT arm double-tap.
                       (list 'touchscreen-update (list (cons 4 far)))
                       (list 'touchscreen-end (cons 4 row2) nil)
                       (list 'touchscreen-begin (cons 5 row2))
                       (list 'touchscreen-end (cons 5 row2) nil)))
         (seen nil))
    (cl-letf (((symbol-function 'float-time) (lambda () now))
              ((symbol-function 'read-event)
               (lambda (&rest _)
                 (setq now (+ now 0.05))
                 (pop events))))
      (lispm-ui-modal-with-raw-input
       (lambda ()
         (dotimes (_ 11)
           (push (car-safe (lispm-ui-modal-read-event)) seen)))))
    (should (equal (nreverse seen)
                   '(down-mouse-1 mouse-1
                                  down-mouse-1 mouse-1
                                  down-mouse-1 lispm-ui-touch-double-tap
                                  down-mouse-1 mouse-movement mouse-1
                                  down-mouse-1 mouse-1)))))

(ert-deftest lispm-ui-menu-outside-touch-requires-stationary-tap ()
  "Hand off taps but never a drag returning to the same menu title."
  (let* ((noninteractive nil)
         (double-click-time 500)
         (double-click-fuzz 3)
         (lispm-ui-modal--last-tap nil)
         (win (selected-window))
         (title (lispm-ui-android-test--posn win 5 '(10 . 10) 100))
         (near (lispm-ui-android-test--posn win 5 '(11 . 10) 110))
         (far (lispm-ui-android-test--posn win 5 '(400 . 300) 120)))
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (cl-flet ((gesture (move end &optional cancel)
                  (let ((unread-command-events
                         (list (list 'touchscreen-begin (cons 7 title))
                               (list 'touchscreen-update (list (cons 7 move)))
                               (list 'touchscreen-end (cons 7 end) cancel)
                               ?x)))
                    (should (lispm-ui-modal-mouse-down-p (lispm-ui-modal-read)))
                    (prog1 (car-safe (lispm-ui-menu--drain-outside-drag))
                      (should (equal unread-command-events '(?x)))))))
        (lispm-ui-modal-with-raw-input
         (lambda ()
           (should (eq (gesture near title) 'mouse-1))
           (should (eq (gesture near title) 'lispm-ui-touch-double-tap))
           (should-not (gesture far title))
           (should-not (gesture near far))
           (should-not (gesture near title t))))))))

(ert-deftest lispm-ui-modal-with-text-input-restores-override-before-reset ()
  "`lispm-ui-modal-with-text-input' exits override scope before suspending IME again."
  (let* ((orig-buf (generate-new-buffer " *lispm-ui-nested-tc*"))
         (tc-calls nil))
    (unwind-protect
        (with-current-buffer orig-buf
          (setq-local text-conversion-style 'action)
          (let ((overriding-text-conversion-style 'action))
            (cl-letf (((symbol-function 'set-text-conversion-style)
                       (lambda (style &optional inhibit)
                         (push (list style inhibit overriding-text-conversion-style)
                               tc-calls)
                         (setq-local text-conversion-style style))))
              (lispm-ui-modal-with-raw-input
               (lambda ()
                 (lispm-ui-modal-with-text-input
                  (lambda ()
                    (should (eq overriding-text-conversion-style 'lambda)))))))))
      (should (equal (nreverse tc-calls)
                     '((nil nil nil)
                       (action t lambda)
                       (nil nil nil)
                       (action t action))))
      (kill-buffer orig-buf))))

(ert-deftest lispm-ui-modal-nested-hold-propagates-touch-completion ()
  "Completing a nested `lispm-ui-modal-hold' clears the outer loop's active touch."
  (let* ((win (selected-window))
         (pos1 (lispm-ui-android-test--posn win 3))
         (pos2 (lispm-ui-android-test--posn win 7))
         (events (list (list 'touchscreen-begin (cons 1 pos1))
                       ;; Consumed inside nested hold:
                       (list 'touchscreen-end (cons 1 pos1) nil)
                       ;; Second gesture in the same outer modal loop:
                       (list 'touchscreen-begin (cons 2 pos2))
                       (list 'touchscreen-end (cons 2 pos2) nil)))
         (downs 0))
    (cl-letf (((symbol-function 'read-event)
               (lambda (&rest _) (pop events))))
      (should
       (eq 'second-done
           (lispm-ui-modal-run
            :initial nil
            :step (lambda (state ev)
                    (cond
                     ((lispm-ui-modal-mouse-down-p ev)
                      (setq downs (1+ downs))
                      (if (= downs 1)
                          (progn
                            (should (lispm-ui-modal-hold
                                     (lambda (_e) t) (lambda (_in) nil)))
                            (should (null lispm-ui-modal--active-touch))
                            (cons state nil))
                        (cons state nil)))
                     ((and (= downs 2) (lispm-ui-modal-mouse-up-p ev))
                      (cons state '((:return second-done))))
                     (t (cons state nil))))))))
    (should (= downs 2))
    (should (null lispm-ui-modal--active-touch))))

(ert-deftest lispm-ui-modal-run-restores-text-conversion-in-origin-buffer ()
  "`lispm-ui-modal-run' restores text conversion in its origin buffer outside override."
  (let* ((win (selected-window))
         (pos (lispm-ui-android-test--posn win 3))
         (events (list (list 'touchscreen-begin (cons 4 pos))
                       (list 'touchscreen-end (cons 4 pos) nil)))
         (orig-buf (generate-new-buffer " *lispm-ui-tc-orig*"))
         (other-buf (generate-new-buffer " *lispm-ui-tc-other*"))
         (tc-calls nil))
    (unwind-protect
        (with-current-buffer orig-buf
          (setq-local text-conversion-style 'action)
          (with-current-buffer other-buf
            (setq-local text-conversion-style 'password))
          (let ((overriding-text-conversion-style 'action))
            (cl-letf (((symbol-function 'read-event)
                       (lambda (&rest _) (pop events)))
                      ((symbol-function 'set-text-conversion-style)
                       (lambda (style &optional inhibit)
                         (push (list (current-buffer)
                                     style
                                     inhibit
                                     overriding-text-conversion-style)
                               tc-calls)
                         (setq-local text-conversion-style style))))
              (should
               (eq 'done
                   (lispm-ui-modal-run
                    :initial nil
                    :step (lambda (state ev)
                            (if (lispm-ui-modal-mouse-up-p ev)
                                (progn
                                  (set-buffer other-buf)
                                  (cons state '((:return done))))
                              (cons state nil)))))))))
      (should (equal (nreverse tc-calls)
                     (list (list orig-buf nil nil nil)
                           (list orig-buf 'action t 'action))))
      (should (eq (buffer-local-value 'text-conversion-style orig-buf) 'action))
      (should (eq (buffer-local-value 'text-conversion-style other-buf) 'password))
      (kill-buffer orig-buf)
      (kill-buffer other-buf))))

(ert-deftest lispm-ui-view-touch-scroll-tap-and-caret-preservation ()
  "`lispm-ui-view-mode' allows touch scrolling, taps once, and preserves input caret."
  (should (get 'lispm-ui-view-mouse-down 'ignored-mouse-command))
  (with-temp-buffer
    (lispm-ui-view-mode)
    (should (null text-conversion-style))
    (let ((inhibit-read-only t)
          (hits 0))
      (insert-text-button "Go" 'action (lambda (_btn) (setq hits (1+ hits))))
      (insert " ")
      (let* ((inp (lispm-ui-insert-input :value "hello"))
             (beg (marker-position (lispm-ui-input-beg-marker inp)))
             (mid (+ beg 2))
             (win (selected-window))
             (btn-down (list 'down-mouse-1 (lispm-ui-android-test--posn win 1)))
             (btn-click (list 'mouse-1 (lispm-ui-android-test--posn win 1)))
             (mid-click (list 'mouse-1 (lispm-ui-android-test--posn win mid))))
        (set-window-buffer win (current-buffer))
        ;; Desktop mouse: `<down-mouse-1>' fires once, and `<mouse-1>' does not replay
        ;; even if another command intervened between press and release.
        (lispm-ui-view-mouse-down btn-down)
        (should (= hits 1))
        (let ((last-command 'forward-char))
          (lispm-ui-view-mouse-click btn-click))
        (should (= hits 1))
        ;; Touch screen tap: `<down-mouse-1>' was skipped, so `<mouse-1>' fires once.
        (lispm-ui-view-mouse-click btn-click)
        (should (= hits 2))
        ;; Clicking the middle of an inline input preserves caret position.
        (lispm-ui-view-mouse-click mid-click)
        (should (= (point) mid))))))

(ert-deftest lispm-ui-form-per-field-text-conversion-and-release-tap ()
  "`lispm-ui-form-mode' sets conversion per field and activates release-only button taps."
  (should (get 'lispm-ui-form--mouse 'ignored-mouse-command))
  (let* ((submitted nil)
         (buf (lispm-ui-form
               "Android Form"
               '((name :type text :label "Name" :value "Alice")
                 (locked :type text :label "Locked" :read-only t :value "RO")
                 (secret :type password :label "Secret" :value "pw")
                 (notes :type text-area :label "Notes" :value "line1")
                 (ro-notes :type text-area :label "RO Notes" :read-only t :value "fixed")
                 (when :type date :label "Date" :value "2026-12-30"))
               :on-submit (lambda (vals) (setq submitted vals)))))
    (unwind-protect
        (with-current-buffer buf
          (let* ((name-w (alist-get 'name (lispm-ui-form-widgets buf)))
                 (locked-w (alist-get 'locked (lispm-ui-form-widgets buf)))
                 (pw-w (alist-get 'secret (lispm-ui-form-widgets buf)))
                 (notes-w (alist-get 'notes (lispm-ui-form-widgets buf)))
                 (ro-notes-w (alist-get 'ro-notes (lispm-ui-form-widgets buf)))
                 (input-pos (next-single-property-change (point-min) 'lispm-ui-input))
                 (btn-pos (save-excursion
                            (goto-char (point-min))
                            (and (search-forward "[OK]" nil t)
                                 (match-beginning 0)))))
            ;; Non-editable label area -> nil and OSK suppressed.
            (goto-char (point-min))
            (lispm-ui-form--keep-point)
            (should (null text-conversion-style))
            (should-not (lispm-ui-form--keyboard-at-point-p))
            ;; Read-only text widget -> nil and OSK suppressed.
            (goto-char (widget-field-start locked-w))
            (lispm-ui-form--keep-point)
            (should (null text-conversion-style))
            (should-not (lispm-ui-form--keyboard-at-point-p))
            ;; Read-only multiline text-area -> nil and OSK suppressed.
            (goto-char (widget-field-start ro-notes-w))
            (lispm-ui-form--keep-point)
            (should (null text-conversion-style))
            (should-not (lispm-ui-form--keyboard-at-point-p))
            ;; Editable single-line widget field -> `action' and OSK allowed.
            (goto-char (widget-field-start name-w))
            (lispm-ui-form--keep-point)
            (should (eq text-conversion-style 'action))
            (should (lispm-ui-form--keyboard-at-point-p))
            ;; Password widget field -> `password' and OSK allowed.
            (goto-char (widget-field-start pw-w))
            (lispm-ui-form--keep-point)
            (should (eq text-conversion-style 'password))
            (should (lispm-ui-form--keyboard-at-point-p))
            ;; Multiline text-area (`text' widget) -> t and OSK allowed.
            (goto-char (widget-field-start notes-w))
            (lispm-ui-form--keep-point)
            (should (eq text-conversion-style t))
            (should (lispm-ui-form--keyboard-at-point-p))
            ;; Non-widget `lispm-ui-input' (date) -> nil (avoid `widget-before-change'), OSK allowed.
            (should input-pos)
            (goto-char input-pos)
            (lispm-ui-form--keep-point)
            (should (null text-conversion-style))
            (should (lispm-ui-form--keyboard-at-point-p))
            ;; Desktop cancel via Escape while holding must NOT fire on subsequent release.
            (should btn-pos)
            (let* ((win (selected-window))
                   (btn-down (list 'down-mouse-1 (lispm-ui-android-test--posn win btn-pos)))
                   (btn-tap (list 'mouse-1 (lispm-ui-android-test--posn win btn-pos))))
              (set-window-buffer win buf)
              (let ((events (list ?\e)))
                (cl-letf (((symbol-function 'read-event)
                           (lambda (&rest _) (pop events))))
                  (lispm-ui-form--mouse btn-down)))
              (should lispm-ui-form--mouse-down-active)
              (lispm-ui-form--mouse btn-tap)
              (should-not submitted)
              (should-not lispm-ui-form--mouse-down-active)
              ;; A genuine release-only tap afterward fires immediately without hold.
              (cl-letf (((symbol-function 'lispm-ui-modal-hold)
                         (lambda (&rest _) (error "Release tap must not enter modal hold"))))
                (lispm-ui-form--mouse btn-tap))
              (should (equal (alist-get 'name submitted) "Alice")))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest lispm-ui-input-preserves-read-only-and-handles-return-and-osk ()
  "`lispm-ui-input' keeps buffer read-only intact, binds Return keys, and opens OSK."
  (with-temp-buffer
    (lispm-ui-view-mode)
    (let* ((inhibit-read-only t)
           (submitted nil)
           (osk-calls nil)
           (inp (lispm-ui-insert-input
                 :value "abc"
                 :on-submit (lambda (v) (setq submitted v))))
           (beg (marker-position (lispm-ui-input-beg-marker inp)))
           (map (get-text-property beg 'keymap)))
      (should-not (get-text-property beg 'inhibit-read-only))
      (should (eq (keymap-lookup map "<return>") #'lispm-ui-input--submit))
      (should (eq (keymap-lookup map "<kp-enter>") #'lispm-ui-input--submit))
      (let ((touch-screen-events-received t))
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'frame-toggle-on-screen-keyboard)
                   (lambda (frame &optional hide)
                     (push (list frame hide) osk-calls))))
          (lispm-ui-input-focus inp (1+ beg))
          (should (= (point) (1+ beg)))
          ;; Ordinary editing commands must not bypass `lispm-ui-input' state.
          (let ((inhibit-read-only nil))
            (should-error (delete-char 1) :type 'buffer-read-only))
          (lispm-ui-input--submit)))
      (should (equal submitted "abc"))
      (should (= (length osk-calls) 1))
      (should (null (cadar osk-calls))))))

(provide 'lispm-ui-android-touch-test)
;;; lispm-ui-android-touch-test.el ends here
