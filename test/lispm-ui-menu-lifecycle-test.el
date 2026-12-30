;;; lispm-ui-menu-lifecycle-test.el --- Menu display and reuse  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise the modal loop with synthetic input.  Stub only the display
;; and clock when testing the native frame lifecycle.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-ui-menu)

(ert-deftest lispm-ui-menu-context-press-retargets-only-outside ()
  "Keep the opening release and inside presses distinct from new targets."
  (dolist (handoff '(nil t))
    (let* ((inside '(down-mouse-3 (inside 1)))
           (outside '(down-mouse-3 (outside 2)))
           (events (list '(mouse-3 (outside 1)) inside outside 13))
           (levels (list (list :frame 'child) (list :frame 'parent)))
           seen
           (lispm-ui-menu-outside-context-function
            (and handoff (lambda (event) (push event seen)))))
      (cl-letf (((symbol-function 'lispm-ui-modal-read)
                 (lambda () (or (pop events) 'escape)))
                ((symbol-function 'lispm-ui-modal-typed-p) #'ignore)
                ((symbol-function 'lispm-ui-modal-over)
                 (lambda (event frame) (and (eq event inside) (eq frame 'parent)))))
        (should-not (lispm-ui-menu--loop (lambda () levels) #'ignore))
        (should (equal events '(13)))
        (should (equal seen (and handoff (list outside))))))))

(ert-deftest lispm-ui-menu-context-callback-does-not-leak-into-actions ()
  "A command opening a child menu cannot retarget its parent."
  (let ((lispm-ui-menu-outside-context-function #'ignore))
    (lispm-ui-menu-run
     (list :action (lambda () (should-not lispm-ui-menu-outside-context-function))))))

(ert-deftest lispm-ui-menu-first-paint ()
  "Keyboard menus open selected.  Mouse menus start unselected."
  (dolist (case '((keyboard 2) (mouse nil)))
    (let ((last-input-event (if (eq (car case) 'mouse) '(mouse-1 nil) ?k))
          (items '(separator (:label "Unavailable" :enabled nil :action ignore)
                             (:label "Open" :action ignore)))
          (unread-command-events '(escape))
          (measures 0) draws)
      (cl-letf (((symbol-function 'lispm-ui-menu--width)
                 (lambda (_) (cl-incf measures) 120))
                ((symbol-function 'frame-parameter)
                 (lambda (_ key) (and (eq key 'lispm-ui-popup-size) '(120 . 64))))
                ((symbol-function 'lispm-ui-popup-menu-frame) (lambda (&rest _) 'popup))
                ((symbol-function 'lispm-ui-popup-release-menu) #'ignore)
                ((symbol-function 'frame-position) (lambda (_) '(10 . 10)))
                ((symbol-function 'lispm-ui-menu--content)
                 (lambda (_items _width hi) (push hi draws) " "))
                ((symbol-function 'lispm-ui-popup-fill) #'ignore)
                ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
                ((symbol-function 'lispm-ui-popup-show) #'ignore)
                ((symbol-function 'lispm-ui-menu--draw-level)
                 (lambda (_) (ert-fail "Redrew the initial selection"))))
        (should-not (lispm-ui-menu-choose items 10 10))
        (should (= measures 1))
        (should (equal draws (list (cadr case))))))))

(ert-deftest lispm-ui-menu-aborted-open-disposes-frame ()
  "A failure before the new level reaches the modal stack releases its frame."
  (let (disposed)
    (cl-letf (((symbol-function 'lispm-ui-menu--width) (lambda (_) 110))
              ((symbol-function 'lispm-ui-menu--content) (lambda (&rest _) " "))
              ((symbol-function 'lispm-ui-popup-menu-frame) (lambda (&rest _) 'popup))
              ((symbol-function 'lispm-ui-popup-dispose) (lambda (f) (push f disposed)))
              ((symbol-function 'lispm-ui-popup-fill) #'ignore)
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'lispm-ui-popup-show) (lambda (&rest _) (error "map failed"))))
      (should-error (lispm-ui-menu-open '((:label "Open" :action ignore)) 10 10))
      (should (equal disposed '(popup)))
      (cl-letf (((symbol-function 'lispm-ui-popup-show) #'ignore)
                ((symbol-function 'frame-position) (lambda (_) (error "gone"))))
        (should-error (lispm-ui-menu--level '((:label "Open" :action ignore)) 10 10))
        (should (equal disposed '(popup popup)))))))

(defmacro lispm-ui-menu-test--with-frames (&rest body)
  "Run BODY with a pair of NS frames and an isolated popup buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (insert (propertize "private title" 'keymap (make-sparse-keymap)))
     (let ((buf (current-buffer)) (lispm-ui-popup--spare nil)
           (lispm-ui-current-palette (list :chrome "gray"))
           (parent 'screen) (backend 'ns)
           (live '(popup shadow)) hidden deleted cancelled)
       (cl-letf (((symbol-function 'framep) (lambda (_) backend))
                 ((symbol-function 'frame-live-p) (lambda (f) (and (memq f live) backend)))
                 ((symbol-function 'frame-visible-p) (lambda (f) (not (memq f hidden))))
                 ((symbol-function 'frame-parent) (lambda (_) parent))
                 ((symbol-function 'frame-parameter)
                  (lambda (_ key)
                    (pcase key ('lispm-ui-popup-shadow 'shadow)
                           ('lispm-ui-popup-buffer buf))))
                 ((symbol-function 'set-frame-parameter) #'ignore)
                 ((symbol-function 'frame-root-window) (lambda (_) 'root))
                 ((symbol-function 'window-buffer) (lambda (&optional _) buf))
                 ((symbol-function 'make-frame-invisible) (lambda (f &rest _) (push f hidden)))
                 ((symbol-function 'delete-frame) (lambda (f &rest _) (push f deleted)))
                 ((symbol-function 'run-at-time) (lambda (&rest _) 'timeout))
                 ((symbol-function 'cancel-timer) (lambda (tm) (push tm cancelled))))
         ,@body))))

(ert-deftest lispm-ui-menu-ns-reuse-is-exclusive ()
  "Reusing the hidden pair clears its buffer and cancels its old expiry."
  (lispm-ui-menu-test--with-frames
    (lispm-ui-popup-release-menu 'popup)
    (let ((parked lispm-ui-popup--spare))
      (should (equal hidden '(shadow popup)))
      (should (zerop (buffer-size)))
      (should (eq (lispm-ui-popup-menu-frame parent 120 80) 'popup))
      (should (equal cancelled '(timeout)))
      (should-not (lispm-ui-popup--take-menu parent))
      (lispm-ui-popup--expire parked)
      (should-not deleted)
      (should (buffer-live-p buf)))))

(ert-deftest lispm-ui-menu-ns-no-stale-reuse ()
  "Reject changed ownership, lost frames, stale colors and visible popups."
  (dolist (reason '(parent palette dead visible timeout))
    (lispm-ui-menu-test--with-frames
      (lispm-ui-popup-release-menu 'popup)
      (pcase reason
        ('parent (setq parent 'other))
        ('palette (setq lispm-ui-current-palette (list :chrome "blue")))
        ('dead (setq live nil))
        ('visible (setq hidden nil))
        ('timeout (lispm-ui-popup--expire lispm-ui-popup--spare)))
      (should-not (lispm-ui-popup--take-menu 'screen))
      (should-not lispm-ui-popup--spare)
      (should-not (buffer-live-p buf))
      (should (equal cancelled '(timeout)))
      (should (equal deleted (unless (eq reason 'dead) '(popup shadow)))))))

(ert-deftest lispm-ui-menu-foreign-buffer-survives ()
  "A window reconfigured while the menu was open never loses user data."
  (with-temp-buffer
    (insert "private document")
    (let ((document (current-buffer)))
      (lispm-ui-menu-test--with-frames
        (cl-letf (((symbol-function 'window-buffer) (lambda (&optional _) document)))
          (should-error (lispm-ui-popup-fill 'popup "new menu"))
          (lispm-ui-popup-release-menu 'popup))
        (should-not lispm-ui-popup--spare)
        (should-not (buffer-live-p buf))
        (should (equal deleted '(popup shadow)))))
    (should (equal (buffer-string) "private document"))))

(ert-deftest lispm-ui-menu-expiry-setup-failure ()
  "A failed expiry timer leaves no hidden frames or private buffer."
  (lispm-ui-menu-test--with-frames
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (error "timer"))))
      (should-error (lispm-ui-popup-release-menu 'popup)))
    (should-not lispm-ui-popup--spare)
    (should-not (buffer-live-p buf))
    (should (equal deleted '(popup shadow)))))

(ert-deftest lispm-ui-menu-stale-window ()
  "Queued pointer events for a deleted window cannot hit a modal popup."
  (save-window-excursion
    (let* ((window (split-window))
           (event (list 'down-mouse-1 (list window 1 '(2 . 2) 0))))
      (should (lispm-ui-modal-over event (selected-frame)))
      (delete-window window)
      (should-not (lispm-ui-modal-over event (selected-frame))))))

(ert-deftest lispm-ui-menu-disposes-other-backends ()
  "Other backends retain their existing disposal and repaint behavior."
  (dolist (kind '(pgtk x w32 t))
    (lispm-ui-menu-test--with-frames
      (setq backend kind)
      (cl-letf (((symbol-function 'lispm-ui-popup-dispose)
                 (lambda (f) (push f deleted))))
        (lispm-ui-popup-release-menu 'popup)
        (should (equal deleted '(popup)))
        (should-not lispm-ui-popup--spare)))))

(provide 'lispm-ui-menu-lifecycle-test)
;;; lispm-ui-menu-lifecycle-test.el ends here
