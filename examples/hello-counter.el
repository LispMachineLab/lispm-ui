;;; hello-counter.el --- Reactive counter app using only lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Standalone reactive example depending only on `lispm-ui' (GNU Emacs 30.1+).
;; Demonstrates `lispm-kit-define-app' with graphical buttons, segmented step
;; selector, toggle switch, progress bar, status badge, card layout, and toasts.
;;
;; Run directly from the `lispm-ui' repository root:
;;
;;   emacs -Q -L . -l examples/hello-counter.el -f lispm-ui-example-counter

;;; Code:

(require 'lispm-ui)

(defconst lispm-ui-example-counter--goal 10
  "Target value for the counter progress bar.")

(defun lispm-ui-example-counter--apply (app delta)
  "Apply DELTA to APP count (or reset to 0 when DELTA is nil)."
  (lispm-kit-app-dispatch
   app
   (lambda (s)
     (let* ((cur (or (plist-get s :count) 0))
            (clamp (plist-get s :clamp))
            (next (if delta (+ cur delta) 0)))
       (when clamp
         (setq next (max 0 (min lispm-ui-example-counter--goal next))))
       (plist-put s :count next))))
  (unless delta
    (lispm-kit-app-notify app "Counter reset to 0" :tone 'info :duration 2)))

(defun lispm-ui-example-counter--render (app state _params)
  "Render the interactive counter UI for APP and STATE."
  (let* ((count (or (plist-get state :count) 0))
         (step (or (plist-get state :step) 1))
         (clamp (plist-get state :clamp))
         (tone (cond ((>= count lispm-ui-example-counter--goal) 'success)
                     ((< count 0) 'warning)
                     (t 'info)))
         (clamped (max 0 (min lispm-ui-example-counter--goal count))))
    (insert "\n")
    (lispm-ui-insert-card
     (concat
      "Current value:  "
      (lispm-ui-badge (format "%d / %d" count lispm-ui-example-counter--goal) :tone tone)
      "\n\n"
      (lispm-ui-progress clamped :max lispm-ui-example-counter--goal :width 260
                         :label (format "%d%%" (/ (* clamped 100) lispm-ui-example-counter--goal))))
     :title "Reactive Counter"
     :subtitle "Pure lispm-ui controls backed by FRP store"
     :header-right (lispm-ui-badge (if clamp "Clamped" "Unbounded")
                                   :tone (if clamp 'accent 'neutral))
     :width 460)
    (insert "\n\n  ")
    (lispm-ui-insert-push-button (format "− %d" step)
                                 (lambda () (lispm-ui-example-counter--apply app (- step))))
    (insert "  ")
    (lispm-ui-insert-push-button (format "+ %d" step)
                                 (lambda () (lispm-ui-example-counter--apply app step))
                                 :default t)
    (insert "  ")
    (lispm-ui-insert-button "Reset"
                            (lambda () (lispm-ui-example-counter--apply app nil))
                            :variant 'danger)
    (insert "\n\n  Step size:  ")
    (lispm-ui-insert-segmented
     '((1 . "1") (5 . "5") (10 . "10"))
     step
     (lambda (new-step)
       (lispm-kit-app-dispatch app (lambda (s) (plist-put s :step new-step)))))
    (insert "\n\n  OS Look:    ")
    (lispm-ui-insert-segmented
     '((classic . "OS 9") (win3 . "Win 3.2") (os2 . "OS/2")
       (genera . "Genera") (phosphor . "Phosphor") (neon . "Neon"))
     lispm-ui-look
     (lambda (new-look)
       (lispm-ui-look-apply new-look)))
    (insert "\n\n  ")
    (lispm-ui-insert-switch
     "Clamp value to 0..10"
     clamp
     (lambda (on)
       (lispm-kit-app-dispatch
        app
        (lambda (s)
          (let* ((s1 (plist-put s :clamp on))
                 (c (or (plist-get s1 :count) 0)))
            (if on
                (plist-put s1 :count (max 0 (min lispm-ui-example-counter--goal c)))
              s1))))))
    (insert "\n")
    nil))

(defun lispm-ui-example-counter-inc ()
  "Increment the standalone counter by the active step."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (lispm-ui-example-counter--apply app (or (plist-get (lispm-kit-app-state app) :step) 1))))

(defun lispm-ui-example-counter-dec ()
  "Decrement the standalone counter by the active step."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (lispm-ui-example-counter--apply app (- (or (plist-get (lispm-kit-app-state app) :step) 1)))))

(defun lispm-ui-example-counter-reset ()
  "Reset the standalone counter to 0."
  (interactive)
  (when-let* ((app (lispm-kit-app-current)))
    (lispm-ui-example-counter--apply app nil)))

(lispm-kit-define-app lispm-ui-example-counter-app
  :title "Counter"
  :version "0.1.0"
  :layout 'single
  :initial-state '(:count 3 :step 1 :clamp t)
  :default-route 'main
  :routes `((main :label "Counter"
                  :render ,#'lispm-ui-example-counter--render))
  :commands
  (:menu "Counter"
   (lispm-ui-example-counter-inc   :key "+" :label "Increment" :help "Add step")
   (lispm-ui-example-counter-dec   :key "-" :label "Decrement" :help "Subtract step")
   (lispm-ui-example-counter-reset :key "0" :label "Reset"     :help "Reset to 0")))

;;;###autoload
(defun lispm-ui-example-counter (&optional look)
  "Launch the standalone LispM UI counter example in LOOK (default `classic')."
  (interactive)
  (when (or look (null lispm-ui-current-palette))
    (lispm-ui-look-apply (or look 'classic)))
  (lispm-kit-app-launch 'lispm-ui-example-counter-app))

(provide 'lispm-ui-example-counter)
;;; hello-counter.el ends here
