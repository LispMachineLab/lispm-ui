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
;;   emacs -Q -L src -l examples/hello-counter.el -f lispm-ui-example-counter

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
  "Render the interactive counter UI for APP and STATE using native OS controls."
  (let* ((count (or (plist-get state :count) 0))
         (step (or (plist-get state :step) 1))
         (clamp (plist-get state :clamp))
         (clamped (max 0 (min lispm-ui-example-counter--goal count)))
         (pct (/ (* clamped 100) lispm-ui-example-counter--goal)))
    (insert (lispm-ui-title-bar "Counter" 500 t) "\n\n ")
    (lispm-ui-insert-tabs
     '((:id classic  :label "OS 9")
       (:id win3     :label "Win 3.2")
       (:id os2      :label "OS/2")
       (:id genera   :label "Genera")
       (:id phosphor :label "Phosphor")
       (:id neon     :label "Neon"))
     lispm-ui-look
     (lambda (new-look) (lispm-ui-look-apply new-look))
     :width 480)
    (insert "\n\n  " (lispm-ui-group-edge 468 "Reactive Counter") "\n\n")
    (insert "    "
            (propertize (format "Value: %d / %d" count lispm-ui-example-counter--goal)
                        'face 'lispm-ui-title)
            "    "
            (propertize (if clamp "(Clamped 0..10)" "(Unbounded)") 'face 'lispm-ui-small)
            "\n\n    "
            (lispm-ui-progress clamped :max lispm-ui-example-counter--goal :width 300
                               :label (format "%d%%" pct))
            "\n\n    ")
    (lispm-ui-insert-push-button (format "− %d" step)
                                 (lambda () (lispm-ui-example-counter--apply app (- step))))
    (insert "  ")
    (lispm-ui-insert-push-button (format "+ %d" step)
                                 (lambda () (lispm-ui-example-counter--apply app step))
                                 :default t)
    (insert "  ")
    (lispm-ui-insert-push-button "Reset"
                                 (lambda () (lispm-ui-example-counter--apply app nil)))
    (insert "\n  " (lispm-ui-group-edge 468 nil t) "\n\n")
    (insert "  " (lispm-ui-group-edge 468 "Options") "\n\n    "
            (propertize "Step size:" 'face 'lispm-ui-list) "   ")
    (dolist (val '(1 5 10))
      (lispm-ui-insert-radio-button
       (number-to-string val)
       (eql step val)
       (lambda ()
         (lispm-kit-app-dispatch app (lambda (s) (plist-put s :step val)))))
      (insert "    "))
    (insert "\n\n    ")
    (lispm-ui-insert-check-box
     "Clamp value to 0..10"
     clamp
     (lambda ()
       (lispm-kit-app-dispatch
        app
        (lambda (s)
          (let* ((on (not (plist-get s :clamp)))
                 (s1 (plist-put s :clamp on))
                 (c (or (plist-get s1 :count) 0)))
            (if on
                (plist-put s1 :count (max 0 (min lispm-ui-example-counter--goal c)))
              s1))))))
    (insert "\n  " (lispm-ui-group-edge 468 nil t) "\n")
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
