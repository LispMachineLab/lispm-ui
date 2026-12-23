;;; hello-counter.el --- Minimal reactive counter app using only lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Standalone example depending only on `lispm-ui' (GNU Emacs 30.1+).
;;
;; Run directly from the `lispm-ui' repository root:
;;
;;   emacs -Q -L . -l examples/hello-counter.el -f lispm-ui-example-counter

;;; Code:

(require 'lispm-ui)

(defun lispm-ui-example-counter--render (_app state _params)
  "Render the counter body for STATE."
  (let* ((count (or (plist-get state :count) 0))
         (tone (cond ((> count 0) 'success)
                     ((< count 0) 'warning)
                     (t 'info))))
    (concat
     "LispM UI Standalone Counter\n\n"
     "Count: " (lispm-ui-badge (number-to-string count) :tone tone) "\n\n"
     "Keys:  + increment   - decrement   0 reset   q quit\n")))

(defun lispm-ui-example-counter--step (delta)
  "Update the counter by DELTA (or reset to 0 when DELTA is nil)."
  (when-let* ((app (lispm-kit-app-current)))
    (lispm-kit-app-dispatch
     app
     (lambda (s)
       (plist-put s :count (if delta (+ (or (plist-get s :count) 0) delta) 0))))
    (unless delta
      (lispm-kit-app-notify app "Counter reset" :tone 'info :duration 2))))

(defun lispm-ui-example-counter-inc ()
  "Increment the standalone counter by 1."
  (interactive)
  (lispm-ui-example-counter--step 1))

(defun lispm-ui-example-counter-dec ()
  "Decrement the standalone counter by 1."
  (interactive)
  (lispm-ui-example-counter--step -1))

(defun lispm-ui-example-counter-reset ()
  "Reset the standalone counter to 0."
  (interactive)
  (lispm-ui-example-counter--step nil))

(lispm-kit-define-app lispm-ui-example-counter-app
  :title "Counter"
  :version "0.1.0"
  :layout 'single
  :initial-state '(:count 0)
  :default-route 'main
  :routes `((main :label "Counter"
                  :render ,#'lispm-ui-example-counter--render))
  :commands
  (:menu "Counter"
   (lispm-ui-example-counter-inc   :key "+" :label "Increment" :help "Add 1")
   (lispm-ui-example-counter-dec   :key "-" :label "Decrement" :help "Subtract 1")
   (lispm-ui-example-counter-reset :key "0" :label "Reset"     :help "Reset to 0")))

;;;###autoload
(defun lispm-ui-example-counter ()
  "Launch the standalone LispM UI counter example."
  (interactive)
  (lispm-kit-app-launch 'lispm-ui-example-counter-app))

(provide 'lispm-ui-example-counter)
;;; hello-counter.el ends here
