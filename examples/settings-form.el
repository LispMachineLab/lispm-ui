;;; settings-form.el --- Declarative Form 2.0 example using only lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Standalone declarative form example depending ONLY on `lispm-ui'.
;; Demonstrates Form 2.0 field types (`text', `switch', `slider', `number',
;; `choice', `tags', `color'), conditional `:when' visibility, cross-field
;; `:validate-form', and collapsible sections.
;;
;; Run directly from the `lispm-ui' repository root:
;;
;;   emacs -Q -L src -l examples/settings-form.el -f lispm-ui-example-settings-form

;;; Code:

(require 'lispm-ui)

(defvar lispm-ui-example-settings-last-result nil
  "Last submitted alist from `lispm-ui-example-settings-form'.")

;;;###autoload
(defun lispm-ui-example-settings-form (&optional on-submit look)
  "Open a standalone LispM UI Form 2.0 settings dialog in LOOK (default `classic').
When ON-SUBMIT is non-nil, call it with the submitted values alist."
  (interactive)
  (when (or look (null lispm-ui-current-palette))
    (lispm-ui-look-apply (or look 'classic)))
  (let ((buf
         (lispm-ui-form
          "Workspace Preferences"
          `((name :type text :label "Project" :required t
                  :placeholder "my-app" :value "demo-app")
            (mode :type choice :label "Mode" :value local
                  :choices ((local . "Local") (remote . "Remote")))
            (endpoint :type text :label "Endpoint" :required t
                      :placeholder "https://api.example.com"
                      :when ,(lambda (vals) (eq (alist-get 'mode vals) 'remote)))
            (autosave :type switch :label "Auto-save" :text "Enabled" :value t)
            (workers :type number :label "Workers" :min 1 :max 16 :step 1 :value 4)
            (volume :type slider :label "Alert Volume" :min 0 :max 100 :step 10 :value 50)
            (tags :type tags :label "Tags" :suggestions ("elisp" "ui" "demo")
                  :value ("elisp" "ui"))
            (advanced :type heading :label "Appearance" :collapsible t :collapsed t)
            (accent :type color :label "Accent" :value "#2563eb"))
          :submit "Save"
          :validate-form
          (lambda (vals)
            (when (and (eq (alist-get 'mode vals) 'remote)
                       (not (string-prefix-p "https://" (or (alist-get 'endpoint vals) ""))))
              "Remote endpoint must start with https://"))
          :on-submit
          (lambda (vals)
            (setq lispm-ui-example-settings-last-result vals)
            (if on-submit
                (funcall on-submit vals)
              (message "Saved settings for %s (%s mode, %d workers)"
                       (alist-get 'name vals)
                       (alist-get 'mode vals)
                       (alist-get 'workers vals)))))))
    (unless noninteractive
      (pop-to-buffer buf))
    buf))

(provide 'lispm-ui-example-settings-form)
;;; settings-form.el ends here
