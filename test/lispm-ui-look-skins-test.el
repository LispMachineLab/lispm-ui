;;; lispm-ui-look-skins-test.el --- Tests for built-in OS look skins -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'svg)
(require 'lispm-ui)

(ert-deftest lispm-ui-look-skins-all-registered ()
  "All six built-in OS looks and their named palettes are available standalone."
  (let ((avail (lispm-ui-look-available)))
    (dolist (look '(classic win3 os2 genera phosphor neon))
      (should (memq look avail))
      (let ((pal (lispm-ui-look-palette look)))
        (should (listp pal))
        (should (stringp (plist-get pal :chrome)))
        (should (stringp (plist-get pal :content)))
        (should (stringp (plist-get pal :text)))
        (should (stringp (plist-get pal :accent))))))
  (should (equal (plist-get (lispm-ui-look-palette 'classic) :chrome) "#DDDDDD"))
  (should (equal (plist-get (lispm-ui-look-palette 'win3) :title) "#000080"))
  (should (equal (plist-get (lispm-ui-look-palette 'os2) :title) "#408080"))
  (should (equal (plist-get (lispm-ui-look-palette 'genera) :outline) "#000000"))
  (should (equal (plist-get (lispm-ui-look-palette 'phosphor) :glow) "#00FF41"))
  (should (equal (plist-get (lispm-ui-look-palette 'neon) :hot) "#FF2A6D")))

(ert-deftest lispm-ui-look-skins-extend-preserves-metrics ()
  "`lispm-ui-look-extend' merges properties and `:metrics' without clobbering."
  (let ((lispm-ui-looks (copy-tree lispm-ui-looks)))
    (lispm-ui-look-extend 'win3 :theme 'win3 :metrics '(:custom-flag t))
    (should (eq (lispm-ui-look-get :theme 'win3) 'win3))
    (should (eq (lispm-ui-look-metric :custom-flag 'win3) t))
    (should (eq (lispm-ui-look-metric :button-cut 'win3) t))
    (should (eq (lispm-ui-look-family 'win3) 'pc))))

(defconst lispm-ui-look-skins-test--faces
  '(lispm-ui-title lispm-ui-title-inactive lispm-ui-small
    lispm-ui-field lispm-ui-field-focused lispm-ui-button lispm-ui-button-pressed
    lispm-ui-menu-item lispm-ui-menu-item-highlight lispm-ui-menu-item-disabled)
  "Faces updated by `lispm-ui-palette-apply-preset' hooks.")

(defmacro lispm-ui-look-skins-test--with-restored-state (&rest body)
  "Run BODY and restore look, palette, and modified faces afterwards."
  (declare (indent 0))
  `(let ((orig-look lispm-ui-look)
         (orig-pal lispm-ui-current-palette))
     (unwind-protect
         (progn ,@body)
       (lispm-ui-look-set orig-look)
       (if orig-pal
           (lispm-ui-palette-apply-preset orig-pal)
         (setq lispm-ui-current-palette nil)
         (lispm-ui-signal-set lispm-ui-palette-signal nil)
         (dolist (face lispm-ui-look-skins-test--faces)
           (face-spec-recalc face nil))))))

(ert-deftest lispm-ui-look-skins-apply-and-render-controls ()
  "Every built-in OS look applies its palette and renders all core SVG controls."
  (lispm-ui-look-skins-test--with-restored-state
    (dolist (look '(classic win3 os2 genera phosphor neon))
      (lispm-ui-look-apply look)
      (should (eq lispm-ui-look look))
      (should (eq (lispm-ui-signal-get lispm-ui-look-signal) look))
      (let ((pal lispm-ui-current-palette))
        (should (listp pal))
        (should (equal (plist-get pal :chrome)
                       (plist-get (lispm-ui-look-palette look) :chrome)))
        ;; Title layout, title bar, and tabs
        (should (plist-get (lispm-ui-title-layout 320 80) :label-x))
        (should (consp (lispm-ui-draw-title-bar pal 320 "Window" t)))
        (should (consp (lispm-ui-draw-tab pal "General" 80 :front t)))
        (should (consp (lispm-ui-draw-tab-edge pal 40)))
        ;; Push button & bevel button & focus ring
        (let ((svg (svg-create 160 60)))
          (lispm-ui-svg-push-button svg 4 4 pal "OK" 80 :default t :focused t)
          (lispm-ui-svg-bevel-button svg 90 4 pal 60 22 :label "Go" :state 'pressed)
          (lispm-ui-svg-focus-ring svg 4 4 80 20 3 pal)
          (should (consp svg)))
        ;; Checkboxes, radio, disclosure triangle, group box, list header
        (should (consp (lispm-ui-draw-check-box pal t :focused t)))
        (should (consp (lispm-ui-draw-list-check-box pal 'on)))
        (should (consp (lispm-ui-draw-radio pal t :focused t)))
        (should (consp (lispm-ui-draw-triangle pal t)))
        (should (consp (lispm-ui-draw-group-edge pal 200 "Settings")))
        (should (consp (lispm-ui-draw-group-side pal 24)))
        (should (consp (lispm-ui-draw-list-header pal '(("Name" 120 t) ("Size" 60 nil)))))
        ;; Scroll bar
        (let ((thumb (lispm-ui-scroll-thumb 200 1 50 1 200)))
          (should (consp thumb))
          (should (consp (lispm-ui-draw-scroll-bar pal 200 thumb t))))
        ;; Menu and alert
        (should (consp (lispm-ui-draw-menu
                        pal '((:label "Open" :key "C-o") separator (:label "Quit")) 180 0)))
        (should (consp (lispm-ui-draw-alert
                        pal 'note "Saved." "Changes written."
                        '(("OK" ok default) ("Cancel" cancel cancel)) nil 'ok)))))))

(ert-deftest lispm-ui-look-skins-view-mode-tracks-surface ()
  "`lispm-ui-view-mode' remaps default face to `:chrome' and reacts to look changes."
  (lispm-ui-look-skins-test--with-restored-state
    (let ((buf (generate-new-buffer " *look-surface-test*"))
          (renders 0))
      (unwind-protect
          (progn
            (lispm-ui-look-apply 'classic)
            (with-current-buffer buf
              (lispm-ui-view-mode)
              (setq lispm-ui-view-render-function (lambda () (cl-incf renders)))
              (should lispm-ui-view--surface-cookies)
              (should (equal (plist-get (cadr (assq 'default face-remapping-alist)) :background)
                             "#DDDDDD"))
              (lispm-ui-look-apply 'neon)
              (should (equal (plist-get (cadr (assq 'default face-remapping-alist)) :background)
                             "#1A0B3A"))
              (should (= renders 1))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(provide 'lispm-ui-look-skins-test)
;;; lispm-ui-look-skins-test.el ends here
