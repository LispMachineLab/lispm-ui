;;; lispm-ui.el --- LispM's classic-style interface, in any Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; Version: 0.14.5
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience, faces, mouse
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; LispM UI is what LispM and its applications are drawn with, in any
;; Emacs 30.1 or later, graphical or on a text terminal:
;;
;;   lispm-ui-base.el   where it is, whether a frame is a text terminal,
;;                      and lengths drawn in pixels counted in cells there
;;   lispm-ui-frp.el    functional reactive programming: glitch-free
;;                      push-pull signals, effects, batches, and streams
;;   lispm-ui-frp-async.el
;;                      async resource signals, debounce/throttle, stores
;;   lispm-ui-spotlight.el
;;                      reactive multi-actor buffer spotlights, interval
;;                      composition, and fading overlays
;;   lispm-ui-annotate.el
;;                      semantic inline text span annotations & diagnostics
;;   lispm-ui-stage.el  reactive adaptive multi-pane stage layout and
;;                      click-to-zoom window reconciliation
;;   lispm-ui-scene-layout.el
;;                      persistent spatial allocation, pod packing,
;;                      orthogonal routing, and validated state I/O
;;   lispm-ui-scene-sprites.el
;;                      pixel portraits, room interiors, avatar caching,
;;                      and SVG sprite primitives
;;   lispm-ui-scene.el  immutable scene composition, SVG/text rendering, and
;;                      pure coordinate hit-testing
;;   lispm-ui-sheet.el  property-sheet headers, portrait chips, wrapping
;;                      buttons, and tab strips
;;   lispm-ui-i18n.el   the language its words are shown in, and their
;;                      translations, i18n/, which LispM Kit's engine
;;                      reads
;;   lispm-ui-palette.el
;;                      the colours it draws in, derived from the colour
;;                      theme, and its faces
;;   lispm-ui-tokens.el Design Token 2.0: semantic roles, WCAG contrast,
;;                      spacing, radius, and typography faces
;;   lispm-ui-look.el   the looks it draws in, the forms of one system's
;;                      interface or another's
;;   lispm-ui-look-presets.el
;;                      built-in OS look colour palettes and activation
;;   lispm-ui-look-pc.el
;;                      PC family looks: Windows 3.2 and OS/2 2.0
;;   lispm-ui-look-genera.el
;;                      Symbolics Genera 1-bit monochrome look
;;   lispm-ui-look-glow.el
;;                      glowing family looks: phosphor and neon
;;   lispm-ui-text.el   text laid out in pixels: widths, fitting, aligning
;;                      and breaking lines
;;   lispm-ui-draw.el   what it draws with: SVG primitives, text and
;;                      pictures drawn as Emacs shows them, and the cache
;;                      of drawn images
;;   lispm-ui-raster.el pictures drawn in text, in block characters, and
;;                      as PNGs, for text terminals
;;   lispm-ui-icons-catalog.el
;;                      52 built-in 16x16 stroke vector UI icons
;;   lispm-ui-icons.el  icons, found by name: an interface's own, or
;;                      the alerts' and files', which LispM UI has
;;   lispm-ui-view.el   UI buffer hygiene base mode and scroll preservation
;;   lispm-ui-figure.el interactive images beside or above styled text
;;   lispm-ui-layout.el compositional stack, card, grid, bar, and split primitives
;;   lispm-ui-tabs.el   tab strips and folder-tab panes, drawn and in text
;;   lispm-ui-controls.el
;;                      its controls: push buttons, pop-up menus, bevel
;;                      buttons, radio buttons, check boxes and group
;;                      boxes, drawn, as strings and in buffers
;;   lispm-ui-controls-extra.el
;;                      semantic buttons, switch, slider, stepper,
;;                      segmented control, and tristate checkbox
;;   lispm-ui-input.el  embeddable interactive input, combobox, and tags
;;   lispm-ui-feedback.el
;;                      progress, spinner, skeleton, badge, avatar,
;;                      empty state, banner, and toast notifications
;;   lispm-ui-overlay.el
;;                      anchored popovers, async dialogs, side drawers,
;;                      and command palette
;;   lispm-ui-data.el   virtualized list view, sortable data table,
;;                      collapsible tree view, accordion, and kv pairs
;;   lispm-ui-rich.el   pagination, breadcrumb, wizard stepper, markdown,
;;                      and unified/inline diff views
;;   lispm-ui-list.el   lists' column headings and disclosure triangles
;;   lispm-ui-scroll.el scroll bars, drawn
;;   lispm-ui-window.el windows' title bars, as dialogs draw them
;;   lispm-ui-modal.el  what its modal panels share: reading events
;;                      without quitting, what each key does, focus
;;                      rings, holding a control pressed
;;   lispm-ui-ask.el    asking a person: alerts, a question to agree
;;                      to, choices, a file
;;   lispm-ui-popup.el  panels popped up over a frame, in child frames
;;   lispm-ui-field.el  the minibuffer of a window drawn inside another,
;;                      a field at the bottom of the window
;;   lispm-ui-algebra.el  layout constraints on S-expressions
;;   lispm-ui-alert-plan.el  checked alert geometry
;;   lispm-ui-alert.el  alerts, drawn
;;   lispm-ui-menu.el   menus, drawn, and choices shown in them
;;   lispm-ui-file-dialog.el
;;                      the dialog choosing a file
;;   lispm-ui-form-widgets.el
;;                      widgets and controls inside forms
;;   lispm-ui-form-dress.el
;;                      dressing Custom and Widget buffers as forms
;;   lispm-ui-form-ext.el
;;                      Form 2.0 open field registry, rich widgets, and validation
;;   lispm-ui-form.el   forms, written as data
;;   lispm-kit-app.el   App Kit 2.0 declarative shell (`lispm-kit-define-app')
;;
;; Canonical source: this repository is the single source of truth for
;; `lispm-ui', `lispm-kit', `lispm-prebuilt', and `lispm-sdk' (the
;; standalone `lispm-kit' and `lispm-prebuilt' repositories are archived;
;; Finder lives in the desktop shell's built-in applications).
;;
;; lispm-form.el keeps the names LispM's forms had before they moved
;; here, for programs written for them.
;;
;; It knows of no desktop: an application requires it, or the part it
;; uses, and looks the same whether a desktop shows it or plain Emacs
;; does.  Requiring this file loads every part, so that a copy of LispM
;; UI found later on `load-path' cannot supply half of it.

;;; Code:

;;;###autoload
(let* ((file (or load-file-name buffer-file-name))
       (dir (and file (file-name-directory file)))
       (src-dir (and dir
                     (let ((sub (expand-file-name "src" dir)))
                       (if (file-directory-p sub) sub dir)))))
  (when src-dir
    (dolist (entry (directory-files src-dir t "\\`[^.]"))
      (when (file-directory-p entry)
        (add-to-list 'load-path entry)))))

(eval-when-compile
  (let* ((bc (bound-and-true-p byte-compile-current-file))
         (file (or (and (stringp bc)
                        (string= (file-name-nondirectory bc) "lispm-ui.el")
                        bc)
                   load-file-name buffer-file-name))
         (dir (and file (file-name-directory file)))
         (src-dir (and dir (expand-file-name "src" dir))))
    (when (and src-dir (file-directory-p src-dir))
      (dolist (entry (directory-files src-dir t "\\`[^.]"))
        (when (file-directory-p entry)
          (add-to-list 'load-path entry))))))

;;;###autoload (autoload 'lispm-ui-form-define-type "lispm-ui-form-ext")
;;;###autoload (autoload 'lispm-ui-form-set-candidates "lispm-ui-form-ext")
;;;###autoload (autoload 'lispm-ui-resource "lispm-ui-frp-async")
;;;###autoload (autoload 'lispm-kit-app-register "lispm-kit-app")
;;;###autoload (autoload 'lispm-kit-define-app "lispm-kit-app" nil nil 'macro)
;;;###autoload (autoload 'lispm-kit-app-launch "lispm-kit-app")
;;;###autoload (autoload 'lispm-package-build-macos "lispm-package")
;;;###autoload (autoload 'lispm-package-batch-build "lispm-package")
;;;###autoload (autoload 'lispm-llm-provider-configure "lispm-llm-provider" nil t)
;;;###autoload (autoload 'lispm-ui-insert-input "lispm-ui-input")
;;;###autoload (autoload 'lispm-ui-insert-combobox "lispm-ui-input")
;;;###autoload (autoload 'lispm-ui-insert-tags "lispm-ui-input")

(require 'lispm-kit)
(require 'lispm-ui-base)
(require 'lispm-ui-frp)
(require 'lispm-ui-frp-async)
(require 'lispm-ui-i18n)
(require 'lispm-ui-palette)
(require 'lispm-ui-look)
(require 'lispm-ui-tokens)
(require 'lispm-ui-text)
(require 'lispm-ui-draw)
(require 'lispm-ui-raster)
(require 'lispm-ui-icons-catalog)
(require 'lispm-ui-icons)
(require 'lispm-ui-modal)
(require 'lispm-ui-ask)
(require 'lispm-ui-tabs)
(require 'lispm-ui-controls)
(require 'lispm-ui-controls-extra)
(require 'lispm-ui-view)
(require 'lispm-ui-layout)
(require 'lispm-ui-figure)
(require 'lispm-ui-input)
(require 'lispm-ui-feedback)
(require 'lispm-ui-data)
(require 'lispm-ui-rich)
(require 'lispm-ui-list)
(require 'lispm-ui-scroll)
(require 'lispm-ui-window)
(require 'lispm-ui-popup)
(require 'lispm-ui-overlay)
(require 'lispm-ui-field)
(require 'lispm-ui-algebra)
(require 'lispm-ui-alert-plan)
(require 'lispm-ui-alert)
(require 'lispm-ui-menu)
(require 'lispm-ui-look-presets)
(require 'lispm-ui-look-pc)
(require 'lispm-ui-look-genera)
(require 'lispm-ui-look-glow)
(require 'lispm-ui-file-dialog-model)
(require 'lispm-ui-file-dialog-view)
(require 'lispm-ui-file-dialog)
(require 'lispm-ui-form-widgets)
(require 'lispm-ui-form-dress)
(require 'lispm-ui-form-ext)
(require 'lispm-ui-form)
(require 'lispm-ui-spotlight)
(require 'lispm-ui-annotate)
(require 'lispm-ui-stage)
(require 'lispm-ui-scene-layout)
(require 'lispm-ui-scene-sprites)
(require 'lispm-ui-scene)
(require 'lispm-ui-sheet)
(require 'lispm-kit-app)

(provide 'lispm-ui)
;;; lispm-ui.el ends here
