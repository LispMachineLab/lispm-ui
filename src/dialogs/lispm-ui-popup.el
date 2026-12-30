;;; lispm-ui-popup.el --- Panels popped up over a frame  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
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

;; Mac OS 9 drew its menus and alerts itself, and so does LispM UI, each
;; in a child frame over the frame it belongs to: a popup.  A popup
;; takes no focus, holds the size it is given whatever its font, and casts
;; a shadow; on a text terminal, whose Emacs 31 shows child frames, it is
;; text outlined in lines Emacs draws round it.  The panels themselves
;; are lispm-ui-alert.el's and lispm-ui-menu.el's; they read the mouse and
;; the keys themselves, see lispm-ui-modal.el.
;;
;; Popups are drawn in the palette, so they pop up only once there is one,
;; see lispm-ui-palette.el; where none can (no palette, a text terminal of
;; an older Emacs, batch), what they ask is asked in the minibuffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-ui-base)
(require 'lispm-ui-palette)

(defun lispm-ui-popup-available-p ()
  "Return non-nil when menus and alerts can pop up: in an interactive Emacs
on a graphical display with SVG support, or on a text terminal whose
Emacs shows child frames there, drawn in text, see `lispm-ui-popup-text-p'."
  (and (not noninteractive) lispm-ui-current-palette
       (or (and (display-graphic-p) (not (lispm-ui-tty-p)))
           (lispm-ui-popup-text-p))))

(defun lispm-ui-popup-graphic-p ()
  "Return non-nil when popups can be drawn as images: on a graphical display.
Panels such as the workspaces' thumbnails have no text to show instead."
  (and (display-graphic-p) (not (lispm-ui-tty-p)) (lispm-ui-popup-available-p)))

(defun lispm-ui-popup-text-p ()
  "Return non-nil when menus and alerts pop up as text, in child frames of a
text terminal, which Emacs 31 shows: outlined in lines Emacs draws round
them, see `standard-display-unicode-special-glyphs'."
  (and (not (display-graphic-p)) (lispm-ui-tty-p) (featurep 'tty-child-frames)))

(defconst lispm-ui-popup--repaint-delays '(0.02 0.08)
  "Seconds after `lispm-ui-popup-show' to repaint on GTK and Wayland backends.
Wayland and XWayland compositors such as Hyprland deliver `map-event',
`size-allocate', and `ConfigureNotify' asynchronously after
`make-frame-visible'; Emacs's Cairo backends then recreate the child
frame's surface while modal loops are already blocked in `read-event',
which does not run `redisplay'.  Two short passes cover both a normal
compositor frame tick and a slower round-trip.")

(defun lispm-ui-popup--shadow-supported-p (parent)
  "Return non-nil when a shadow child frame can sit behind a popup of PARENT.
Text terminals cast no shadow, and PGTK on Wayland stacks child frames
in creation order because `raise-frame' cannot reorder them."
  (and (not (lispm-ui-tty-p parent))
       (not (eq (framep parent) 'pgtk))))

(defun lispm-ui-popup--async-repaint-p (parent)
  "Return non-nil when popups over PARENT need deferred repaint passes.
PGTK on Wayland and GTK3 on X11/XWayland map and resize child frames
asynchronously after `make-frame-visible'."
  (and (not noninteractive)
       (memq (framep parent) '(pgtk x))
       t))

(defun lispm-ui-popup--cancel-repaint (frame)
  "Cancel any pending deferred repaint timers attached to popup FRAME."
  (when (frame-live-p frame)
    (dolist (timer (frame-parameter frame 'lispm-ui-popup--repaint-timers))
      (when (timerp timer)
        (cancel-timer timer)))
    (set-frame-parameter frame 'lispm-ui-popup--repaint-timers nil)))

(defun lispm-ui-popup--repaint (frame)
  "Ensure visible popup FRAME holds its requested size and is painted."
  (when (and (frame-live-p frame) (frame-visible-p frame))
    (when-let* ((size (frame-parameter frame 'lispm-ui-popup-size)))
      (unless (and (= (frame-text-width frame) (car size))
                   (= (frame-text-height frame) (cdr size)))
        (lispm-ui-popup-set-size frame (car size) (cdr size))))
    (redraw-frame frame)
    (redisplay t)))

(defun lispm-ui-popup--schedule-repaint (frame)
  "Schedule deferred repaint passes for popup FRAME on async backends."
  (lispm-ui-popup--cancel-repaint frame)
  (when (lispm-ui-popup--async-repaint-p (frame-parent frame))
    (set-frame-parameter
     frame 'lispm-ui-popup--repaint-timers
     (mapcar (lambda (delay)
               (run-with-timer delay nil #'lispm-ui-popup--repaint frame))
             lispm-ui-popup--repaint-delays))))

(defun lispm-ui-popup--frame-size-params (parent width height)
  "Return initial `width' and `height' frame parameters for PARENT.
When WIDTH and HEIGHT are given, use `text-pixels' on graphical frames
and character cells on text terminals; otherwise use the default size."
  (cond
   ((and width height (lispm-ui-tty-p parent))
    `((width . ,width) (height . ,height)))
   ((and width height)
    `((width . (text-pixels . ,width))
      (height . (text-pixels . ,height))))
   (t
    '((width . 20) (height . 2)))))

(defun lispm-ui-popup-make-frame (parent &optional width height)
  "Return a hidden child frame of PARENT with a buffer of its own.
It takes no focus, and hooks run for new frames do not see it.
When WIDTH and HEIGHT are given, create the frame at that size so GTK
and Wayland backends do not need to resize it from a placeholder size
before its first paint."
  (let* ((frame (let ((after-make-frame-functions nil)
                      (before-make-frame-hook nil)
                      (window-min-width 1)
                      (window-safe-min-width 1)
                      (window-min-height 1)
                      (window-safe-min-height 1)
                      (frame-resize-pixelwise t))
                  (make-frame
                   `((parent-frame . ,parent)
                     (minibuffer . nil) (no-accept-focus . t) (no-focus-on-map . t)
                     ;; A text terminal outlines a decorated child frame.
                     (undecorated . ,(not (lispm-ui-tty-p parent)))
                     (unsplittable . t) (no-other-frame . t)
                     (child-frame-border-width . 1) (internal-border-width . 0)
                     (left-fringe . 0) (right-fringe . 0)
                     (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                     (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                     (line-spacing . 0) (cursor-type . nil) (no-special-glyphs . t)
                     (desktop-dont-save . t) (visibility . nil)
                     (background-color . ,(lispm-ui-color :chrome))
                     (foreground-color . ,(lispm-ui-color :text))
                     ,@(lispm-ui-popup--frame-size-params parent width height)))))
         (buffer (generate-new-buffer " *lispm-ui-popup*")))
    ;; Never infer ownership from the buffer currently being displayed.
    (set-frame-parameter frame 'lispm-ui-popup-buffer buffer)
    (when (and width height)
      (set-frame-parameter frame 'lispm-ui-popup-size (cons width height)))
    (with-current-buffer buffer
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil
                  cursor-in-non-selected-windows nil
                  display-line-numbers nil
                  auto-hscroll-mode nil
                  truncate-lines t
                  line-spacing 0)
      (lispm-ui-popup-hold-size))
    (let ((root (frame-root-window frame)))
      (set-window-buffer root buffer)
      (set-window-dedicated-p root t)
      (set-window-fringes root 0 0))
    frame))

(defun lispm-ui-popup-dispose (frame)
  "Delete popup FRAME, its shadow, its repaint timers and its buffer."
  (when (frame-live-p frame)
    (lispm-ui-popup--cancel-repaint frame)
    (let ((buffer (frame-parameter frame 'lispm-ui-popup-buffer))
          (shadow (frame-parameter frame 'lispm-ui-popup-shadow)))
      (when (frame-live-p shadow)
        (delete-frame shadow t))
      (delete-frame frame t)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

;;;; A short-lived spare for consecutive NS menus

;; Mapping and destroying two native windows can take much longer than
;; drawing the menu.  Retain at most one hidden pair, never the menu's
;; text, callbacks or keymap.  Nested levels must own distinct frames.
(cl-defstruct (lispm-ui-popup--spare (:constructor lispm-ui-popup--make-spare))
  frame buffer shadow palette timer)

(defvar lispm-ui-popup--spare nil
  "Hidden NS menu awaiting reuse, or nil.")

(defun lispm-ui-popup--forget (spare)
  "Remove SPARE from the cache and stop its expiry timer."
  (setq lispm-ui-popup--spare nil)
  (cancel-timer (lispm-ui-popup--spare-timer spare)))

(defun lispm-ui-popup--expire (spare)
  "Dispose of SPARE if still parked, even if its parent has gone away."
  (when (eq spare lispm-ui-popup--spare)
    (lispm-ui-popup--forget spare)
    (let ((buffer (lispm-ui-popup--spare-buffer spare)))
      (dolist (frame (list (lispm-ui-popup--spare-shadow spare)
                           (lispm-ui-popup--spare-frame spare)))
        (when (frame-live-p frame) (delete-frame frame t)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun lispm-ui-popup--take-menu (parent)
  "Take the spare menu for PARENT, rejecting stale frames and palettes."
  (when-let* ((spare lispm-ui-popup--spare))
    (let ((frame (lispm-ui-popup--spare-frame spare))
          (shadow (lispm-ui-popup--spare-shadow spare))
          (buffer (lispm-ui-popup--spare-buffer spare)))
      (if (and (frame-live-p frame) (not (frame-visible-p frame))
               (eq (frame-parent frame) parent)
               (buffer-live-p buffer)
               (eq buffer (frame-parameter frame 'lispm-ui-popup-buffer))
               (eq buffer (window-buffer (frame-root-window frame)))
               (eq (lispm-ui-popup--spare-palette spare) lispm-ui-current-palette)
               (frame-live-p shadow) (not (frame-visible-p shadow))
               (eq (frame-parent shadow) parent)
               (eq (frame-parameter frame 'lispm-ui-popup-shadow) shadow))
          (progn (lispm-ui-popup--forget spare) frame)
        (lispm-ui-popup--expire spare)
        nil))))

(defun lispm-ui-popup-menu-frame (parent width height)
  "Take a spare menu for PARENT or make a new one at WIDTH by HEIGHT.
The caller must size the frame after filling it."
  (or (and (eq (framep parent) 'ns) (lispm-ui-popup--take-menu parent))
      (lispm-ui-popup-make-frame parent width height)))

(defun lispm-ui-popup-release-menu (frame)
  "Release modal menu FRAME, briefly retaining one hidden NS menu pair."
  (let (parked)
    (unwind-protect
        (when-let* (((eq (frame-live-p frame) 'ns))
                    (shadow (frame-parameter frame 'lispm-ui-popup-shadow))
                    ((frame-live-p shadow))
                    (buffer (frame-parameter frame 'lispm-ui-popup-buffer))
                    ((buffer-live-p buffer))
                    ((eq buffer (window-buffer (frame-root-window frame)))))
          (when lispm-ui-popup--spare (lispm-ui-popup--expire lispm-ui-popup--spare))
          (make-frame-invisible frame t)
          (make-frame-invisible shadow t)
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (buffer-disable-undo)
              (erase-buffer)))
          (let ((spare (lispm-ui-popup--make-spare
                        :frame frame :shadow shadow :buffer buffer
                        :palette lispm-ui-current-palette)))
            (setf (lispm-ui-popup--spare-timer spare)
                  (run-at-time 15 nil #'lispm-ui-popup--expire spare))
            (setq lispm-ui-popup--spare spare parked t)))
      (unless parked (lispm-ui-popup-dispose frame)))))

(defun lispm-ui-popup--make-shadow (frame kind)
  "Create the shadow for FRAME of KIND menu or alert."
  (let* ((parent (frame-parent frame))
         (after-make-frame-functions nil)
         (before-make-frame-hook nil)
         (color (if (eq kind 'alert)
                    (lispm-ui-color :outline)
                  (lispm-ui-grey lispm-ui-current-palette #x22)))
         (size (if (and (eq kind 'menu) (eq (framep parent) 'ns))
                   (lispm-ui-popup--frame-size-params
                    parent (frame-pixel-width frame) (frame-pixel-height frame))
                 '((width . 2) (height . 1))))
         (shadow
          (make-frame
           `((parent-frame . ,parent)
             (minibuffer . nil) (no-accept-focus . t) (no-focus-on-map . t)
             (undecorated . t) (unsplittable . t) (no-other-frame . t)
             (child-frame-border-width . 0) (internal-border-width . 0)
             (left-fringe . 0) (right-fringe . 0)
             (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
             (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
             (cursor-type . nil) (no-special-glyphs . t)
             (desktop-dont-save . t) (visibility . nil)
             (background-color . ,color) ,@size))))
    (set-frame-parameter frame 'lispm-ui-popup-shadow shadow)
    (set-window-buffer (frame-root-window shadow) (get-buffer-create " *lispm-ui-shadow*"))
    (with-current-buffer " *lispm-ui-shadow*"
      (setq-local mode-line-format nil header-line-format nil tab-line-format nil cursor-type nil)
      (lispm-ui-popup-hold-size))
    shadow))

(defun lispm-ui-popup--shadow (frame kind)
  "Show the shadow of popup FRAME, a frame of its size a pixel down and right.
KIND is `menu', whose shadow is a dark grey line along its right and
bottom, or `alert', whose shadow is black.  The shadow is shown before
FRAME, so FRAME stands over it."
  (let ((shadow (or (frame-parameter frame 'lispm-ui-popup-shadow)
                    (lispm-ui-popup--make-shadow frame kind))))
    (lispm-ui-popup-set-size shadow (frame-pixel-width frame) (frame-pixel-height frame))
    (pcase-let ((`(,x . ,y) (frame-position frame)))
      (set-frame-position shadow (1+ x) (1+ y)))
    (make-frame-visible shadow)
    (raise-frame shadow)))

(defun lispm-ui-popup-fill (frame text)
  "Replace popup FRAME's text with TEXT, scrolled to its start."
  (let ((window (frame-root-window frame)))
    (unless (eq (frame-parameter frame 'lispm-ui-popup-buffer) (window-buffer window))
      (error "Popup no longer owns its window buffer"))
    (with-current-buffer (window-buffer window)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)))
    (set-window-start window 1)
    (set-window-point window 1)
    (set-window-hscroll window 0)))

(defun lispm-ui-popup-set-size (frame width height)
  "Make popup FRAME's text area WIDTH by HEIGHT pixels.
FRAME keeps that size while its buffer holds it, see
`lispm-ui-popup-hold-size'."
  (set-frame-parameter frame 'lispm-ui-popup-size (cons width height))
  (let ((window-min-width 1)
        (window-safe-min-width 1)
        (window-min-height 1)
        (window-safe-min-height 1)
        (frame-resize-pixelwise t))
    (unless (and (eq (framep frame) 'ns)
                 (= (frame-text-width frame) width)
                 (= (frame-text-height frame) height))
      (set-frame-size frame width height t))))

(defun lispm-ui-popup--keep-size (window)
  "Size WINDOW's frame again as `lispm-ui-popup-set-size' last did, once
Emacs has sized it anew.  This is a buffer-local
`window-size-change-functions' function."
  (let* ((frame (window-frame window))
         (size (frame-parameter frame 'lispm-ui-popup-size)))
    (when (and size (not (and (= (frame-text-width frame) (car size))
                              (= (frame-text-height frame) (cdr size)))))
      (lispm-ui-popup-set-size frame (car size) (cdr size)))))

(defun lispm-ui-popup-hold-size ()
  "Have the frame showing the current buffer hold the size
`lispm-ui-popup-set-size' gives it.
As its font changes, with `set-face-attribute' or a theme, Emacs sizes a
frame anew to whole lines and columns of the new font, and not below the
four lines and ten columns `window-min-height' and `window-min-width'
keep a window to.  The buffer asks its window for a line and a column
instead, as `lispm-ui-popup-set-size' does, and its frame is sized back
once Emacs has sized it."
  (setq-local window-min-height 1
              window-min-width 1
              window-safe-min-width 1)
  (add-hook 'window-size-change-functions #'lispm-ui-popup--keep-size nil t))

(defun lispm-ui-popup-show (frame x y &optional shadow)
  "Show popup FRAME with its top left at X, Y of its parent, kept inside it.
SHADOW, `menu' or `alert', casts its shadow, see `lispm-ui-popup--shadow'.
On a text terminal none is cast, and X, Y place the outline Emacs draws
round FRAME, a cell outside it, as they place the outline a graphical
display draws at FRAME's edge."
  (let ((parent (frame-parent frame)))
    (if (lispm-ui-tty-p parent)
        (set-frame-position frame
                            (1+ (max 0 (min x (- (frame-pixel-width parent) (frame-pixel-width frame) 2))))
                            (1+ (max 0 (min y (- (frame-pixel-height parent)
                                                 (frame-pixel-height frame) 2)))))
      (set-frame-position frame
                          (max 0 (min x (- (frame-pixel-width parent) (frame-pixel-width frame) 2)))
                          (max 0 (min y (- (frame-pixel-height parent)
                                           (frame-pixel-height frame) 2)))))
    (when (and shadow (lispm-ui-popup--shadow-supported-p parent))
      (when-let* ((old (frame-parameter frame 'lispm-ui-popup-shadow))
                  ((not (and (eq shadow 'menu) (eq (framep parent) 'ns)
                             (frame-live-p old) (not (frame-visible-p old))))))
        (when (frame-live-p old)
          (delete-frame old t))
        (set-frame-parameter frame 'lispm-ui-popup-shadow nil))
      (lispm-ui-popup--shadow frame shadow))
    (make-frame-visible frame)
    (raise-frame frame)
    (redisplay t)
    ;; NS has already ordered the shadow and menu synchronously.  An
    ;; additional raise of both after redisplay makes the shadow flash.
    (unless (and (eq shadow 'menu) (eq (framep parent) 'ns))
      (when-let* ((shadow-frame (frame-parameter frame 'lispm-ui-popup-shadow)))
        (when (frame-live-p shadow-frame)
          (raise-frame shadow-frame)))
      (when (frame-live-p frame) (raise-frame frame)))
    (when (frame-live-p frame) (lispm-ui-popup--schedule-repaint frame))))

(provide 'lispm-ui-popup)
;;; lispm-ui-popup.el ends here
