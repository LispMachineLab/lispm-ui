;;; lispm-ui-file-dialog-view.el --- File dialog layout and drawing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Use shared geometry for hit testing and drawing the list, preview and controls.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-i18n)
(require 'lispm-ui-palette)
(require 'lispm-ui-text)
(require 'lispm-ui-draw)
(require 'lispm-ui-controls)
(require 'lispm-ui-list)
(require 'lispm-ui-scroll)
(require 'lispm-ui-window)
(require 'lispm-ui-icons)
(require 'lispm-ui-popup)
(require 'lispm-ui-alert)
(require 'lispm-ui-modal)
(require 'lispm-ui-file-dialog-model)

;;;; Layout

(defun lispm-ui-file-dialog--button-labels (dialog)
  "Return the labels of DIALOG's buttons, (CANCEL . DEFAULT): the default
button opens a folder selected and chooses a file."
  (cons (lispm-ui-tr "Cancel")
        (if (and (nth 2 (lispm-ui-file-dialog--item dialog))
                 (not (lispm-ui-file-dialog--directory-only-p dialog)))
            (lispm-ui-tr "Open")
          (lispm-ui-tr "Choose"))))

(defun lispm-ui-file-dialog--layout ()
  "Return where the dialog draws its parts, a plist of (X Y WIDTH HEIGHT)
in pixels from its outline's top left, and its :width and :height.
They stand as Navigation Services stood them: the pop-up menu of folders
at the top left, the Shortcuts and Recent buttons at the top right, the
list under them, its :header, :rows and :scroll bar, the :preview
beside it, and the buttons at the bottom right, the default
\(:choose) last, its ring outside its place."
  (let* ((w lispm-ui-file-dialog-width)
         (body (1+ lispm-ui-title-bar-height))
         (list-y (+ body 41))
         (list-w 260)
         (rows-h (* lispm-ui-file-dialog-rows lispm-ui-file-dialog-row-height))
         (list-h (+ 1 lispm-ui-list-header-height rows-h 1))
         (rows-y (+ list-y 1 lispm-ui-list-header-height))
         (pane-x (+ 15 list-w 5))
         (right (- w 15))
         (buttons-y (+ list-y list-h 16))
         (labels (list (lispm-ui-tr "Cancel") (lispm-ui-tr "Open") (lispm-ui-tr "Choose")))
         (choose-w (max (lispm-ui-push-button-width (nth 1 labels))
                        (lispm-ui-push-button-width (nth 2 labels))))
         (cancel-w (lispm-ui-push-button-width (nth 0 labels)))
         (choose-x (- right 3 choose-w)))
    (list :width w :height (+ buttons-y lispm-ui-button-height 15)
          :location (list 17 (+ body 13) 193 lispm-ui-button-height)
          :shortcuts (list (- right 31 4 31) (+ body 10) 31 27)
          :recent (list (- right 31) (+ body 10) 31 27)
          :list (list 15 list-y list-w list-h)
          :header (list 16 (1+ list-y) (- list-w 2) lispm-ui-list-header-height)
          :rows (list 16 rows-y (- list-w 2 lispm-ui-scroll-width) rows-h)
          :date 96
          :scroll (list (- (+ 15 list-w) lispm-ui-scroll-width) rows-y
                        lispm-ui-scroll-width (1+ rows-h))
          :preview (list pane-x list-y (- right pane-x) list-h)
          :cancel (list (- choose-x 3 lispm-ui-alert-button-gap cancel-w) buttons-y cancel-w
                        lispm-ui-button-height)
          :choose (list choose-x buttons-y choose-w lispm-ui-button-height))))

(defun lispm-ui-file-dialog--hit (dialog layout x y)
  "Return what of DIALOG, laid out as LAYOUT says, is at X, Y: `location',
`shortcuts', `recent', `cancel' or `choose'; (header . COLUMN), COLUMN
`name', `date' or `direction'; (row . INDEX) of an item; (scroll .
PART), PART `up', `down', `page-up', `page-down' or `thumb'; or nil."
  (cl-flet ((in (part) (lispm-ui-modal-inside-p (plist-get layout part) x y)))
    (cond
     ((in :location) 'location)
     ((in :shortcuts) 'shortcuts)
     ((in :recent) 'recent)
     ((in :cancel) 'cancel)
     ((in :choose) 'choose)
     ((in :header)
      (pcase-let ((`(,left ,_ ,width ,_) (plist-get layout :header)))
        (cons 'header (cond ((>= x (- (+ left width) 16)) 'direction)
                            ((>= x (- (+ left width) 16 (plist-get layout :date))) 'date)
                            (t 'name)))))
     ((in :rows)
      (let ((index (+ (lispm-ui-file-dialog--dialog-top dialog)
                      (/ (- y (nth 1 (plist-get layout :rows))) lispm-ui-file-dialog-row-height))))
        (when (< index (length (lispm-ui-file-dialog--dialog-items dialog)))
          (cons 'row index))))
     ((in :scroll)
      (pcase-let* ((`(,_ ,top ,_ ,height) (plist-get layout :scroll))
                   (bar (lispm-ui-scroll-layout height))
                   (at (- y top))
                   (arrow (plist-get bar :arrow))
                   (thumb (lispm-ui-file-dialog--thumb dialog height)))
        ;; Mac OS 9 puts both arrows below the track.  Other looks can
        ;; put one above it, or leave only the track inside an outline.
        (cl-flet ((inside (key size)
                    (let ((start (plist-get bar key)))
                      (and (<= start at) (< at (+ start size))))))
          (when thumb
            (cond ((inside :up arrow) '(scroll . up))
                  ((inside :down arrow) '(scroll . down))
                  ((inside :track (plist-get bar :track-length))
                   (cons 'scroll
                         (cond ((< at (car thumb)) 'page-up)
                               ((>= at (+ (car thumb) (cdr thumb))) 'page-down)
                               (t 'thumb))))))))))))

(defun lispm-ui-file-dialog--thumb (dialog height)
  "Return the thumb of DIALOG's scroll bar HEIGHT tall, see
`lispm-ui-scroll-thumb', or nil when every item shows."
  (let ((top (lispm-ui-file-dialog--dialog-top dialog)))
    (lispm-ui-scroll-thumb height top (+ top lispm-ui-file-dialog-rows)
                           0 (length (lispm-ui-file-dialog--dialog-items dialog)))))

;;;; Drawing

;; Only in an Emacs that draws images.
(declare-function image-size "image.c" (spec &optional pixels frame))

(defun lispm-ui-file-dialog--svg-embeddable-type-p (type)
  "Return non-nil when image TYPE can be embedded directly into an SVG."
  (and (memq type '(png jpeg gif webp svg)) t))

(defun lispm-ui-file-dialog--converted-png-bytes (file)
  "Convert image FILE to PNG bytes via `sips' or `ffmpeg', or return nil."
  (let ((tmp (make-temp-file "lispm-ui-preview-" nil ".png")))
    (unwind-protect
        (when (and (cond ((and (eq system-type 'darwin) (executable-find "sips"))
                          (zerop (call-process "sips" nil nil nil "-Z" "512"
                                               "-s" "format" "png"
                                               (expand-file-name file) "--out" tmp)))
                         ((executable-find "ffmpeg")
                          (zerop (call-process "ffmpeg" nil nil nil "-v" "error" "-y"
                                               "-i" (expand-file-name file)
                                               "-vf" "scale='min(512,iw)':-2"
                                               "-frames:v" "1" tmp))))
                   (file-readable-p tmp)
                   (> (or (file-attribute-size (file-attributes tmp)) 0) 0))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally tmp)
            (buffer-string)))
      (ignore-errors (delete-file tmp)))))

(defun lispm-ui-file-dialog--picture (dialog file)
  "Return the picture in FILE as DIALOG previews it, (DATA TYPE WIDTH
HEIGHT), DATA its bytes, or nil where it cannot be shown.  Each is read
once while the dialog is open."
  (let ((pictures (lispm-ui-file-dialog--dialog-pictures dialog)))
    (with-memoization (gethash file pictures)
      (ignore-errors
        (when (and (display-images-p)
                   (< (or (file-attribute-size (file-attributes file)) 0) lispm-ui-file-dialog-preview-limit))
          (let* ((type (image-supported-file-p file))
                 (size (and type (image-size (create-image file type) t))))
            (when size
              (if (lispm-ui-file-dialog--svg-embeddable-type-p type)
                  (list (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally file)
                          (buffer-string))
                        type (car size) (cdr size))
                (when-let* ((png-bytes (lispm-ui-file-dialog--converted-png-bytes file)))
                  (list png-bytes 'png (car size) (cdr size)))))))))))

(defun lispm-ui-file-dialog--draw-picture (svg dialog rect palette)
  "Draw on SVG the preview of DIALOG's item selected in RECT, the pane's
inside, and its size under it, if it is a picture."
  (when-let* (((lispm-ui-file-dialog--dialog-preview dialog))
              (item (lispm-ui-file-dialog--item dialog))
              ((not (nth 2 item)))
              (picture (lispm-ui-file-dialog--picture dialog (nth 1 item))))
    (pcase-let* ((`(,data ,type ,pw ,ph) picture)
                 (`(,x ,y ,w ,h) rect)
                 (room-h (- h 22))
                 (scale (min 1.0 (/ (float w) pw) (/ (float room-h) ph)))
                 (iw (max 1 (round (* pw scale))))
                 (ih (max 1 (round (* ph scale))))
                 (ix (+ x (/ (- w iw) 2)))
                 (iy (+ y (/ (- room-h ih) 2))))
      (svg-embed svg data (format "image/%s" (pcase type ('svg "svg+xml") (_ type))) t
                 :x ix :y iy :width iw :height ih)
      (lispm-ui-svg-content svg (format "%d × %d" pw ph)
                            (+ x (/ (- w (lispm-ui-text-width
                                          (format "%d × %d" pw ph)
                                          'lispm-ui-small))
                                    2))
                            (+ y room-h 4) 16 (plist-get palette :muted)
                            'lispm-ui-small))))

(defun lispm-ui-file-dialog--draw-title (svg width title palette)
  "Draw on SVG a movable modal window's title bar WIDTH wide reading TITLE,
inside the outline: ridges either side of the title, and no boxes."
  (let* ((label (let ((label (copy-sequence title)))
                  (add-face-text-property 0 (length label) 'lispm-ui-title t label)
                  label))
         (layout (lispm-ui-title-layout
                  width (lispm-ui-text-width label 'lispm-ui-title)
                  '(nil nil nil)))
         (label (lispm-ui-text-fit label (plist-get layout :title))))
    (lispm-ui-svg-embed
     svg (lispm-ui-draw-title-part palette width :active t :lead t :trail t
                                   :ridges (plist-get layout :ridges)
                                   :label label :label-x (plist-get layout :label-x))
     1 1 width lispm-ui-title-bar-height)))

(defun lispm-ui-file-dialog--draw-location (svg dialog rect palette)
  "Draw on SVG in RECT the pop-up menu of the folder DIALOG shows: the
folder's icon and name, and the menu's arrows."
  (pcase-let* ((`(,x ,y ,w ,_) rect)
               (state (and (eq (lispm-ui-file-dialog--dialog-pressed dialog) 'location) 'pressed))
               (directory (lispm-ui-file-dialog--dialog-directory dialog))
               (name (or (file-name-nondirectory (directory-file-name directory)) ""))
               (label (concat (lispm-ui-icon "folder") " "
                              (lispm-ui-text-fit
                               (propertize (if (string-empty-p name) "/" name) 'face 'lispm-ui-title)
                               (- w 52)))))
    (lispm-ui-svg-embed svg (lispm-ui-draw-popup-button palette "" w :state state)
                        x y w lispm-ui-button-height)
    (lispm-ui-svg-content svg label (+ x 8) y lispm-ui-button-height
                          (plist-get (lispm-ui-push-button-colors palette state) :label)
                          'lispm-ui-title)))

(defun lispm-ui-file-dialog--draw-place-button (svg rect palette state kind)
  "Draw on SVG in RECT the bevel button of KIND, `shortcuts' or `recent', in
STATE: a disk for the usual places, a clock for the files chosen lately,
and the small arrow of a button popping up a menu."
  (pcase-let* ((`(,x ,y ,w ,h) rect)
               (ink (if (eq state 'disabled)
                        (lispm-ui-grey palette #x99)
                      (plist-get palette :outline))))
    (lispm-ui-svg-embed svg (lispm-ui-draw-bevel-button palette w h :state state)
                        x y w h)
    (if (eq kind 'shortcuts)
        (lispm-ui-svg-icon svg (lispm-ui-icon-file "disk") (+ x 5) (+ y 5) 16)
      (let ((cx (+ x 13)) (cy (+ y 13)))
        (svg-circle svg cx cy 6.5 :fill (if (eq state 'disabled)
                                            (lispm-ui-grey palette #xDD)
                                          (lispm-ui-grey palette #xFF))
                    :stroke ink)
        (svg-line svg cx cy cx (- cy 4) :stroke ink)
        (svg-line svg cx cy (+ cx 3) cy :stroke ink)))
    (svg-polygon svg (list (cons (+ x w -9) (+ y h -8)) (cons (+ x w -4) (+ y h -8))
                           (cons (+ x w -6.5) (+ y h -5.5)))
                 :fill ink)))

(defun lispm-ui-file-dialog--draw-list (svg dialog layout palette)
  "Draw on SVG DIALOG's list as LAYOUT places it: its headings, its rows,
the sorted column darker, the item selected in reverse, and its scroll
bar."
  (pcase-let* ((grey (lambda (level) (lispm-ui-grey palette level)))
               (`(,lx ,ly ,lw ,lh) (plist-get layout :list))
               (`(,hx ,hy ,hw ,hh) (plist-get layout :header))
               (`(,rx ,ry ,rw ,_) (plist-get layout :rows))
               (`(,sx ,sy ,sw ,sh) (plist-get layout :scroll))
               (date-w (plist-get layout :date))
               (name-w (- rw date-w))
               (by-date (eq (lispm-ui-file-dialog--dialog-sort dialog) 'date))
               (items (lispm-ui-file-dialog--dialog-items dialog))
               (top (lispm-ui-file-dialog--dialog-top dialog))
               (text (plist-get palette :text)))
    (lispm-ui-svg-fill svg lx ly lw lh (plist-get palette :outline))
    (cl-flet ((heading (label width)
                ;; A heading longer than its column is cut short, as a
                ;; longer language's may be.
                (lispm-ui-text-fit (propertize label 'face 'lispm-ui-list) width)))
      (lispm-ui-svg-embed
       svg (lispm-ui-draw-list-header
            palette (list (list (heading (lispm-ui-tr "Name") (- name-w 34)) name-w (not by-date) 28)
                          (list (heading (lispm-ui-tr "Date Modified") (- date-w 10)) date-w by-date 6)))
       hx hy hw hh))
    (dotimes (row lispm-ui-file-dialog-rows)
      (let ((y (+ ry (* row lispm-ui-file-dialog-row-height)))
            (index (+ top row)))
        (lispm-ui-svg-fill svg rx y name-w (1- lispm-ui-file-dialog-row-height)
                           (funcall grey (if by-date #xEE #xDD)))
        (lispm-ui-svg-fill svg (+ rx name-w) y date-w (1- lispm-ui-file-dialog-row-height)
                           (funcall grey (if by-date #xDD #xEE)))
        (lispm-ui-svg-row svg rx (+ rx rw -1) (+ y lispm-ui-file-dialog-row-height -1)
                          (funcall grey #xFF))
        (when-let* ((item (nth index items)))
          (pcase-let* ((`(,name ,file ,folder ,time) item)
                       (selected (eql index (lispm-ui-file-dialog--dialog-selected dialog)))
                       (label (lispm-ui-text-fit (propertize name 'face 'lispm-ui-list)
                                                 (- name-w 34)))
                       (label-w (lispm-ui-text-width label 'lispm-ui-list)))
            (lispm-ui-svg-icon
             svg (lispm-ui-icon-file (if folder "folder" (lispm-ui-file-icon-name file)))
             (+ rx 8) (+ y 2) 16)
            (when selected
              (lispm-ui-svg-fill svg (+ rx 26) (+ y 2) (+ label-w 4) 15 (plist-get palette :outline)))
            (lispm-ui-svg-content svg label (+ rx 28) y (1- lispm-ui-file-dialog-row-height)
                                  (if selected (funcall grey #xFF) text)
                                  'lispm-ui-list)
            (lispm-ui-svg-content svg (lispm-ui-file-dialog--date time) (+ rx name-w 6) y
                                  (1- lispm-ui-file-dialog-row-height) text
                                  'lispm-ui-list)))))
    (lispm-ui-svg-embed
     svg (lispm-ui-draw-scroll-bar palette sh (lispm-ui-file-dialog--thumb dialog sh) t)
     sx sy sw sh)))

(defun lispm-ui-file-dialog-draw (dialog palette)
  "Return an SVG of DIALOG in PALETTE, laid out by `lispm-ui-file-dialog--layout'.
It is drawn as Mac OS 9 drew a movable modal window: outlined, its title
bar ridged either side of its title and holding no boxes, its body
grey, lit along its top and left inside and shaded along its bottom
and right; the controls as Navigation Services drew them."
  (let* ((layout (lispm-ui-file-dialog--layout))
         (w (plist-get layout :width))
         (h (plist-get layout :height))
         (svg (svg-create w h))
         (grey (lambda (level) (lispm-ui-grey palette level)))
         (pressed (lispm-ui-file-dialog--dialog-pressed dialog))
         (labels (lispm-ui-file-dialog--button-labels dialog))
         (body (1+ lispm-ui-title-bar-height)))
    (lispm-ui-svg-fill svg 0 0 w h (plist-get palette :outline))
    (lispm-ui-svg-fill svg 1 1 (- w 2) (- h 2) (funcall grey #xDD))
    (lispm-ui-file-dialog--draw-title svg (- w 2) (lispm-ui-file-dialog--dialog-title dialog) palette)
    (lispm-ui-svg-row svg 2 (- w 4) (1+ body) (funcall grey #xFF))
    (lispm-ui-svg-column svg 2 (1+ body) (- h 4) (funcall grey #xFF))
    (lispm-ui-svg-row svg 3 (- w 3) (- h 3) (funcall grey #x99))
    (lispm-ui-svg-column svg (- w 3) (+ body 2) (- h 3) (funcall grey #x99))
    (lispm-ui-file-dialog--draw-location svg dialog (plist-get layout :location) palette)
    (lispm-ui-file-dialog--draw-place-button svg (plist-get layout :shortcuts) palette
                                             (and (eq pressed 'shortcuts) 'pressed) 'shortcuts)
    (lispm-ui-file-dialog--draw-place-button svg (plist-get layout :recent) palette
                                             (cond ((eq pressed 'recent) 'pressed)
                                                   ((null (lispm-ui-file-dialog--recent dialog)) 'disabled))
                                             'recent)
    (lispm-ui-file-dialog--draw-list svg dialog layout palette)
    ;; The preview pane, sunk into the body.
    (pcase-let ((`(,x ,y ,pw ,ph) (plist-get layout :preview)))
      (lispm-ui-svg-row svg x (+ x pw -2) y (funcall grey #x88))
      (lispm-ui-svg-column svg x y (+ y ph -2) (funcall grey #x88))
      (lispm-ui-svg-row svg (1+ x) (+ x pw -1) (+ y ph -1) (funcall grey #xFF))
      (lispm-ui-svg-column svg (+ x pw -1) (1+ y) (+ y ph -1) (funcall grey #xFF))
      (lispm-ui-file-dialog--draw-picture svg dialog (list (+ x 8) (+ y 8) (- pw 16) (- ph 16)) palette))
    (pcase-dolist (`(,part ,label ,default) `((:cancel ,(car labels) nil) (:choose ,(cdr labels) t)))
      (pcase-let ((`(,x ,y ,bw ,_) (plist-get layout part)))
        (lispm-ui-svg-push-button
         svg x y palette label bw
         :default default
         :state (cond ((eq pressed (intern (substring (symbol-name part) 1))) 'pressed)
                      ((and default
                            (null (lispm-ui-file-dialog--item dialog))
                            (not (lispm-ui-file-dialog--directory-only-p dialog)))
                       'disabled)))))
    svg))

(defun lispm-ui-file-dialog--show (frame dialog)
  "Show DIALOG in its popup FRAME, drawn anew."
  (when (frame-live-p frame)
    (lispm-ui-popup-fill
     frame (propertize " " 'display (lispm-ui-svg-image
                                     (lispm-ui-file-dialog-draw dialog lispm-ui-current-palette))))
    (redisplay t)))

(provide 'lispm-ui-file-dialog-view)
;;; lispm-ui-file-dialog-view.el ends here
