;;; lispm-ui-file-dialog-test.el --- File dialog navigation and preview tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-file-dialog

(ert-deftest lispm-ui-test-file-dialog-keys ()
  "The dialog choosing a file lists a folder's folders and the files it may
choose, hidden ones aside, by name; the keyboard selects, opens folders,
goes up, selects by the letters typed, chooses with Return, which
blinks the default button, and cancels with Escape or C-g.  The file
chosen is remembered among the recent ones."
  (lispm-ui-test--with-pictures
    (lispm-ui-test--with-file-dialog-keys
      (cl-flet ((choose (events &rest args)
                  (let ((unread-command-events events))
                    (apply #'lispm-ui-file-dialog :directory folder :predicate picture-p args))))
        (should (equal (choose '(return)) (expand-file-name "ada.png" folder)))
        (should (equal (car lispm-ui-choose-recent) (expand-file-name "ada.png" folder)))
        ;; Return blinked the default button.
        (should (seq-find (lambda (state) (eq (nth 2 state) 'choose)) shown))
        ;; Into albums, and its picture chosen.
        (should (equal (choose '(?\C-n return return)) (expand-file-name "albums/cover.png" folder)))
        ;; Into albums and up again, albums selected, then the next.
        (should (equal (choose '(?\C-n ?\C-f ?\d ?\C-n return)) (expand-file-name "bob.jpg" folder)))
        (should (equal (choose '(?b return)) (expand-file-name "bob.jpg" folder)))
        (should (equal (choose '(?\M-> ?\C-p return return)) (expand-file-name "albums/cover.png" folder)))
        ;; It opens on the file given, selected.
        (should (equal (choose '(return) :file (expand-file-name "bob.jpg" folder))
                       (expand-file-name "bob.jpg" folder)))
        ;; Unhandled events such as `switch-frame' do not redraw the dialog.
        (setq shown nil)
        (should-not (choose '((switch-frame dialog) header-line escape)))
        (should (= (length shown) 1))
        (should-not (choose '(escape)))
        (should-not (choose '(?\C-n ?\C-g)))))))

(ert-deftest lispm-ui-test-file-dialog-items ()
  "The dialog's list holds the folders and the files it may choose, sorted
by name or by date, the latest first, either way turned over; what is
selected stays selected as the order changes."
  (lispm-ui-test--with-pictures
    (let ((dialog (lispm-ui-file-dialog--make-dialog :predicate picture-p)))
      (lispm-ui-file-dialog--go dialog folder)
      (should (equal (mapcar #'car (lispm-ui-file-dialog--dialog-items dialog)) '("ada.png" "albums" "bob.jpg")))
      (should (equal (mapcar (lambda (item) (nth 2 item)) (lispm-ui-file-dialog--dialog-items dialog)) '(nil t nil)))
      (lispm-ui-file-dialog--select dialog 2)
      (setf (lispm-ui-file-dialog--dialog-sort dialog) 'date)
      (lispm-ui-file-dialog--sort dialog)
      (should (equal (mapcar #'car (lispm-ui-file-dialog--dialog-items dialog)) '("ada.png" "albums" "bob.jpg")))
      (setf (lispm-ui-file-dialog--dialog-descending dialog) t)
      (lispm-ui-file-dialog--sort dialog)
      (should (equal (mapcar #'car (lispm-ui-file-dialog--dialog-items dialog)) '("bob.jpg" "albums" "ada.png")))
      (should (equal (car (lispm-ui-file-dialog--item dialog)) "bob.jpg"))
      ;; Names sort whatever their case, the numbers in them counted.
      (make-directory (expand-file-name "Avatars" folder))
      (dolist (file '("Zed.png" "z10.png" "z9.png"))
        (write-region "" nil (expand-file-name file folder) nil 'silent))
      (setf (lispm-ui-file-dialog--dialog-sort dialog) 'name
            (lispm-ui-file-dialog--dialog-descending dialog) nil)
      (lispm-ui-file-dialog--go dialog folder)
      (should (equal (mapcar #'car (lispm-ui-file-dialog--dialog-items dialog))
                     '("ada.png" "albums" "Avatars" "bob.jpg" "z9.png" "z10.png" "Zed.png")))
      ;; Today's and yesterday's dates are said so.
      (should (equal (lispm-ui-file-dialog--date nil) "Today"))
      (should (equal (lispm-ui-file-dialog--date (time-subtract nil 86400)) "Yesterday")))))

(ert-deftest lispm-ui-test-file-dialog-mouse ()
  "The dialog's parts stand where it draws them and answer the mouse: a
click selects a row, a double click opens a folder, a heading sorts by
its column, the sort-direction button turns the order over, and the
scroll bar's arrows and track scroll the list."
  (lispm-ui-test--with-pictures
    (let* ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
           (dialog (lispm-ui-file-dialog--make-dialog :predicate picture-p))
           (layout (lispm-ui-file-dialog--layout)))
      (dotimes (i 20)
        (write-region "" nil (expand-file-name (format "z%02d.png" i) folder) nil 'silent))
      (lispm-ui-file-dialog--go dialog folder)
      (cl-flet ((click (part &optional dx dy double)
                  (pcase-let ((`(,x ,y ,_ ,_) (plist-get layout part)))
                    (cl-letf (((symbol-function 'lispm-ui-modal-over)
                               (lambda (event _frame) (event-start event))))
                      (lispm-ui-file-dialog--click
                       'dialog dialog
                       (list (if double 'double-down-mouse-1 'down-mouse-1)
                             (list (selected-window) 1 (cons (+ x (or dx 0)) (+ y (or dy 0))) 0)))))))
        ;; The parts do not overlap: the list and the preview, the buttons.
        (pcase-let ((`(,lx ,_ ,lw ,_) (plist-get layout :list))
                    (`(,px ,_ ,pw ,_) (plist-get layout :preview))
                    (`(,cx ,_ ,cw ,_) (plist-get layout :cancel))
                    (`(,ox ,_ ,ow ,_) (plist-get layout :choose)))
          (should (< (+ lx lw) px))
          (should (< (+ cx cw) ox))
          (should (<= (+ ox ow 3) (+ px pw)))
          (should (<= (+ px pw) (plist-get layout :width))))
        (should (eq (lispm-ui-file-dialog--hit dialog layout (+ (nth 0 (plist-get layout :cancel)) 5)
                                               (+ (nth 1 (plist-get layout :cancel)) 5))
                    'cancel))
        ;; The third row selected, then albums opened with a double click.
        (click :rows 40 (+ 5 (* 2 lispm-ui-file-dialog-row-height)))
        (should (equal (car (lispm-ui-file-dialog--item dialog)) "bob.jpg"))
        (click :rows 40 (+ 5 lispm-ui-file-dialog-row-height) t)
        (should (string-suffix-p "albums/" (lispm-ui-file-dialog--dialog-directory dialog)))
        (lispm-ui-file-dialog--up dialog)
        ;; The Date Modified heading sorts by date, the latest first.
        (click :header (- (nth 2 (plist-get layout :header)) 30) 5)
        (should (eq (lispm-ui-file-dialog--dialog-sort dialog) 'date))
        (click :header (- (nth 2 (plist-get layout :header)) 5) 5)
        (should (lispm-ui-file-dialog--dialog-descending dialog))
        (click :header 20 5)
        (should (eq (lispm-ui-file-dialog--dialog-sort dialog) 'name))
        ;; The scroll bar's down arrow scrolls a row, the track a page.
        (pcase-let* ((`(,_ ,_ ,_ ,height) (plist-get layout :scroll))
                     (bar (lispm-ui-scroll-layout height)))
          (setf (lispm-ui-file-dialog--dialog-top dialog) 0)
          (click :scroll 5 (+ (plist-get bar :down) 5))
          (should (= (lispm-ui-file-dialog--dialog-top dialog) 1))
          (click :scroll 5 (+ (plist-get bar :up) 5))
          (should (= (lispm-ui-file-dialog--dialog-top dialog) 0))
          (click :scroll 5 (- (plist-get bar :up) 3))
          (should (= (lispm-ui-file-dialog--dialog-top dialog) lispm-ui-file-dialog-rows)))))))

(ert-deftest lispm-ui-test-file-dialog-scroll-hit ()
  "Only visible controls act, whether the arrows flank the track or follow it."
  (dolist (look '(platinum genera win3 os2 phosphor neon))
    (let* ((lispm-ui-look look)
           (dialog (lispm-ui-file-dialog--make-dialog :items (make-list 100 nil) :top 35))
           (layout (lispm-ui-file-dialog--layout))
           (scroll (plist-get layout :scroll))
           (height (nth 3 scroll))
           (bar (lispm-ui-scroll-layout height))
           (arrow (plist-get bar :arrow))
           (thumb (lispm-ui-file-dialog--thumb dialog height)))
      (cl-flet ((hit (at)
                  (lispm-ui-file-dialog--hit dialog layout (+ 5 (car scroll))
                                             (+ at (cadr scroll)))))
        (dolist (dy (list 0 (1- arrow)))
          (should (equal (hit (+ (plist-get bar :up) dy)) '(scroll . up)))
          (should (equal (hit (+ (plist-get bar :down) dy)) '(scroll . down))))
        (should (equal (hit (1- (car thumb))) '(scroll . page-up)))
        (should (equal (hit (car thumb)) '(scroll . thumb)))
        (should (equal (hit (1- (+ (car thumb) (cdr thumb)))) '(scroll . thumb)))
        (should (equal (hit (+ (car thumb) (cdr thumb))) '(scroll . page-down)))
        (setf (lispm-ui-file-dialog--dialog-items dialog) nil
              (lispm-ui-file-dialog--dialog-top dialog) 0)
        (should-not (hit (plist-get bar :up)))
        (should-not (hit (plist-get bar :down)))
        (should-not (hit (car thumb)))))))

(ert-deftest lispm-ui-test-file-dialog-win3-compact-scroll-hit ()
  "The outline of a short arrowless Win3 bar has no action."
  (let* ((lispm-ui-look 'win3)
         (dialog (lispm-ui-file-dialog--make-dialog :items (make-list 100 nil)))
         (layout (lispm-ui-file-dialog--layout))
         (scroll (plist-get layout :scroll)))
    (dolist (height '(12 15 17))
      (setf (nth 3 scroll) height)
      (cl-flet ((hit (y)
                  (lispm-ui-file-dialog--hit dialog layout (+ 5 (car scroll))
                                             (+ y (cadr scroll)))))
        (should-not (hit 0))
        (should (equal (hit 1) '(scroll . thumb)))
        (should (equal (hit (- height 2)) '(scroll . page-down)))
        (should-not (hit (1- height)))))))

(ert-deftest lispm-ui-test-file-dialog-scroll-drag ()
  "Keep the grab offset and use the release position even without motion events."
  (dolist (look '(platinum genera win3 os2 phosphor neon))
    (let* ((lispm-ui-look look)
           (dialog (lispm-ui-file-dialog--make-dialog :items (make-list 1000 nil)))
           (scroll (plist-get (lispm-ui-file-dialog--layout) :scroll))
           (height (nth 3 scroll))
           (bar (lispm-ui-scroll-layout height))
           (track (plist-get bar :track))
           (last (- (+ track (plist-get bar :track-length))
                    (cdr (lispm-ui-file-dialog--thumb dialog height))))
           (max-top (- 1000 lispm-ui-file-dialog-rows))
           (grab 2)
           shown)
      (cl-labels ((pos (at)
                    (list (selected-window) 1
                          (cons (+ 5 (car scroll)) (+ (cadr scroll) at grab)) 0))
                  (drag (from to &optional via)
                    (setf (lispm-ui-file-dialog--dialog-top dialog) from)
                    (let* ((start (pos (car (lispm-ui-file-dialog--thumb dialog height))))
                           (release (list 'drag-mouse-1 start (pos to)))
                           (events (if via (list (list 'mouse-movement (pos via)) release)
                                     (list release))))
                      (cl-letf (((symbol-function 'lispm-ui-modal-read)
                                 (lambda () (or (pop events) (ert-fail "Read past release"))))
                                ((symbol-function 'lispm-ui-file-dialog--show)
                                 (lambda (_ dlg) (push (lispm-ui-file-dialog--dialog-top dlg) shown))))
                        (lispm-ui-file-dialog--click
                         (selected-frame) dialog (list 'down-mouse-1 start)))
                      (should-not events)
                      (lispm-ui-file-dialog--dialog-top dialog))))
        (should (= (drag 0 last) max-top))
        (should (= (drag max-top track) 0))
        (should (= (drag 0 track last) 0))
        (should (memq max-top shown))
        ;; Many rows share a pixel.  A plain click cannot change the row.
        (setf (lispm-ui-file-dialog--dialog-top dialog) 353)
        (should (= (drag 353 (car (lispm-ui-file-dialog--thumb dialog height))) 353))))))

(ert-deftest lispm-ui-test-file-dialog-drawn ()
  "The dialog is drawn as one image as wide and tall as its layout says,
its title, headings, items and buttons on it."
  (lispm-ui-test--with-pictures
    (let* ((lispm-ui-current-palette (lispm-ui-test--classic-palette))
           (dialog (lispm-ui-file-dialog--make-dialog :title "Choose a Picture" :predicate picture-p :preview t))
           (layout (lispm-ui-file-dialog--layout)))
      (lispm-ui-file-dialog--go dialog folder)
      (let ((text (with-temp-buffer
                    (svg-print (lispm-ui-file-dialog-draw dialog lispm-ui-current-palette))
                    (buffer-string))))
        (should (string-match-p (format "width=\"%d\"" (plist-get layout :width)) text))
        (dolist (word '("Choose a Picture" "Name" "Date Modified" "ada.png" "albums" "bob.jpg" "Cancel" "Choose"))
          (should (string-search word text)))
        (should-not (string-search "notes.txt" text))))))

(ert-deftest lispm-ui-test-file-dialog-ink ()
  "The selected row's name is drawn in the dialog's ink for it, on the
outline, the others' in the text colour, though a palette colours the
face their names are measured in."
  (lispm-ui-test--keeping-faces '(lispm-ui-list)
    (set-face-attribute 'lispm-ui-list nil :foreground "#123456")
    (let* ((palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
           (lispm-ui-current-palette palette)
           (lispm-ui-choose-recent nil)
           (dialog (lispm-ui-file-dialog--make-dialog
                    :title "Choose a Picture" :directory "/Pictures/Holidays/"
                    :items `(("albums" "/Pictures/Holidays/albums" t ,(current-time))
                             ("ada.png" "/Pictures/Holidays/ada.png" nil ,(current-time)))
                    :selected 1))
           (fills (lispm-ui-test--text-fills (lispm-ui-file-dialog-draw dialog palette))))
      (should-not (equal (lispm-ui-grey palette #xFF) (plist-get palette :text)))
      (should (equal (alist-get "ada.png" fills nil nil #'equal) (lispm-ui-grey palette #xFF)))
      (should (equal (alist-get "albums" fills nil nil #'equal) (plist-get palette :text))))))

(ert-deftest lispm-ui-test-file-dialog-fallback ()
  "Where no dialog can be drawn, the file is read in the minibuffer, never
in the system's own panel, among the files the dialog would list."
  (lispm-ui-test--with-pictures
    (let ((asked nil))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (_prompt directory _default _mustmatch _initial predicate)
                   (push (list directory use-dialog-box (funcall predicate (expand-file-name "notes.txt" folder))
                               (and (funcall predicate (expand-file-name "ada.png" folder)) t))
                         asked)
                   (expand-file-name "ada.png" folder))))
        (should (equal (lispm-ui-file-dialog :directory folder :predicate picture-p)
                       (expand-file-name "ada.png" folder)))
        (should (equal asked `((,folder nil nil t))))))))

(ert-deftest lispm-ui-test-file-dialog-by-default ()
  "LispM UI's dialog chooses a file unless an interface shows its own;
where it cannot be drawn, without a palette or on a text terminal, the
minibuffer asks.  The files chosen lately are kept from one session to
the next with savehist."
  (should (eq (default-value 'lispm-ui-choose-file-function) #'lispm-ui-file-dialog))
  (let ((lispm-ui-current-palette nil)
        (asked nil))
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (&rest _) (setq asked t) (expand-file-name "missing" temporary-file-directory))))
      (should-not (lispm-ui-choose-file :directory temporary-file-directory))
      (should asked)))
  ;; A form's picture is chosen so too, the dialog titled for a picture
  ;; and previewing it.
  (let* ((asked nil)
         (lispm-ui-choose-file-function (lambda (&rest args) (setq asked args) "/tmp/ada.png")))
    (should (eq (default-value 'lispm-ui-form-choose-file-function) #'lispm-ui-form-choose-file))
    (should (equal (lispm-ui-form-choose-file 'picture "Picture" "/tmp/bob.png" #'ignore) "/tmp/ada.png"))
    (should (equal asked '(:title "Choose a Picture" :file "/tmp/bob.png" :directory "/tmp/"
                                  :predicate ignore :preview t))))
  (require 'savehist)
  (should (memq 'lispm-ui-choose-recent savehist-additional-variables)))

(ert-deftest lispm-ui-test-file-dialog-directory-only ()
  "When `:predicate' is `file-directory-p', the file dialog chooses the
selected folder or the current folder, while right-arrow or double-click
still enters a folder."
  (lispm-ui-test--with-pictures
    (lispm-ui-test--with-file-dialog-keys
      (cl-flet ((choose (events)
                  (let ((unread-command-events events))
                    (lispm-ui-file-dialog :directory folder
                                          :predicate #'file-directory-p))))
        ;; Return chooses the selected folder (albums).
        (should (equal (choose '(return))
                       (file-name-as-directory (expand-file-name "albums" folder))))
        ;; C-f enters albums, then Return chooses albums itself (since it has no subfolders).
        (should (equal (choose '(?\C-f return))
                       (file-name-as-directory (expand-file-name "albums" folder))))))))

(provide 'lispm-ui-file-dialog-test)
;;; lispm-ui-file-dialog-test.el ends here
