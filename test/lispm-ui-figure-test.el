;;; lispm-ui-figure-test.el --- Test figures with styled text  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Check display properties in batch Emacs without rendering an image.

;;; Code:

(require 'ert)
(require 'button)
(require 'cl-lib)
(require 'lispm-ui-controls)
(require 'lispm-ui-figure)

(defconst lispm-ui-figure-test--image
  '(image :type svg :data "<svg width='90' height='70'/>" :ascent center
          :map (((rect . ((0 . 0) . (35 . 35))) top (pointer hand))))
  "Image carrying an interactive region, shared by all its slices.")

(defun lispm-ui-figure-test--displays (text)
  "Return the non-nil display properties of TEXT in reading order."
  (cl-loop for i below (length text)
           for item = (get-text-property i 'display text)
           when item collect item))

(ert-deftest lispm-ui-figure-test-covers-image-and-preserves-map ()
  "Vary slice heights, leave the last band short and share one image map."
  (let* ((lines '((30 . "Title") "Body" (8 . "")))
         (out (lispm-ui-figure lispm-ui-figure-test--image lines
                               :width 90 :height 70 :row-height 20
                               :indent 4 :gap 7))
         (displays (lispm-ui-figure-test--displays out))
         (images (cl-remove-if-not (lambda (item) (consp (car item))) displays)))
    (should (equal (mapcar #'car images)
                   '((slice 0 0 90 30) (slice 0 30 90 20)
                     (slice 0 50 90 8) (slice 0 58 90 12))))
    (dolist (slice images)
      (should (eq (cadr slice) lispm-ui-figure-test--image)))
    (should (= 4 (cl-count '(space :width (4) :height (1) :ascent 100)
                           displays :test #'equal)))
    ;; Only the title and body have text to align.  A font-height spacer
    ;; would push the eight-pixel empty row off its baseline.
    (should (= 2 (cl-count '(space :align-to (101)) displays :test #'equal)))
    (should (equal lines '((30 . "Title") "Body" (8 . ""))))
    (should (string-suffix-p "\n" out))))

(ert-deftest lispm-ui-figure-test-centers-once-without-changing-input ()
  "Share one centered image across rows without editing the input or map."
  (dolist (ascent '(0 100 50 nil))
    (let* ((map (plist-get (cdr lispm-ui-figure-test--image) :map))
           (image `(image :type svg :data "<svg/>" :map ,map
                          ,@(when ascent (list :ascent ascent))))
           (before (copy-tree image))
           (out (lispm-ui-figure image nil :width 90 :height 70))
           (slices (lispm-ui-figure-test--displays out))
           (centered (cadar slices)))
      (should (equal image before))
      (should (eq (plist-get (cdr centered) :ascent) 'center))
      (should (eq (plist-get (cdr centered) :map) map))
      (dolist (slice slices)
        (should (eq centered (cadr slice)))))))

(ert-deftest lispm-ui-figure-test-short-band-keeps-its-own-baseline ()
  "Move a row taller than the final slice beside the caption, exactly once."
  (let* ((out (lispm-ui-figure lispm-ui-figure-test--image
                               '((32 . "Title") (30 . "Body") (24 . "Last"))
                               :width 90 :height 70 :indent 6 :caption "Key"))
         (lines (split-string out "\n" t)))
    (should (= 4 (length lines)))
    (should (equal (string-trim (nth 2 lines)) ""))
    (should (equal (string-trim (nth 3 lines)) "Key Last"))
    (should (equal (car (get-text-property 1 'display (nth 2 lines)))
                   '(slice 0 62 90 8)))))

(ert-deftest lispm-ui-figure-test-text-continues-with-buttons ()
  "Keep the text margin, faces and button actions beyond the last slice."
  (let* ((clicked nil)
         (link (make-text-button "Open" nil 'action (lambda (_) (setq clicked t))))
         (heading (propertize "Title" 'face 'bold))
         (out (lispm-ui-figure lispm-ui-figure-test--image
                               (list heading (cons 31 link))
                               :width 90 :height 18 :row-height 25 :gap 0))
         (displays (lispm-ui-figure-test--displays out)))
    (should (= 2 (cl-count '(space :align-to (90)) displays :test #'equal)))
    (should (member '(space :width (0) :height (25)) displays))
    (should (member '(space :width (0) :height (31)) displays))
    (should (eq 'bold (get-text-property (string-search "Title" out) 'face out)))
    (with-temp-buffer
      (insert out)
      (button-activate (next-button (point-min))))
    (should clicked)))

(ert-deftest lispm-ui-figure-test-stacked ()
  "Stack all text below all slices and ignore the horizontal gap."
  (let* ((out (lispm-ui-figure lispm-ui-figure-test--image '((32 . "Label"))
                               :width 90 :height 45 :row-height 24
                               :indent 6 :stacked t)))
    (should (equal out "  \n  \n  Label\n"))
    (should (equal (lispm-ui-figure-test--displays out)
                   `((space :width (6) :height (1) :ascent 100)
                     ((slice 0 0 90 24) ,lispm-ui-figure-test--image)
                     (space :width (6) :height (1) :ascent 100)
                     ((slice 0 24 90 21) ,lispm-ui-figure-test--image)
                     (space :width (6))
                     (space :width (0) :height (32)))))))

(ert-deftest lispm-ui-figure-test-fallback ()
  "Keep terminal text and column indentation without pixel spacing."
  (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
    (let* ((line (propertize "Body" 'display '(space :width (16)) 'face 'bold))
           (lines (list '(30 . "Title") line))
           (out (lispm-ui-figure nil lines :indent 2 :alt "Diagram")))
      (should (equal out "  Diagram\n  Title\n  Body\n"))
      (should-not (lispm-ui-figure-test--displays out))
      (should (get-text-property 0 'display line))
      (should (eq 'bold (get-text-property (string-search "Body" out) 'face out)))
      (should (equal "\n" (lispm-ui-figure nil nil)))
      (should (equal "Body\n" (lispm-ui-figure nil (list line))))
      (should (equal-including-properties
               out (lispm-ui-figure lispm-ui-figure-test--image lines
                                   :indent 2 :alt "Diagram"))))))

(ert-deftest lispm-ui-figure-test-terminal-retains-control-labels ()
  "Keep real terminal controls visible and actionable in all text slots."
  (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
    (let* ((clicked nil)
           (menu (lispm-ui-popup-button "View"))
           (button (make-text-button (lispm-ui-push-button "Open") nil
                                     'action (lambda (_) (setq clicked t))))
           (check (lispm-ui-check-box t))
           (gap (propertize " " 'display '(space :width 2)))
           (icon (propertize "*" 'display lispm-ui-figure-test--image))
           (row (concat icon (lispm-ui-text-space 8) gap check))
           (out (lispm-ui-figure lispm-ui-figure-test--image (list row)
                                 :alt menu :caption button)))
      (should (equal-including-properties
               out (concat menu "\n" button "\n* " gap check "\n")))
      (with-temp-buffer
        (insert out)
        (button-activate (next-button (point-min))))
      (should clicked))))

(ert-deftest lispm-ui-figure-test-missing-image-retains-graphical-controls ()
  "Keep graphical widgets in the text even when the main image is absent."
  (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil)))
    (let ((control (propertize " " 'display lispm-ui-figure-test--image)))
      (should (equal-including-properties
               (lispm-ui-figure nil (list control) :caption control)
               (concat control "\n" control "\n"))))))

(ert-deftest lispm-ui-figure-test-caption ()
  "Show the caption once, sharing a row only in the two-column layout."
  (dolist (stacked '(nil t))
    (let* ((out (lispm-ui-figure lispm-ui-figure-test--image '("A" "B" "C")
                                 :width 90 :height 48 :caption "Key" :stacked stacked))
           (rows (split-string out "\n" t)))
      (should (= (length rows) (if stacked 6 3)))
      (should (equal (string-trim (nth 2 rows)) (if stacked "Key" "Key C")))))
  (should (equal "Alt\nKey\nA\n"
                 (lispm-ui-figure nil '("A") :alt "Alt" :caption "Key"))))

(ert-deftest lispm-ui-figure-test-invalid-input ()
  "Reject malformed rows and invalid dimensions before traversing the image."
  (should-error (lispm-ui-figure '(space :width (8)) nil :width 8 :height 8)
                :type 'wrong-type-argument)
  (dolist (args '((:width 0 :height 40) (:width 10 :height -1)
                  (:width 1.5 :height 40) (:height 40)
                  (:width 90 :height 70 :row-height 0)
                  (:width 90 :height 70 :gap -3)
                  (:width 90 :height 70 :indent -1)
                  (:width 90 :height 70 :caption "too\nlong")))
    (should-error (apply #'lispm-ui-figure lispm-ui-figure-test--image nil args)
                  :type 'wrong-type-argument))
  (dolist (lines '(((0 . "")) ((-1 . "bad")) ((22 . 42)) (nil) ("a\nb") ("a" . "b")))
    (should-error (lispm-ui-figure nil lines) :type 'wrong-type-argument)))

(provide 'lispm-ui-figure-test)
;;; lispm-ui-figure-test.el ends here
