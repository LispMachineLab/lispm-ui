;;; lispm-ui-render-test.el --- Text, SVG, raster and icon tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; lispm-ui-text

(ert-deftest lispm-ui-test-text ()
  "Text is measured in its faces over a face beneath; fitted to a width,
it ends in an ellipsis in its first face once cut; a space is so wide, or
reaches so far from the left or the right."
  (should (= (lispm-ui-text-width "Hello") 5))
  (should (equal (lispm-ui-text-fit "Hello" 5) "Hello"))
  (let ((fitted (lispm-ui-text-fit (propertize "Hello, world" 'face 'bold) 6)))
    (should (equal fitted "Hello…"))
    (should (eq (get-text-property 5 'face fitted) 'bold)))
  (should (equal (lispm-ui-text-fit "ab cd" 4) "ab…"))
  (should (equal (get-text-property 0 'display (lispm-ui-text-space 7)) '(space :width (7))))
  (should (equal (get-text-property 0 'display (lispm-ui-text-space -2)) '(space :width (0))))
  (should (equal (get-text-property 0 'display (lispm-ui-text-to 40)) '(space :align-to (40))))
  (should (equal (get-text-property 0 'display (lispm-ui-text-to 8 t))
                 '(space :align-to (- right (8))))))

(ert-deftest lispm-ui-test-text-width-cache ()
  "Plain short strings memoize `lispm-ui-text-width' across identical state."
  (lispm-ui-text-width-clear-cache)
  (let ((calls 0)
        (lispm-ui-palette-generation 101))
    (cl-letf (((symbol-function 'string-pixel-width)
               (lambda (s) (setq calls (1+ calls)) (* 10 (length s)))))
      (should (= (lispm-ui-text-width "File" 'lispm-ui-title) 40))
      (should (= (lispm-ui-text-width "File" 'lispm-ui-title) 40))
      (should (= calls 1))
      ;; Propertized input bypasses plain cache and preserves per-span measurement.
      (should (= (lispm-ui-text-width (propertize "File" 'face 'bold) 'lispm-ui-title) 40))
      (should (= calls 2))
      ;; Palette generation change invalidates cleanly.
      (let ((lispm-ui-palette-generation 102))
        (should (= (lispm-ui-text-width "File" 'lispm-ui-title) 40))
        (should (= calls 3))))
    ;; Different `cl-letf' width function does not hit prior mock's cached entry.
    (cl-letf (((symbol-function 'string-pixel-width)
               (lambda (s) (* 20 (length s)))))
      (should (= (lispm-ui-text-width "File" 'lispm-ui-title) 80)))))

(ert-deftest lispm-ui-test-cjk-family ()
  "Chinese and Japanese are drawn in a family for the language spoken,
the first installed; another language takes Simplified Chinese's."
  (cl-letf (((symbol-function 'font-family-list)
             (lambda (&rest _) '("Noto Sans CJK JP" "PingFang SC" "Geneva"))))
    (let ((lispm-ui-language 'ja))
      (should (equal (lispm-ui-text-cjk-family) "Noto Sans CJK JP")))
    (let ((lispm-ui-language 'de))
      (should (equal (lispm-ui-text-cjk-family) "PingFang SC")))
    (let ((lispm-ui-language 'zh-Hant))
      (should-not (lispm-ui-text-cjk-family)))))

;;;; lispm-ui-draw

(ert-deftest lispm-ui-test-image-cache ()
  "An image is drawn once for its key in a palette, again in the next
palette, and apart for each look; eviction keeps recent hot images."
  (let ((lispm-ui--images (make-hash-table :test #'equal))
        (lispm-ui--images-lru (make-hash-table :test #'equal))
        (lispm-ui-palette-generation 1)
        (drawn 0))
    (cl-flet ((draw () (setq drawn (1+ drawn)) "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"2\" height=\"2\"/>"))
      (let ((image (lispm-ui-image '(dot 1) #'draw)))
        (should (eq (car image) 'image))
        (should (eq (lispm-ui-image '(dot 1) #'draw) image)))
      (should (= drawn 1))
      (setq lispm-ui-palette-generation 2)
      (lispm-ui-image '(dot 1) #'draw)
      (should (= drawn 2))
      (let ((lispm-ui-look 'classic)) (lispm-ui-look-image '(dot 1) #'draw))
      (let ((lispm-ui-look 'other)) (lispm-ui-look-image '(dot 1) #'draw))
      (should (= drawn 4))
      ;; Touch a filler key earlier than hot generation-2 entries so LRU evicts cold keys.
      (dotimes (i 520) (puthash (list 'filler i) t lispm-ui--images))
      (lispm-ui-image '(dot 2) #'draw)
      (should (= drawn 5))
      (should (<= (hash-table-count lispm-ui--images) 260))
      ;; Hot entries from the active generation survived partial eviction.
      (lispm-ui-image '(dot 1) #'draw)
      (let ((lispm-ui-look 'other)) (lispm-ui-look-image '(dot 1) #'draw))
      (should (= drawn 5)))))

(ert-deftest lispm-ui-test-sized-image-isolation ()
  "Resize-varying images use their own bounded cache without evicting `lispm-ui--images'."
  (let ((lispm-ui--images (make-hash-table :test #'equal))
        (lispm-ui--images-lru (make-hash-table :test #'equal))
        (lispm-ui--sized-images (make-hash-table :test #'equal))
        (lispm-ui--sized-images-lru (make-hash-table :test #'equal))
        (lispm-ui-sized-image-cache-limit 8)
        (lispm-ui-palette-generation 10)
        (drawn 0))
    (cl-flet ((draw () (setq drawn (1+ drawn)) "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\"/>"))
      (let ((steady (lispm-ui-image 'steady-chrome #'draw)))
        (dotimes (w 20)
          (lispm-ui-sized-image (list 'strip w) #'draw))
        (should (eq (lispm-ui-image 'steady-chrome #'draw) steady))
        (should (<= (hash-table-count lispm-ui--sized-images) 8))
        (lispm-ui-image--evict-stale 11)
        (should (= (hash-table-count lispm-ui--images) 0))
        (should (= (hash-table-count lispm-ui--sized-images) 0))))))

(ert-deftest lispm-ui-test-svg-named-twice ()
  "An SVG an editor wrote, an attribute of its own named as one of SVG's
once the parser drops its namespace, is embedded with each attribute
once, its own first, so that the picture is still a document."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let* ((lispm-ui--svg-doms (make-hash-table :test #'equal))
         (dom (lispm-ui-svg-dom nil (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                            " xmlns:inkscape=\"http://www.inkscape.org/namespaces/inkscape\""
                                            " version=\"1.1\" inkscape:version=\"0.48.4\" width=\"4\">"
                                            "<rect width=\"4\" height=\"4\"/></svg>")))
         (svg (svg-create 8 8)))
    (should (equal (seq-filter (lambda (attribute) (eq (car attribute) 'version)) (dom-attributes dom))
                   '((version . "1.1"))))
    (lispm-ui-svg-embed svg dom 0 0 8 8)
    (with-temp-buffer
      (svg-print svg)
      (should (= (how-many "version=" (point-min) (point-max)) 2))
      (should (libxml-parse-xml-region (point-min) (point-max))))))

(ert-deftest lispm-ui-test-svg-scaled ()
  "An SVG sized in pixels without a viewBox, embedded smaller or larger, is
scaled to fit, not cut; one of its own size, or with a viewBox, or sized
in other units, is embedded as it is."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let ((lispm-ui--svg-doms (make-hash-table :test #'equal)))
    (cl-flet ((embedded (source width height)
                (let ((svg (svg-create 64 64)))
                  (lispm-ui-svg-embed svg (lispm-ui-svg-dom nil source) 0 0 width height)
                  (dom-attr (car (dom-children svg)) 'viewBox))))
      (should (equal (embedded "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"333\" height=\"233px\"/>" 64 64)
                     "0 0 333 233"))
      (should-not (embedded "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\"/>" 16 16))
      (should (equal (embedded "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"40\" viewBox=\"0 0 4 4\"/>" 64 64)
                     "0 0 4 4"))
      (should-not (embedded "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10mm\" height=\"10mm\"/>" 64 64)))))

(ert-deftest lispm-ui-test-svg-content-ink ()
  "Text is drawn in the ink it is given, not in the colour a palette gives
the face it is drawn in, nor in that face put on the text to measure it,
as a selected row's label is: a colour of the text's own holds, and the
face's is taken only without an ink."
  (lispm-ui-test--keeping-faces '(lispm-ui-list)
    (set-face-attribute 'lispm-ui-list nil :foreground "#123456")
    (cl-flet ((fills (content color)
                (let ((svg (svg-create 200 20)))
                  (lispm-ui-svg-content svg content 0 0 20 color 'lispm-ui-list)
                  (lispm-ui-test--text-fills svg))))
      (should (equal (fills "Ada" "#FFFFFF") '(("Ada" . "#FFFFFF"))))
      (should (equal (fills (propertize "Ada" 'face 'lispm-ui-list) "#FFFFFF") '(("Ada" . "#FFFFFF"))))
      (should (equal (fills (concat "Ada " (propertize "red" 'face '(:foreground "#FF0000"))) "#FFFFFF")
                     '(("Ada " . "#FFFFFF") ("red" . "#FF0000"))))
      (should (equal (fills "Ada" nil) '(("Ada" . "#123456")))))))

(ert-deftest lispm-ui-test-svg-content-bold-without-family ()
  "Bold text in faces naming no family, as in a plain Emacs, is weighed in
the default face's family: Emacs logs no invalid face attribute for it,
as it did, once a palette, for a family of nil."
  (let ((lispm-ui--svg-fonts (make-hash-table :test #'equal))
        (messages-buffer-name " *lispm-ui-test-messages*"))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) #'always))
          (lispm-ui-svg-content (svg-create 100 20) (propertize "Save" 'face 'bold)
                                0 0 20 "#000000" 'lispm-ui-list)
          (should-not (eq (gethash (list lispm-ui-palette-generation 'synthetic 'default
                                         (lispm-ui-text-face-metrics 'default))
                                   lispm-ui--svg-fonts 'none)
                          'none))
          (should-not (string-search "Invalid face attribute"
                                     (with-current-buffer (messages-buffer) (buffer-string)))))
      (when (get-buffer messages-buffer-name)
        (kill-buffer messages-buffer-name)))))

;;;; lispm-ui-raster

(defun lispm-ui-test--svg (string)
  "Return the SVG document STRING parsed."
  (with-temp-buffer
    (insert string)
    (libxml-parse-xml-region (point-min) (point-max))))

(ert-deftest lispm-ui-test-raster-rectangles ()
  "An icon of rectangles comes out pixel for pixel at its own size, and at
half its size each pixel the average of the four it stands for; what no
shape covers is clear."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let ((dom (lispm-ui-test--svg
              "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\" viewBox=\"0 0 4 4\">
                 <rect x=\"0\" y=\"0\" width=\"2\" height=\"2\" fill=\"#FF0000\"/>
                 <rect x=\"2\" y=\"0\" width=\"2\" height=\"1\" fill=\"#0000FF\"/>
                 <rect x=\"2\" y=\"1\" width=\"2\" height=\"1\" fill=\"#FFFFFF\"/>
                 <rect x=\"0\" y=\"2\" width=\"4\" height=\"2\" fill=\"#00FF00\" display=\"none\"/>
               </svg>")))
    (let ((pixels (lispm-ui-raster-dom dom 4)))
      (should (equal (aref pixels 0) ["#ff0000" "#ff0000" "#0000ff" "#0000ff"]))
      (should (equal (aref pixels 1) ["#ff0000" "#ff0000" "#ffffff" "#ffffff"]))
      (should (equal (aref pixels 2) [nil nil nil nil])))
    (let ((pixels (lispm-ui-raster-dom dom 2)))
      (should (equal (aref pixels 0) ["#ff0000" "#8080ff"]))
      (should (equal (aref pixels 1) [nil nil])))))

(ert-deftest lispm-ui-test-raster-crisp ()
  "An icon asking for crisp edges keeps its colours at half its size: each
pixel takes the colour covering most of the four it stands for, the
darker of two covering as much, so a pixel-wide outline survives, but
the lighter amid the darker, so what close outlines outline survives."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let ((pixels (lispm-ui-raster-dom
                 (lispm-ui-test--svg
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\" viewBox=\"0 0 4 4\" shape-rendering=\"crispEdges\">
                     <rect x=\"0\" y=\"0\" width=\"2\" height=\"2\" fill=\"#000000\"/>
                     <rect x=\"1\" y=\"1\" width=\"1\" height=\"1\" fill=\"#FFFFFF\"/>
                     <rect x=\"2\" y=\"0\" width=\"2\" height=\"1\" fill=\"#0000FF\"/>
                     <rect x=\"2\" y=\"1\" width=\"2\" height=\"1\" fill=\"#FFFFFF\"/>
                   </svg>")
                 2)))
    (should (equal (aref pixels 0) ["#000000" "#0000ff"]))
    (should (equal (aref pixels 1) [nil nil])))
  (let ((pixels (lispm-ui-raster-dom
                 (lispm-ui-test--svg
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\" viewBox=\"0 0 4 4\" shape-rendering=\"crispEdges\">
                     <rect x=\"0\" y=\"0\" width=\"4\" height=\"4\" fill=\"#000000\"/>
                     <rect x=\"1\" y=\"0\" width=\"1\" height=\"2\" fill=\"#FFFFFF\"/>
                   </svg>")
                 2)))
    (should (equal (aref pixels 0) ["#ffffff" "#000000"]))))

(ert-deftest lispm-ui-test-raster-shapes ()
  "Paths are filled, their arcs followed; a circle is round; an outline
stays a pixel wide however small the icon, and one of no width is none."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let ((pixels (lispm-ui-raster-dom
                 (lispm-ui-test--svg
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 8 8\">
                     <path d=\"M0 0H8L0 8Z\" fill=\"#000000\"/>
                   </svg>")
                 8)))
    ;; The upper left triangle: the corner in, the opposite corner out.
    (should (aref (aref pixels 0) 0))
    (should (aref (aref pixels 0) 6))
    (should-not (aref (aref pixels 7) 7)))
  (let ((pixels (lispm-ui-raster-dom
                 (lispm-ui-test--svg
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 8 8\">
                     <path d=\"M0 4A4 4 0 0 1 8 4A4 4 0 0 1 0 4Z\" style=\"fill:#0000ff\"/>
                   </svg>")
                 8)))
    (should (equal (aref (aref pixels 4) 4) "#0000ff"))
    (should (aref (aref pixels 0) 4))
    (should-not (aref (aref pixels 0) 0)))
  (cl-flet ((outlined (width)
              (lispm-ui-raster-dom
               (lispm-ui-test--svg
                (format "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\">
                           <rect x=\"8\" y=\"8\" width=\"48\" height=\"48\" fill=\"none\"
                                 stroke=\"#000000\" stroke-width=\"%s\"/>
                         </svg>" width))
               8)))
    (should (equal (aref (aref (outlined "1") 1) 4) "#000000"))
    (should-not (aref (aref (outlined "0") 1) 4))))

(ert-deftest lispm-ui-test-text-picture ()
  "Pixels are drawn 2 by 4 a cell, in the block character and two of
their colours that draw them closest: one colour a blank on it, halves
the half blocks; what is clear keeps no colour where the character can
leave it so, and is the background where it cannot.  Darkened, every
colour is at half its brightness."
  (let* ((r "#ff0000") (b "#0000ff")
         (lines (lispm-ui-text-picture
                 (vector (vector r r r r nil nil r b nil nil)
                         (vector r r r r nil nil r b nil nil)
                         (vector r r nil nil b b r b nil nil)
                         (vector r r nil nil b b r b nil nil))
                 nil "#000000")))
    (should (equal (mapcar #'substring-no-properties lines) '(" ▀▄▌ ")))
    (should (equal (get-text-property 0 'face (car lines)) `(:background ,r)))
    (should (equal (get-text-property 1 'face (car lines)) `(:foreground ,r)))
    (should (equal (get-text-property 2 'face (car lines)) `(:foreground ,b)))
    (should (equal (get-text-property 3 'face (car lines)) `(:foreground ,r :background ,b)))
    (should-not (get-text-property 4 'face (car lines))))
  (let ((line (car (lispm-ui-text-picture
                    [["#00ff00" "#00ff00"] ["#00ff00" "#00ff00"] ["#00ff00" "#00ff00"] [nil nil]]
                    nil "#123456"))))
    (should (equal line "▂"))
    (should (equal (get-text-property 0 'face line) '(:foreground "#123456" :background "#00ff00"))))
  (should (equal (get-text-property 0 'face (car (lispm-ui-text-picture
                                                  [["#ff0000" "#ff0000"] ["#ff0000" "#ff0000"]
                                                   ["#ff0000" "#ff0000"] ["#ff0000" "#ff0000"]]
                                                  t)))
                 '(:background "#800000"))))

(ert-deftest lispm-ui-test-raster-png ()
  "Pixels make an opaque PNG: its chunks summed right, the pixels each a
square SCALE wide in the middle, the rest the background, clear pixels
too."
  (should (= (lispm-ui-raster--crc "IEND") #xAE426082))
  (let* ((png (lispm-ui-raster-png [["#ff0000" nil] [nil "#0000ff"]] 2 6 4 "#00ff00"))
         (data-at (string-search "IDAT" png))
         (length (string-to-number (mapconcat (lambda (byte) (format "%02x" byte))
                                              (substring png (- data-at 4) data-at) "")
                                   16))
         (raw (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert (substring png (+ data-at 4) (+ data-at 4 length)))
                ;; An Emacs built without zlib has none of it.
                (and (fboundp 'zlib-available-p) (zlib-available-p)
                     (zlib-decompress-region (point-min) (point-max))
                     (buffer-string)))))
    (should (string-prefix-p "\x89PNG\r\n\x1a\n" png))
    (should-not (multibyte-string-p png))
    (should (equal (substring png 16 24) (unibyte-string 0 0 0 6 0 0 0 4)))
    (should (string-suffix-p (unibyte-string #xAE #x42 #x60 #x82) png))
    (when raw
      ;; Each row: no filter, then 6 pixels; the picture 4 by 4 from x 1.
      (should (= (length raw) (* 4 (1+ (* 3 6)))))
      (cl-flet ((pixel (x y) (let ((at (+ (* y 19) 1 (* 3 x)))) (append (substring raw at (+ at 3)) nil))))
        (should (equal (pixel 0 0) '(0 255 0)))
        (should (equal (pixel 1 0) '(255 0 0)))
        (should (equal (pixel 2 1) '(255 0 0)))
        (should (equal (pixel 3 0) '(0 255 0)))
        (should (equal (pixel 4 3) '(0 0 255)))
        (should (equal (pixel 5 3) '(0 255 0)))))))

(ert-deftest lispm-ui-test-text-compose ()
  "Pieces of text stand where they are put on blank lines as wide as asked,
cut at the right edge."
  (should (equal (lispm-ui-text-compose 8 3 '((0 2 "ab") (2 0 "x") (2 6 "long")))
                 '("  ab    " "        " "x     lo"))))

(ert-deftest lispm-ui-test-raster-icon-color ()
  "Where only a character's room is left, an icon is drawn in the colour it
is drawn in most, greys only where it has no other: the caution sign in
its yellow, the note in its white."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (should (equal (lispm-ui-raster-color (lispm-ui-raster (lispm-ui-icon-file 'caution) 16)) "#ffe863"))
  (should (equal (lispm-ui-raster-color (lispm-ui-raster (lispm-ui-icon-file 'note) 16)) "#ffffff"))
  (should-not (lispm-ui-raster (expand-file-name "no-such-icon.svg" lispm-ui-directory) 16))
  (should-not (lispm-ui-raster-color [[nil nil] [nil nil]])))

;;;; lispm-ui-icons

(ert-deftest lispm-ui-test-icon-file ()
  "An icon is found by its name: an absolute file name is itself; the
functions of `lispm-ui-icon-functions' are asked first, in turn; else it
is LispM UI's own, as the alerts' icons are."
  (let ((lispm-ui-icon-functions nil))
    (dolist (icon '(caution stop note))
      (should (file-readable-p (lispm-ui-icon-file icon)))
      (should (equal (lispm-ui-icon-file icon)
                     (expand-file-name (format "icons/%s.svg" icon) lispm-ui-directory))))
    (should (equal (lispm-ui-icon-file "/apps/ada/icon.png") "/apps/ada/icon.png"))
    (should (string-suffix-p "/emacs.svg" (lispm-ui-icon-file 'emacs)))
    (let ((lispm-ui-icon-functions
           (list (lambda (name) (and (equal name "folder") "/looks/folder.svg"))
                 (lambda (name) (and (member name '("folder" "trash")) "/os/trash.svg")))))
      (should (equal (lispm-ui-icon-file "folder") "/looks/folder.svg"))
      (should (equal (lispm-ui-icon-file "trash") "/os/trash.svg"))
      (should (equal (lispm-ui-icon-file 'caution)
                     (expand-file-name "icons/caution.svg" lispm-ui-directory)))
      (should (equal (lispm-ui-icon-file "/apps/ada/icon.png") "/apps/ada/icon.png")))
    (let ((lispm-ui-icon-functions (list (lambda (name) (and (equal name "document") "/os/document.svg"))))
          (data-directory "/nowhere/"))
      (should (equal (lispm-ui-icon-file 'emacs) "/os/document.svg")))))

(ert-deftest lispm-ui-test-icon-source ()
  "An icon drawn sixteen pixels a side is drawn from its own sixteen-pixel
drawing where it has one beside its thirty-two-pixel one."
  (let* ((directory (make-temp-file "lispm-ui-icons" t))
         (lispm-ui-icon-functions
          (list (lambda (name) (expand-file-name (format "%s.svg" name) directory)))))
    (unwind-protect
        (progn
          (dolist (file '("trash.svg" "trash-32.svg" "globe-32.svg"))
            (with-temp-file (expand-file-name file directory)
              (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\"/>")))
          (should (equal (lispm-ui--icon-source "trash-32" 16) (expand-file-name "trash.svg" directory)))
          (should (equal (lispm-ui--icon-source "trash-32" 32) (expand-file-name "trash-32.svg" directory)))
          (should (equal (lispm-ui--icon-source "globe-32" 16) (expand-file-name "globe-32.svg" directory)))
          (should (equal (lispm-ui--icon-source (expand-file-name "trash-32.svg" directory) 16)
                         (expand-file-name "trash.svg" directory))))
      (delete-directory directory t))))

(ert-deftest lispm-ui-test-icon ()
  "An icon is a string a sixteen-pixel image shows, kept for the next time,
or a blank as wide where images cannot be shown; in the list's face, so
that a button it sits in does not underline it."
  (let ((lispm-ui--icons (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) (image-type-available-p 'svg))))
      (when (display-images-p)
        (let ((icon (lispm-ui-icon 'caution)))
          (should (equal icon " "))
          (should (eq (get-text-property 0 'face icon) 'lispm-ui-list))
          (should (eq (car (get-text-property 0 'display icon)) 'image))
          (should (equal (plist-get (cdr (get-text-property 0 'display icon)) :height) 16))
          (should (eq (get-text-property 0 'display (lispm-ui-icon 'caution))
                      (get-text-property 0 'display icon))))))
    (cl-letf (((symbol-function 'display-images-p) #'ignore))
      (should (equal (get-text-property 0 'display (lispm-ui-icon 'caution)) '(space :width (16)))))))

(ert-deftest lispm-ui-test-icon-fast-path-and-catalog ()
  "Repeated `lispm-ui-icon' hits skip `lispm-ui-icon-file' and file stat checks."
  (should (equal (plist-get (lispm-ui-icons-catalog-entry "search") :tty) "⌕"))
  (let ((lispm-ui-icons-catalog '(("custom-dyn" :tty "D"))))
    (should (equal (plist-get (lispm-ui-icons-catalog-entry 'custom-dyn) :tty) "D")))
  (let ((lispm-ui--icons (make-hash-table :test #'equal))
        (lispm-ui-current-palette (lispm-ui-derive-palette "#ffffff" "#111111" "#666666" "#2563eb"))
        (file-lookups 0))
    (lispm-ui-tokens--sync)
    (cl-letf* (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) nil))
               ((symbol-function 'display-images-p) (lambda (&rest _) t))
               (orig-file (symbol-function 'lispm-ui-icon-file))
               ((symbol-function 'lispm-ui-icon-file)
                (lambda (name) (setq file-lookups (1+ file-lookups)) (funcall orig-file name))))
      (let ((first (lispm-ui-icon 'search :size 16 :tint "#223344"))
            (second (lispm-ui-icon 'search :size 16 :tint "#223344")))
        (should (= file-lookups 1))
        (should (eq (get-text-property 0 'display first)
                    (get-text-property 0 'display second))))
      ;; Re-registering or look changes miss cleanly rather than serving stale icons.
      (let ((lispm-ui-look 'other))
        (lispm-ui-icon 'search :size 16 :tint "#223344")
        (should (= file-lookups 2)))
      (unwind-protect
          (progn
            (lispm-ui-icon-register 'fast-temp
                                    :svg "<svg viewBox=\"0 0 16 16\"><rect width=\"8\" height=\"8\"/></svg>")
            (let ((before (get-text-property 0 'display (lispm-ui-icon 'fast-temp))))
              (lispm-ui-icon-register 'fast-temp
                                      :svg "<svg viewBox=\"0 0 16 16\"><circle cx=\"8\" cy=\"8\" r=\"4\"/></svg>")
              (should-not (eq (get-text-property 0 'display (lispm-ui-icon 'fast-temp)) before))))
        (lispm-ui-icon-unregister 'fast-temp)))))

(ert-deftest lispm-ui-test-tty-text-icons ()
  "On a text terminal an icon is a character a cell wide: the entry of
`lispm-ui-text-icons' starting its name longest, else a dot; in the
colour the icon is drawn in most, where it can be drawn."
  (let ((lispm-ui-current-palette (apply #'lispm-ui-derive-palette lispm-ui-test--classic))
        (lispm-ui--icon-colors (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
      (should (equal (lispm-ui-icon "folder-git-32") "▪"))
      (should (equal (lispm-ui-icon "document-lisp") "λ"))
      (should (equal (lispm-ui-icon "document-code") "▫"))
      (should (equal (lispm-ui-icon 'emacs) "◆"))
      (should (equal (lispm-ui-icon "/some/app/icon.svg") "·"))
      (should (eq (get-text-property 0 'face (lispm-ui-icon "/some/app/icon.svg")) 'lispm-ui-list))
      (when (fboundp 'libxml-parse-xml-region)
        (should (equal (lispm-ui-icon 'stop) "×"))
        (should (equal (get-text-property 0 'face (lispm-ui-icon 'stop))
                       '(:inherit lispm-ui-list :foreground "#ce3131")))))))

(ert-deftest lispm-ui-test-icon-picture ()
  "On a text terminal an icon can be drawn in block characters, eight
cells by four lines for sixteen pixels, darkened when selected; each is
drawn once.  One that is no SVG cannot be drawn."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (let ((lispm-ui--icon-pictures (make-hash-table :test #'equal)))
    (let ((picture (lispm-ui-icon-picture 'caution 16 nil "#DDDDDD")))
      (should (= (length picture) 4))
      (should (seq-every-p (lambda (line) (= (string-width line) 8)) picture))
      (should (eq (lispm-ui-icon-picture 'caution 16 nil "#DDDDDD") picture))
      (should-not (cl-every #'equal-including-properties
                            (lispm-ui-icon-picture 'caution 16 t "#DDDDDD") picture)))
    (should (equal (lispm-ui-text-size 16) '(8 . 4)))
    (should-not (lispm-ui-icon-picture "/apps/ada/icon.png" 16))))

(provide 'lispm-ui-render-test)
;;; lispm-ui-render-test.el ends here
