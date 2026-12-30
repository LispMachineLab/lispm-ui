;;; lispm-ui-core-test.el --- Packaging, themes, golden output and translations tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run as part of the UI suite in test/lispm-ui-test.el.

;;; Code:

(require 'lispm-ui-test-support)

;;;; Standing alone

(defun lispm-ui-test--source-files ()
  "Return LispM UI's Lisp files."
  (append (directory-files lispm-ui-test--directory t "\\`lispm-.*\\.el\\'")
          (directory-files-recursively (expand-file-name "src" lispm-ui-test--directory)
                                       "\\`lispm-.*\\.el\\'")))

(ert-deftest lispm-ui-test-knows-no-desktop ()
  "LispM UI knows of no desktop: no file of it but its tests names the
desktop's code or its look, as the App Store's tests check of every
package; a desktop dresses LispM UI, never the reverse."
  (dolist (file (directory-files-recursively lispm-ui-test--directory "" nil
                                             (lambda (dir)
                                               ;; .deps holds what CI checks out beside it.
                                               (not (member (file-name-nondirectory dir) '(".git" ".deps" "test"))))))
    (unless (member (file-name-nondirectory file) '("LICENSE"))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((case-fold-search t))
          (should-not (and (re-search-forward (concat "lispm-" "desktop\\|" "plat" "inum") nil t)
                           (format "%s:%d" (file-relative-name file lispm-ui-test--directory)
                                   (line-number-at-pos)))))))))

(ert-deftest lispm-ui-test-requires-only-itself ()
  "LispM UI requires no LispM package but itself: each part requires
Emacs's own libraries and parts of this repository (`lispm-ui',
`lispm-kit', `lispm-finder', `lispm-prebuilt'), and the main file
every `lispm-ui-*' part."
  (dolist (file (lispm-ui-test--source-files))
    (with-temp-buffer
      (insert-file-contents file)
      (emacs-lisp-mode)
      (while (re-search-forward "(require '\\([^ )]+\\)" nil t)
        (let ((feature (match-string 1)))
          (unless (nth 8 (syntax-ppss))
            (should-not (and (string-prefix-p "lispm-" feature)
                             (not (string-prefix-p "lispm-ui" feature))
                             (not (string-prefix-p "lispm-kit" feature))
                             (not (string-prefix-p "lispm-sdk" feature))
                             (not (string-prefix-p "lispm-llm-provider" feature))
                             (not (string-prefix-p "lispm-finder" feature))
                             (not (string-prefix-p "lispm-prebuilt" feature))
                             (not (string-prefix-p "lispm-package" feature))
                             (format "%s requires %s" (file-name-nondirectory file) feature))))))))
  (let ((main (with-temp-buffer
                (insert-file-contents (expand-file-name "lispm-ui.el" lispm-ui-test--directory))
                (buffer-string))))
    (dolist (file (directory-files-recursively (expand-file-name "src" lispm-ui-test--directory)
                                               "\\`lispm-ui-.*\\.el\\'"))
      (let ((feature (file-name-base file)))
        (should (string-search (format "(require '%s)" feature) main))))))

(ert-deftest lispm-ui-test-installed-without-tests ()
  "Installed as a package, LispM UI's tests are not byte-compiled with it:
they load what only a checkout has, as the goldens, and compiling them
would report an error where nothing is wrong."
  (require 'package)
  (let ((ignored (package--parse-elpaignore
                  (package-desc-create :name 'lispm-ui :dir lispm-ui-test--directory))))
    (should (seq-some (lambda (regexp)
                        (string-match-p regexp (expand-file-name "test" lispm-ui-test--directory)))
                      ignored))
    (should-not (seq-some (lambda (regexp)
                            (string-match-p regexp (expand-file-name "lispm-ui.el" lispm-ui-test--directory)))
                          ignored))))

;;;; lispm-ui-base

(ert-deftest lispm-ui-test-base ()
  "A batch Emacs is no text terminal, and lengths stay pixels there; a
text terminal counts a cell for eight pixels."
  (should (file-directory-p (expand-file-name "i18n" lispm-ui-directory)))
  (should-not (lispm-ui-tty-p))
  (should (= (lispm-ui-px 12) 12))
  (cl-letf (((symbol-function 'lispm-ui-tty-p) (lambda (&rest _) t)))
    (should (= (lispm-ui-px 12) 2))
    (should (= (lispm-ui-px 3) 0))))

;;;; What the desktop drew

(require 'lispm-ui-golden (expand-file-name "test/lispm-ui-golden.el" lispm-ui-test--directory))

(ert-deftest lispm-ui-test-draws-as-the-desktop-drew ()
  "LispM UI's palettes, drawings, lines and forms are those LispM Desktop
made before they moved here, see test/lispm-ui-golden.el.  What needs
XML parsed is left out where Emacs cannot parse it, and forms drawn with
Emacs's widgets where Emacs is of another version than wrote them."
  (let* ((golden (lispm-ui-golden-read))
         (emacs (alist-get :emacs golden)))
    (setq golden (assq-delete-all :emacs golden))
    (should (equal (mapcar #'car golden) (mapcar #'car lispm-ui-golden-cases)))
    (lispm-ui-test--with-faces-uncoloured
      (pcase-dolist (`(,name ,form) lispm-ui-golden-cases)
        (unless (or (and (memq name lispm-ui-golden-xml-cases)
                         (not (fboundp 'libxml-parse-xml-region)))
                    (and (memq name lispm-ui-golden-widget-cases)
                         (not (eql emacs emacs-major-version))))
          (should (equal (list name (lispm-ui-golden-eval form))
                         (list name (alist-get name golden)))))))))

;;;; lispm-ui-palette

(ert-deftest lispm-ui-test-palette-update ()
  "The palette is derived from the theme's faces, the colours a function
of `lispm-ui-palette-functions' names put in place, a later function's
winning; each is a generation later, LispM UI's faces take its colours,
and `lispm-ui-palette-changed-hook' runs.  A theme whose colours cannot
be read leaves the palette as it was."
  (lispm-ui-test--with-theme '("#DDDDDD" "#000000" "#777777" "#6363CE")
    (let ((changed 0))
      (add-hook 'lispm-ui-palette-changed-hook (lambda () (setq changed (1+ changed))))
      (should (equal (lispm-ui-palette-update)
                     (lispm-ui-derive-palette "#DDDDDD" "#000000" "#777777" "#6363CE")))
      (should (= lispm-ui-palette-generation 1))
      (should (= changed 1))
      (should (equal (face-attribute 'lispm-ui-field :background) "#DDDDDD"))
      ;; Drawn over a theme's `widget-field', a field takes none of its lines.
      (dolist (line '(:underline :overline :strike-through))
        (should (null (face-attribute 'lispm-ui-field line)))
        (should (null (face-attribute 'lispm-ui-form-area line))))
      (should (equal (plist-get (face-attribute 'lispm-ui-field-focused :box) :color) "#6363CE"))
      (should (equal (face-attribute 'lispm-ui-button :background) (lispm-ui-color :chrome)))
      (should (eq (face-attribute 'lispm-ui-small :inherit) 'lispm-ui-list))
      (should (equal (face-attribute 'lispm-ui-title-inactive :foreground) (lispm-ui-color :muted)))
      (should (eq (face-attribute 'lispm-ui-title-inactive :inherit) 'unspecified))
      (setq lispm-ui-palette-functions (list (lambda () '(:chrome "#CCCCCC" :focus "#FF0000"))
                                             (lambda () '(:focus "#00FF00"))))
      (lispm-ui-palette-update)
      (should (equal (lispm-ui-color :chrome) "#CCCCCC"))
      (should (equal (lispm-ui-color :focus) "#00FF00"))
      (should (equal (lispm-ui-color :outline) "#212121"))
      (should (= lispm-ui-palette-generation 2))
      (let ((palette lispm-ui-current-palette))
        (cl-letf (((symbol-function 'face-background) #'ignore))
          (should-not (lispm-ui-palette-update)))
        (should (eq lispm-ui-current-palette palette))
        (should (= lispm-ui-palette-generation 2))
        (should (= changed 2))))))

(ert-deftest lispm-ui-test-palette-follows-theme ()
  "Following the theme derives the palette at once, and again as a theme
is enabled."
  (lispm-ui-test--with-theme '("#282a36" "#f8f8f2" "#6272a4" "#bd93f9")
    (let ((enable-theme-functions nil))
      (lispm-ui-palette-follow-theme)
      (should (memq #'lispm-ui-palette-update enable-theme-functions))
      (should (equal (lispm-ui-color :content) "#282a36"))
      (run-hook-with-args 'enable-theme-functions 'some-theme)
      (should (= lispm-ui-palette-generation 2)))))

(ert-deftest lispm-ui-test-greys ()
  "In the classic palette every grey is itself; in another, the greys
above the chrome lean toward its light, those below toward its outline."
  (let ((classic '(:chrome "#dddddd" :light "#ffffff" :outline "#000000")))
    (dolist (level '(#x00 #x44 #x88 #xCC #xDD #xEE #xFF))
      (should (equal (lispm-ui-grey classic level) (format "#%02x%02x%02x" level level level)))))
  (let ((other '(:chrome "#404040" :light "#808080" :outline "#000000")))
    (should (equal (lispm-ui-grey other #xDD) "#404040"))
    (should (equal (lispm-ui-grey other #xFF) "#808080"))
    (should (equal (lispm-ui-grey other #x00) "#000000"))))

(ert-deftest lispm-ui-test-palette-on-black ()
  "A theme on black has a chrome its controls' dark edges and outlines
stand out from, lifted toward its text; its content stays black, and a
theme light enough keeps the chrome its content gives."
  (let ((palette (lispm-ui-derive-palette "#000000" "#ffffff" "#989898" "#2fafff")))
    (should (equal (plist-get palette :content) "#000000"))
    (should (> (lispm-ui-luminance (plist-get palette :chrome))
               (+ (lispm-ui-luminance (plist-get palette :outline)) 0.05)))
    (should (> (lispm-ui-luminance (lispm-ui-grey palette #xEE))
               (+ (lispm-ui-luminance (lispm-ui-grey palette #x00)) 0.1))))
  (should (equal (plist-get (lispm-ui-derive-palette "#282a36" "#f8f8f2" "#6272a4" "#bd93f9") :chrome)
                 (lispm-ui-blend "#282a36" "#000000" 0.25)))
  ;; Colours a text terminal cannot resolve are left to it.
  (should (equal (lispm-ui--palette-ground "unspecified-bg" "#ffffff") "unspecified-bg")))

;;;; lispm-ui-look

(cl-defgeneric lispm-ui-test--drawn-by ()
  "Which method draws, for the look dispatch test."
  'classic)

(cl-defmethod lispm-ui-test--drawn-by (&context (lispm-ui-look (lispm-ui-look-family test-pc)))
  (list 'family (cl-call-next-method)))

(cl-defmethod lispm-ui-test--drawn-by (&context (lispm-ui-look (eql test-win)))
  (list 'own (cl-call-next-method)))

(ert-deftest lispm-ui-test-looks ()
  "A look is defined once, again replacing its properties; its title is
its own or its name; its family and metrics are read from it.  A look's
own method comes before its family's, which comes before the classic
default."
  (let ((lispm-ui-looks nil))
    (should (eq (lispm-ui-look-define 'test-win :title "Windows" :family 'test-pc
                                      :metrics '(:border 4))
                'test-win))
    (lispm-ui-look-define 'test-os2 :family 'test-pc :system-families '("Helv"))
    (lispm-ui-look-define 'test-win :title "Windows 3.2" :family 'test-pc :metrics '(:border 4))
    (should (equal (mapcar #'car lispm-ui-looks) '(test-win test-os2)))
    (should (equal (lispm-ui-look-title 'test-win) "Windows 3.2"))
    (should (equal (lispm-ui-look-title 'test-os2) "Test-Os2"))
    (should (eq (lispm-ui-look-family 'test-os2) 'test-pc))
    (should (= (lispm-ui-look-metric :border 'test-win) 4))
    (let ((lispm-ui-look 'test-os2))
      (should (equal (lispm-ui-look-families :system-families '("Default")) '("Helv")))
      (should (equal (lispm-ui-look-families :list-families '("Default")) '("Default")))
      (should (equal (lispm-ui-test--drawn-by) '(family classic))))
    (let ((lispm-ui-look 'test-win))
      (should (equal (lispm-ui-test--drawn-by) '(own (family classic)))))
    (let ((lispm-ui-look 'classic))
      (should (eq (lispm-ui-test--drawn-by) 'classic)))))

;;;; lispm-ui-i18n

(defun lispm-ui-test--messages ()
  "Return the messages LispM UI's code gives to translate; see
`lispm-kit-i18n-messages'."
  (let* ((finder-dir (expand-file-name "../builtin/finder" lispm-ui-test--directory))
         (finder-files (when (file-directory-p finder-dir)
                         (directory-files-recursively
                          finder-dir "lispm-finder.*\\.el\\'" nil
                          (lambda (dir) (not (equal (file-name-nondirectory dir) "test"))))))
         (files (append (lispm-ui-test--source-files) finder-files)))
    (lispm-kit-i18n-messages files
                             :tr '(lispm-ui-tr lispm-finder-tr)
                             :tr-n '(lispm-ui-tr-n lispm-finder-tr-n)
                             :tr-in '(lispm-ui-tr-in lispm-finder-tr-in)
                             :tr-noop '(lispm-ui-tr-noop lispm-finder-tr-noop)
                             :format-time '(lispm-ui-format-time lispm-finder-format-time))))

(ert-deftest lispm-ui-test-i18n-translates-every-message ()
  "Every language but English translates every message the code gives,
a plural in as many forms as the language has; no catalog holds a
message the code no longer gives, and each says its language's name."
  (let* ((finder-dir (expand-file-name "../builtin/finder" lispm-ui-test--directory))
         (checks (if (file-directory-p finder-dir)
                     '(nameless stale missing)
                   '(nameless missing)))
         (messages (lispm-ui-test--messages)))
    (should (> (hash-table-count messages) 10))
    (should-not (lispm-kit-i18n-problems 'lispm-ui messages checks))))

(ert-deftest lispm-ui-test-i18n-keeps-arguments ()
  "A translation takes the arguments its message takes, in any order; a
time format, its own."
  (should-not (lispm-kit-i18n-problems 'lispm-ui (lispm-ui-test--messages) '(arguments))))

(ert-deftest lispm-ui-test-i18n-english-spelling ()
  "The code's English spells as Britain does: American English changes
every message spelled so, and British English every one spelled the
American way; neither keeps the other's spelling."
  (should-not (lispm-kit-i18n-problems 'lispm-ui (lispm-ui-test--messages)
                                       '(spelled-as-written spelling))))

(ert-deftest lispm-ui-test-i18n-translates ()
  "LispM UI's words show in the language it speaks, from its own
catalogs, which LispM Kit reads as the domain `lispm-ui'; a message
missing from them shows as written."
  (let ((lispm-ui-language 'fr))
    (should (eq (lispm-ui-current-language) 'fr))
    (should (equal (lispm-ui-tr "Cancel") "Annuler"))
    (should (equal (lispm-ui-tr "%s: fill this in" "Nom") "Nom : à remplir"))
    (should (equal (lispm-ui-tr (lispm-ui-tr-noop "Cancel")) "Annuler"))
    (should (equal (lispm-ui-tr "Not in the catalog") "Not in the catalog"))
    (should (equal (lispm-ui-tr-n "%d item" "%d items" 2) "2 éléments"))
    (should (equal (lispm-ui-tr-n "%d thing" "%d things" 2) "2 things"))
    (should (equal (lispm-ui-language-name 'fr) "Français")))
  (should (equal (lispm-ui-i18n-catalog-file 'de) (expand-file-name "i18n/de.eld" lispm-ui-directory))))

(ert-deftest lispm-ui-test-i18n-catalogs ()
  "Each language's catalog names it in itself."
  (should (equal (mapcar #'lispm-ui-language-name '(de fr ja zh-Hans zh-Hant))
                 '("Deutsch" "Fran\u00e7ais" "\u65e5\u672c\u8a9e" "\u7b80\u4f53\u4e2d\u6587"
                   "\u7e41\u9ad4\u4e2d\u6587"))))

(ert-deftest lispm-ui-test-i18n-language ()
  "The language spoken is `lispm-ui-language', else that of the program
showing LispM UI, a language it speaks, else the computer's."
  (cl-letf (((symbol-function 'lispm-kit-system-language) (lambda () 'zh-Hant)))
    (let ((lispm-ui-language nil)
          (lispm-ui-language-functions nil))
      (should (eq (lispm-ui-current-language) 'zh-Hant))
      (let ((lispm-ui-language-functions (list #'ignore (lambda () 'de))))
        (should (eq (lispm-ui-current-language) 'de))
        (let ((lispm-ui-language 'fr))
          (should (eq (lispm-ui-current-language) 'fr))))
      ;; A program's language LispM UI does not speak is not followed.
      (let ((lispm-ui-language-functions (list (lambda () 'en))))
        (should (eq (lispm-ui-current-language) 'zh-Hant))))))

(ert-deftest lispm-ui-test-i18n-language-changed ()
  "Setting `lispm-ui-language' runs `lispm-ui-language-changed-hook' once
the command ends, when the language spoken changes; so does a program
saying its language changed, unless `lispm-ui-language' chooses one."
  (let ((lispm-ui-language 'en-US)
        (lispm-ui-language-changed-hook nil)
        (drawn 0))
    (cl-letf (((symbol-function 'lispm-kit-system-language) (lambda () 'ja)))
      (add-hook 'lispm-ui-language-changed-hook (lambda () (setq drawn (1+ drawn))))
      (unwind-protect
          (progn
            (setq lispm-ui-language 'de)
            (should (lispm-ui-test--wait (lambda () (= drawn 1)) 1))
            (setq lispm-ui-language 'de)
            (accept-process-output nil 0.05)
            (should (= drawn 1))
            (lispm-ui-language-changed)
            (should (= drawn 1))
            (setq lispm-ui-language nil)
            (should (lispm-ui-test--wait (lambda () (= drawn 2)) 1))
            (lispm-ui-language-changed)
            (should (= drawn 3)))
        (setq lispm-ui-language 'en-US)))))

(defun lispm-ui-test-report-catalogs ()
  "Print, for each language, the messages its catalog lacks and those it
holds no longer.  Run with `make i18n'."
  (lispm-kit-i18n-report 'lispm-ui (lispm-ui-test--messages)))

(ert-deftest lispm-ui-test-src-layout-autoloads-and-kit-isolation ()
  "Root `lispm-ui.el' preserves `package-vc' autoloads, quickstart, and Kit isolation."
  (let* ((emacs-exe (expand-file-name invocation-name invocation-directory))
         (src-dir (expand-file-name "src" lispm-ui-test--directory))
         (kit-dir (expand-file-name "kit" src-dir))
         (tmp (make-temp-file "lispm-ui-autoloads-" t)))
    (unwind-protect
        (progn
          ;; 0. `src/' has no loose top-level `.el' files so Emacs 31 `package-vc'
          ;;    selects the repository root (`lispm-ui.el').
          (should-not (directory-files src-dir nil "\\.el\\'"))
          ;; 1. Legacy `-L .' consumer loading `lispm-ui' resolves all `src/*' layers.
          (with-temp-buffer
            (let ((code (call-process
                         emacs-exe nil t nil
                         "-Q" "--batch" "-L" lispm-ui-test--directory "-l" "lispm-ui"
                         "--eval" "(princ (list (featurep (quote lispm-ui)) (featurep (quote lispm-ui-form)) lispm-ui-directory))")))
              (should (eql code 0))
              (should (string-match-p "(t t " (buffer-string)))))
          ;; 2. Kit-only consumer loading `src/kit/lispm-kit.el' can expand `lispm-kit-define-app'.
          (with-temp-buffer
            (let ((code (call-process
                         emacs-exe nil t nil
                         "-Q" "--batch" "-L" kit-dir "-l" "lispm-kit"
                         "--eval"
                         "(progn (lispm-kit-define-app lispm-kit-smoke :title \"Smoke\" :routes (list (list (quote home) :label \"Home\" :render (lambda (&rest _) \"ok\")))) (princ \"KIT_OK\"))")))
              (should (eql code 0))
              (should (string-match-p "KIT_OK" (buffer-string)))))
          ;; 3. `loaddefs-generate' at repo root (including `package-quickstart'
          ;;    where `load-file-name' is bound while loading from another directory)
          ;;    exposes all nested public autoloads and verifies each resolves cleanly.
          (let* ((pkg-root (expand-file-name "pkg" tmp))
                 (pkg-autoloads (expand-file-name "lispm-ui-autoloads.el" pkg-root))
                 (qs-file (expand-file-name "package-quickstart.el" tmp)))
            (make-directory pkg-root t)
            (copy-file (expand-file-name "lispm-ui.el" lispm-ui-test--directory)
                       (expand-file-name "lispm-ui.el" pkg-root) t)
            (copy-directory src-dir (expand-file-name "src" pkg-root) t t nil)
            (require 'loaddefs-gen)
            (loaddefs-generate pkg-root pkg-autoloads)
            (with-temp-file qs-file
              (insert ";;; package-quickstart.el -*- lexical-binding: t; -*-\n")
              (insert (format "(let ((load-file-name %S))\n" pkg-autoloads))
              (insert-file-contents pkg-autoloads)
              (goto-char (point-max))
              (insert "\n)\n"))
            (with-temp-buffer
              (let ((code (call-process
                           emacs-exe nil t nil
                           "-Q" "--batch" "-L" pkg-root "-l" qs-file
                           "--eval"
                           "(progn (require (quote cl-lib)) (let ((syms (quote (lispm-ui-form-define-type lispm-ui-form-set-candidates lispm-ui-resource lispm-kit-app-register lispm-kit-define-app lispm-kit-app-launch lispm-package-build-macos lispm-package-batch-build lispm-llm-provider-configure lispm-ui-insert-input lispm-ui-insert-combobox lispm-ui-insert-tags)))) (unless (cl-every (lambda (s) (eq (car-safe (symbol-function s)) (quote autoload))) syms) (error \"Missing generated autoloads\")) (autoload-do-load (symbol-function (quote lispm-ui-form-define-type))) (autoload-do-load (symbol-function (quote lispm-package-build-macos))) (require (quote lispm-prebuilt)) (require (quote lispm-ui)) (require (quote lispm-sdk)) (when (cl-every (lambda (s) (and (fboundp s) (not (eq (car-safe (symbol-function s)) (quote autoload))))) syms) (princ \"AUTOLOADS_OK\"))))")))
                (should (eql code 0))
                (should (string-match-p "AUTOLOADS_OK" (buffer-string)))))))
      (delete-directory tmp t))))

(provide 'lispm-ui-core-test)
;;; lispm-ui-core-test.el ends here
