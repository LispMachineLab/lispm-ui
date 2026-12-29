;;; lispm-kit.el --- What LispM's applications are made with  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: lisp, extensions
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

;; LispM Kit is what the applications of LispM's App Store are made
;; with, in any Emacs 30.1 or later:
;;
;;   lispm-kit-commands.el  an application's commands, each declared
;;                          once: its keys, its menus, its main commands
;;   lispm-kit-i18n.el      a program's words, in the language spoken,
;;                          from catalogs of its own
;;   lispm-kit-app.el       declarative App Kit 2.0 shell, store, routing,
;;                          persistence, and lifecycle (`lispm-kit-define-app')
;;
;; Canonical source: bundled in `lispm-ui' (the standalone `lispm-kit'
;; repository is archived).
;;
;; It is an application's to require, and knows of no interface:
;; Emacs's own shows what an application declares as it shows any
;; mode's, and another interface reads it from the mode's symbol.
;; lispm-kit-i18n-check.el, which checks a program's catalogs against
;; its code, is for its tests, and loads only when they require it.

;;; Code:

(let* ((file (or load-file-name buffer-file-name))
       (layer-dir (and file (file-name-directory file)))
       (src-dir (and layer-dir (file-name-directory (directory-file-name layer-dir))))
       (root-dir (and src-dir (file-name-directory (directory-file-name src-dir)))))
  (when (and root-dir (file-exists-p (expand-file-name "lispm-ui.el" root-dir)))
    (add-to-list 'load-path root-dir))
  (when (and src-dir (file-directory-p src-dir))
    (dolist (entry (directory-files src-dir t "\\`[^.]"))
      (when (file-directory-p entry)
        (add-to-list 'load-path entry)))))

(eval-when-compile
  (let* ((file (or (bound-and-true-p byte-compile-current-file)
                   load-file-name buffer-file-name))
         (layer-dir (and file (file-name-directory file)))
         (src-dir (and layer-dir (file-name-directory (directory-file-name layer-dir))))
         (root-dir (and src-dir (file-name-directory (directory-file-name src-dir)))))
    (when (and root-dir (file-exists-p (expand-file-name "lispm-ui.el" root-dir)))
      (add-to-list 'load-path root-dir))
    (when (and src-dir (file-directory-p src-dir))
      (dolist (entry (directory-files src-dir t "\\`[^.]"))
        (when (file-directory-p entry)
          (add-to-list 'load-path entry))))))

(require 'lispm-kit-commands)
(require 'lispm-kit-i18n)

(autoload 'lispm-kit-define-app "lispm-kit-app" nil nil 'macro)
(autoload 'lispm-kit-app-launch "lispm-kit-app")

(provide 'lispm-kit)
;;; lispm-kit.el ends here
