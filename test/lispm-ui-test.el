;;; lispm-ui-test.el --- Tests of LispM UI  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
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

;; The tests of every part of LispM UI, run with `make test'; `make i18n'
;; runs `lispm-ui-test-report-catalogs'.

;;; Code:

(require 'lispm-ui)

(let* ((dir (file-name-directory (or load-file-name buffer-file-name)))
       (load-path (cons (expand-file-name "ui" dir) load-path)))
  (require 'lispm-ui-core-test)
  (require 'lispm-ui-render-test)
  (require 'lispm-ui-controls-test)
  (require 'lispm-ui-modal-test)
  (require 'lispm-ui-field-menu-test)
  (require 'lispm-ui-form-input-test)
  (require 'lispm-ui-form-display-test)
  (require 'lispm-ui-file-dialog-test)
  (require 'lispm-ui-frp-test)
  (require 'lispm-ui-interaction-test))

(provide 'lispm-ui-test)
;;; lispm-ui-test.el ends here
