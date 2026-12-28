;;; lispm-ui-test-suite.el --- Load all LispM UI tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Both make and Windows CI use this loader.  Name each test file
;; lispm-*-test.el so Emacs discovers it in the same order on every host.
;; Helpers such as the gallery and golden data generator stay out of the suite.

;;; Code:

(dolist (file (directory-files (file-name-directory load-file-name)
                               t "\\`lispm-.*-test\\.el\\'"))
  (load file nil nil t))

(provide 'lispm-ui-test-suite)
;;; lispm-ui-test-suite.el ends here
