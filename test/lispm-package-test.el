;;; lispm-package-test.el --- Tests for standalone app packaging -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Verify `lispm-package' manifest validation, early failure on missing
;; assets/runtimes, relocatable `.app' bundle generation, isolated load-path,
;; bundle-relative resources, plain interactive and `lispm-kit-define-app'
;; entry points, and state persistence across quit and reopen.

;;; Code:

(let* ((dir (file-name-directory (or load-file-name buffer-file-name)))
       (load-path (cons (expand-file-name "package" dir) load-path)))
  (require 'lispm-package-build-test)
  (require 'lispm-package-state-test)
  (require 'lispm-package-runtime-test)
  (require 'lispm-package-relocation-test))

(provide 'lispm-package-test)
;;; lispm-package-test.el ends here
