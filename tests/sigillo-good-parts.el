;;; sigillo-good-parts.el --- Sigillo keeps to the good parts  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; emacs --batch -Q -l SINOPIA/tools/good-parts.el -l tests/sigillo-good-parts.el
;; (make good-parts, from the repository)
;;
;; The rules are Sinopia's, and so is the check: this file only says which files
;; it reads.  It prints what does not keep to them, and leaves Emacs with 1 if
;; anything does not.

;;; Code:

(let ((found (seq-mapcat #'sinopia-good-parts-check-file
                         (append (directory-files "lisp" t "\\.el\\'")
                                 (directory-files "tests" t "\\.el\\'")))))
  (seq-do (lambda (violation) (princ (concat violation "\n"))) found)
  (kill-emacs (if found 1 0)))

;;; sigillo-good-parts.el ends here
