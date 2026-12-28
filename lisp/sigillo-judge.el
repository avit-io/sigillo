;;; sigillo-judge.el --- claim, define and same  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The two judgments, as they are made at the top:
;;
;;   (claim x A)       x will be an A
;;   (define x a)      and a is it
;;   (same A a b)      a and b are the same A
;;
;; A claim alone adds nothing that can be used: a name is a thing only once it
;; is defined.  So there are no axioms, and a name cannot be used in its own
;; definition: what recurs, recurs through an eliminator.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)
(require 'sigillo-same)
(require 'sigillo-check)

(defun sigillo-judge-claim (signature name type)
  "SIGNATURE with the promise of a NAME that is a TYPE."
  (unless (sigillo-term-name-p name)
    (sigillo-refuse "not a name" name))
  (when (sigillo-signature-entry signature name)
    (sigillo-refuse "the name is taken" name))
  (sigillo-check-level signature nil (sigillo-term-must type))
  (sigillo-signature-add signature name `(claimed ,type)))

(defun sigillo-judge-define (signature name body)
  "SIGNATURE with NAME defined as BODY, which is what its claim promised."
  (pcase (sigillo-signature-entry signature name)
    (`(claimed ,type)
     (sigillo-check signature nil (sigillo-term-must body)
                    (sigillo-eval signature nil type))
     (sigillo-signature-add signature name `(defined ,type ,body)))
    ('nil (sigillo-refuse "a define comes after its claim" name))
    (_ (sigillo-refuse "the name is taken" name))))

(defun sigillo-judge-same (signature type left right)
  "Whether LEFT and RIGHT are the same TYPE in SIGNATURE.
The answer is (same), or (different LEFT RIGHT) with their normal forms."
  (sigillo-check-level signature nil (sigillo-term-must type))
  (let ((type-value (sigillo-eval signature nil type)))
    (sigillo-check signature nil (sigillo-term-must left) type-value)
    (sigillo-check signature nil (sigillo-term-must right) type-value)
    (let ((left-value (sigillo-eval signature nil left))
          (right-value (sigillo-eval signature nil right)))
      (if (sigillo-same-p signature 0 left-value right-value)
          '(same)
        `(different ,(sigillo-quote signature nil left-value)
                    ,(sigillo-quote signature nil right-value))))))

(provide 'sigillo-judge)
;;; sigillo-judge.el ends here
