;;; sigillo-explain.el --- a term, with the type of each part  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; A rule is a name with a type, so a derivation is the term itself: (succ zero)
;; is the rule succ, applied to the rule zero.  To explain a term is to write
;; beside each part what it is:
;;
;;   (succ zero)    is    (the Nat (succ (the Nat zero)))
;;
;; The answer is a term again.  The head of an application is left bare: its
;; type is the line that gave it its name.
;;
;; This file adds nothing to the kernel.  It asks `sigillo-check-spine' what each
;; argument was checked against, and writes it down.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-eval)
(require 'sigillo-same)
(require 'sigillo-check)

(defun sigillo-explain (signature context term)
  "TERM under CONTEXT, with the type of each of its parts written with the."
  (let ((type (sigillo-explain--show signature context
                                     (sigillo-synth signature context term))))
    (pcase-exhaustive term
      ((or (pred symbolp) (pred sigillo-term-literal-p)) `(the ,type ,term))
      (`(U ,_) `(the ,type ,term))
      (`(Pi (,x ,domain) ,result)
       `(the ,type
             (Pi (,x ,(sigillo-explain signature context domain))
                 ,(sigillo-explain
                   signature
                   (sigillo-context-extend
                    context x
                    (sigillo-eval signature (sigillo-context-env context) domain))
                   result))))
      ;; It says its type already: only its body is left to explain.
      (`(the ,written ,body)
       `(the ,written
             ,(sigillo-explain--against
               signature context body
               (sigillo-eval signature (sigillo-context-env context) written))))
      (`(,_ ,_)
       (pcase-let* ((`(,head . ,arguments) (sigillo-term-spine term))
                    (`(,domains . ,_)
                     (sigillo-check-spine signature context head arguments)))
         `(the ,type
               ,(sigillo-term-apply
                 (if (symbolp head) head (sigillo-explain signature context head))
                 (seq-mapn (lambda (argument domain)
                             (sigillo-explain--against signature context argument domain))
                           arguments domains))))))))

(defun sigillo-explain--against (signature context term type)
  "TERM explained, where it was checked against TYPE, a value."
  (pcase (list term (sigillo-eval-whole type))
    ;; A lam has the type it was checked against, and its body the rest of it.
    (`((lam (,x) ,body) (pi ,_ ,domain ,closure))
     `(the ,(sigillo-explain--show signature context type)
           (lam (,x)
                ,(sigillo-explain--against
                  signature (sigillo-context-extend context x domain) body
                  (sigillo-eval-closure signature closure
                                        (sigillo-context-next context x))))))
    (_ (sigillo-explain signature context term))))

(defun sigillo-explain--show (signature context value)
  "VALUE as a term, under CONTEXT."
  (sigillo-quote signature (sigillo-context-names context) value))

(provide 'sigillo-explain)
;;; sigillo-explain.el ends here
