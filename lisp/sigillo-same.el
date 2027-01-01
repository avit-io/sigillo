;;; sigillo-same.el --- when two values are the same  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; Two terms are the same when their values are.  Two values are compared part
;; by part.  To look inside a function, or inside the result of a function type,
;; both are given the same new variable, one that nothing else can be.
;;
;; That is also the eta rule: f and (lam (x) (f x)) are the same, because
;; applied to the same new variable they give the same.
;;
;; DEPTH is how many variables are around.  The new variable takes it as its
;; level, so it differs from every other.
;;
;; A name that Emacs computes is first compared as it is written.  (times 1000 n) is
;; (times 1000 n) without a thousand sums.  Only if that does not say that the two are
;; the same are they unfolded, as they were defined.
;;
;; `sigillo-quote' goes the other way from evaluation: from a value back to a
;; term, which is then in normal form.  It is how values are shown.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)

(defun sigillo-same-p (signature depth left right)
  "Whether the values LEFT and RIGHT are the same, DEPTH variables around."
  (pcase (list left right)
    (`((universe ,one) (universe ,other)) (equal one other))
    (`((pi ,x ,left-domain ,left-closure) (pi ,_ ,right-domain ,right-closure))
     (and (sigillo-same-p signature depth left-domain right-domain)
          (let ((new (sigillo-eval-local depth x)))
            (sigillo-same-p signature (1+ depth)
                            (sigillo-eval-closure signature left-closure new)
                            (sigillo-eval-closure signature right-closure new)))))
    ;; Eta: if one is a function, both are asked what they do to a new variable.
    ((or `((fun ,x ,_) ,(pred sigillo-same--applicable-p))
         `(,(pred sigillo-same--applicable-p) (fun ,x ,_)))
     (let ((new (sigillo-eval-local depth x)))
       (sigillo-same-p signature (1+ depth)
                       (sigillo-apply signature left new)
                       (sigillo-apply signature right new))))
    (`((spine ,left-head ,left-arguments) (spine ,right-head ,right-arguments))
     (or (and (sigillo-same--head-p left-head right-head)
              (= (length left-arguments) (length right-arguments))
              (seq-every-p #'identity
                           (seq-mapn (lambda (one other)
                                       (sigillo-same-p signature depth one other))
                                     left-arguments right-arguments)))
         (sigillo-same--unfolded-p signature depth left right)))
    (`((number ,one) (number ,other)) (= one other))
    (`((text ,one) (text ,other)) (string= one other))
    ((or `((number ,number) ,(and value `(spine . ,_)))
         `(,(and value `(spine . ,_)) (number ,number)))
     (pcase value
       ;; A successor of something that is not a number yet.
       ((and `(spine (global ,name) (,argument))
             (guard (eq name (nth 3 (sigillo-signature-numerals signature)))))
        (and (> number 0)
             (sigillo-same-p signature depth `(number ,(1- number)) argument)))
       (_ (sigillo-same--unfolded-p signature depth left right))))
    (_ nil)))

(defun sigillo-same--unfolded-p (signature depth left right)
  "Whether LEFT and RIGHT are the same once unfolded, if one of them can be."
  (and (or (sigillo-same--computed-p signature left) (sigillo-same--computed-p signature right))
       (sigillo-same-p signature depth
                       (sigillo-eval-unfolded signature left)
                       (sigillo-eval-unfolded signature right))))

(defun sigillo-same--computed-p (signature value)
  "Whether at the head of VALUE there is a name that Emacs computes."
  (pcase value
    (`(spine (global ,name) ,_) (eq 'computed (car (sigillo-signature-entry signature name))))
    (_ nil)))

(defun sigillo-same--applicable-p (value)
  "Whether VALUE can be applied: a function, or a spine that may be one."
  (memq (car value) '(fun spine)))

(defun sigillo-same--head-p (left right)
  "Whether the heads LEFT and RIGHT are the same variable or the same name."
  (pcase (list left right)
    (`((local ,one ,_) (local ,other ,_)) (= one other))
    (`((global ,one) (global ,other)) (eq one other))
    (_ nil)))

;;;; From a value back to a term

(defun sigillo-quote (signature names value)
  "The normal form of VALUE, as a term.
NAMES are the names of the variables around, the innermost first."
  (pcase-exhaustive value
    (`(universe ,level) `(U ,level))
    ((or `(number ,literal) `(text ,literal)) literal)
    (`(pi ,x ,domain ,closure)
     (let ((name (sigillo-quote--name signature names x)))
       `(Pi (,name ,(sigillo-quote signature names domain))
            ,(sigillo-quote--under signature names name closure))))
    (`(fun ,x ,closure)
     (let ((name (sigillo-quote--name signature names x)))
       `(lam (,name) ,(sigillo-quote--under signature names name closure))))
    (`(spine ,head ,arguments)
     (sigillo-term-apply
      (pcase-exhaustive head
        (`(local ,level ,_) (nth (- (length names) level 1) names))
        (`(global ,name) name))
      (seq-map (lambda (argument) (sigillo-quote signature names argument)) arguments)))))

(defun sigillo-quote--under (signature names name closure)
  "The normal form of the body of CLOSURE, its variable being called NAME."
  (sigillo-quote signature (cons name names)
                 (sigillo-eval-closure signature closure
                                       (sigillo-eval-local (length names) name))))

(defun sigillo-quote--name (signature names x)
  "X, or X with a number, so that it hides no variable around and no name."
  (if (eq x '_)
      x
    (sigillo-term-fresh x (append names (sigillo-signature-names signature)))))

(provide 'sigillo-same)
;;; sigillo-same.el ends here
