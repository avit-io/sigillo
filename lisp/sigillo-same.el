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
;; A defined name is first compared as it is written: f of a is f of b, if a is b, and
;; nobody looks inside f.  Only if that does not say that the two are the same are they
;; unfolded.  So what two terms share is not computed, however large it would be.
;;
;; `sigillo-quote' goes the other way from evaluation: from a value back to a
;; term, which is then in normal form.  It is how values are shown.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)

(defun sigillo-same-p (signature depth left right)
  "Whether the values LEFT and RIGHT are the same, DEPTH variables around."
  (let ((left (sigillo-eval-arrived left)) (right (sigillo-eval-arrived right)))
    (or (eq left right)
        (pcase (list left right)
          ((and `((folded ,one ,left-arguments ,_) (folded ,other ,right-arguments ,_))
                (guard (eq one other))
                (guard (sigillo-same--all-p signature depth left-arguments right-arguments)))
           t)
          ((or `((folded . ,_) ,_) `(,_ (folded . ,_)))
           (sigillo-same--whole-p signature depth
                                  (sigillo-eval-whole left) (sigillo-eval-whole right)))
          (_ (sigillo-same--whole-p signature depth left right))))))

(defun sigillo-same--all-p (signature depth left right)
  "Whether LEFT and RIGHT, lists of values, are the same one by one."
  (and (= (length left) (length right))
       (seq-every-p #'identity
                    (seq-mapn (lambda (one other) (sigillo-same-p signature depth one other))
                              left right))))

(defun sigillo-same--whole-p (signature depth left right)
  "Whether LEFT and RIGHT are the same: they have no defined name at the head."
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
     (and (sigillo-same--head-p left-head right-head)
          (sigillo-same--all-p signature depth left-arguments right-arguments)))
    (`((number ,one) (number ,other)) (= one other))
    (`((text ,one) (text ,other)) (string= one other))
    ;; A number, and a successor of something: the numbers before them.
    ((or `((number ,number) (spine (global ,name) (,below)))
         `((spine (global ,name) (,below)) (number ,number)))
     (and (> number 0)
          (eq name (nth 3 (sigillo-signature-numerals signature)))
          (sigillo-same-p signature depth `(number ,(1- number)) below)))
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
NAMES are the names of the variables around, the innermost first.  A defined
name that is stuck on a variable stays as it is written."
  (let ((value (sigillo-eval-arrived value)) (whole (sigillo-eval-whole value)))
    (pcase-exhaustive (if (sigillo-quote--stuck-p signature whole) value whole)
      (`(universe ,level) `(U ,level))
      ((or `(number ,literal) `(text ,literal)) literal)
      (`(pi ,x ,domain ,closure)
       (let ((name (sigillo-quote--name signature names x)))
         `(Pi (,name ,(sigillo-quote signature names domain))
              ,(sigillo-quote--under signature names name closure))))
      (`(fun ,x ,closure)
       (let ((name (sigillo-quote--name signature names x)))
         `(lam (,name) ,(sigillo-quote--under signature names name closure))))
      (`(spine (local ,level ,_) ,arguments)
       (sigillo-quote--applied signature names (nth (- (length names) level 1) names) arguments))
      ((or `(spine (global ,name) ,arguments) `(folded ,name ,arguments ,_))
       (let ((term (sigillo-quote--applied signature names name arguments)))
         (pcase term
           ;; The next of a number is a number.
           ((and `(,(pred (eq (nth 3 (sigillo-signature-numerals signature)))) ,number)
                 (guard (natnump number)))
            (1+ number))
           (_ term)))))))

(defun sigillo-quote--applied (signature names head arguments)
  "HEAD, a term, applied to the normal forms of ARGUMENTS."
  (sigillo-term-apply
   head (seq-map (lambda (argument) (sigillo-quote signature names argument)) arguments)))

(defun sigillo-quote--stuck-p (signature value)
  "Whether VALUE is stuck: a variable, or a way out, applied."
  (pcase value
    (`(spine (local . ,_) ,_) t)
    (`(spine (global ,name) ,_)
     (memq (car (sigillo-signature-entry signature name)) '(eliminator operation)))))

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
