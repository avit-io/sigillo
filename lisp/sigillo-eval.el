;;; sigillo-eval.el --- from a term to its value  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; To know what a term means is to know what it evaluates to.  This file is that
;; evaluation.
;;
;; A value is one of four things:
;;
;;   (universe LEVEL)          a universe
;;   (pi X DOMAIN CLOSURE)     a function type
;;   (fun X CLOSURE)           a function
;;   (spine HEAD ARGUMENTS)    a variable or a name, applied to ARGUMENTS
;;
;; A CLOSURE is a body that waits for the value of its variable:
;;
;;   (closure ENV X BODY)
;;
;; and ENV is an alist from variables to values.  The HEAD of a spine is
;;
;;   (local LEVEL NAME)        the variable bound by the LEVEL-th binder around
;;   (global NAME)             a name of the signature
;;
;; A spine with a global head is how every sealed thing looks: (succ zero) is
;; the name succ applied to the name zero.  It is canonical when the head is a
;; constructor or a type.  When the head is an eliminator, its compute lines are
;; tried as soon as the last argument arrives: if one fits, the spine goes on to
;; what the line says; if none does, it stays, stuck on a variable.
;;
;; The compute lines that run are the ones written in the seal.  Nothing about
;; any type is built in here.
;;
;; A term that comes here has been checked.  Evaluation is not lazy: arguments
;; are evaluated before the function is applied.  The lazy reading, one step at
;; a time, is in sigillo-trace.el.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)

(defun sigillo-eval-local (level name)
  "The value of the variable NAME, bound by the binder number LEVEL."
  `(spine (local ,level ,name) nil))

(defun sigillo-eval (signature env term)
  "The value of TERM in SIGNATURE, with the variables as ENV says."
  (pcase-exhaustive term
    ((pred symbolp) (sigillo-eval--name signature env term))
    (`(U ,level) `(universe ,(sigillo-eval--level env level)))
    (`(Pi (,x ,domain) ,result)
     `(pi ,x ,(sigillo-eval signature env domain) (closure ,env ,x ,result)))
    (`(lam (,x) ,body) `(fun ,x (closure ,env ,x ,body)))
    (`(the ,_ ,body) (sigillo-eval signature env body))
    (`(,function ,argument)
     (sigillo-apply signature
                    (sigillo-eval signature env function)
                    (sigillo-eval signature env argument)))))

(defun sigillo-eval--name (signature env name)
  "The value of NAME: what ENV binds it to, or what it is in SIGNATURE."
  (let ((bound (assq name env)))
    (if bound
        (cdr bound)
      (pcase-exhaustive (sigillo-signature-entry signature name)
        ;; A defined name is transparent: it is its body.
        (`(defined ,_ ,body) (sigillo-eval signature nil body))
        ;; Every other name stands for itself.
        ((or `(claimed ,_) `(former ,_) `(constructor ,_ ,_) `(eliminator ,_ ,_ ,_))
         `(spine (global ,name) nil))
        ('nil (sigillo-refuse "unknown name" name))))))

(defun sigillo-eval--level (env level)
  "LEVEL as a number, if it is one or ENV says which; else as it stands."
  (let ((bound (and (symbolp level) (assq level env))))
    (if bound (cdr bound) level)))

(defun sigillo-eval-closure (signature closure value)
  "The body of CLOSURE, with VALUE for its variable."
  (pcase-exhaustive closure
    (`(closure ,env ,x ,body) (sigillo-eval signature (cons (cons x value) env) body))))

(defun sigillo-apply (signature function argument)
  "The value of FUNCTION applied to ARGUMENT, both values."
  (pcase-exhaustive function
    (`(fun ,_ ,closure) (sigillo-eval-closure signature closure argument))
    (`(spine ,head ,arguments)
     (sigillo-eval--compute signature head (append arguments (list argument))))
    ((or `(universe ,_) `(pi ,_ ,_ ,_))
     (sigillo-refuse "a type is not a function, and it was applied"))))

;;;; The compute lines

(defun sigillo-eval--compute (signature head arguments)
  "HEAD applied to ARGUMENTS: what a compute line says, or the spine itself."
  (or (pcase head
        (`(global ,name)
         (pcase (sigillo-signature-entry signature name)
           (`(eliminator ,_ ,_ ,rules)
            (seq-some (lambda (rule) (sigillo-eval--rule signature rule arguments))
                      rules)))))
      `(spine ,head ,arguments)))

(defun sigillo-eval--rule (signature rule arguments)
  "The value RULE gives for ARGUMENTS, or nil if it does not fit them."
  (pcase-let ((`(,_ ,patterns ,rhs) rule))
    ;; Arguments arrive one at a time: the line is tried when the last is in.
    (and (= (length patterns) (length arguments))
         (pcase (sigillo-eval--match patterns arguments '(fits))
           (`(fits . ,env) (sigillo-eval signature env rhs))
           ('(misses) nil)))))

(defun sigillo-eval--match (patterns values matched)
  "MATCHED, with what PATTERNS bind in VALUES: (fits . ENV), or (misses)."
  (seq-reduce (lambda (matched pair)
                (pcase-exhaustive matched
                  ('(misses) matched)
                  (`(fits . ,env) (sigillo-eval--match-one (car pair) (cdr pair) env))))
              (seq-mapn #'cons patterns values)
              matched))

(defun sigillo-eval--match-one (pattern value env)
  "ENV with what PATTERN binds in VALUE: (fits . ENV), or (misses)."
  (pcase-exhaustive pattern
    ('(any) `(fits . ,env))
    ;; A variable that comes twice is fixed by the types to be the same both
    ;; times: the first is kept.
    (`(var ,x) `(fits . ,(if (assq x env) env (cons (cons x value) env))))
    (`(con ,constructor ,patterns)
     (pcase value
       (`(spine (global ,(pred (eq constructor))) ,arguments)
        (if (= (length arguments) (length patterns))
            (sigillo-eval--match patterns arguments `(fits . ,env))
          '(misses)))
       (_ '(misses))))))

(provide 'sigillo-eval)
;;; sigillo-eval.el ends here
