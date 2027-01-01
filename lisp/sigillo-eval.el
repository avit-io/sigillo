;;; sigillo-eval.el --- from a term to its value  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; To know what a term means is to know what it evaluates to.  This file is that
;; evaluation.
;;
;; A value is one of six things:
;;
;;   (universe LEVEL)          a universe
;;   (pi X DOMAIN CLOSURE)     a function type
;;   (fun X CLOSURE)           a function
;;   (spine HEAD ARGUMENTS)    a variable or a name, applied to ARGUMENTS
;;   (number N)                a number: the N-th successor of zero
;;   (text STRING)             a text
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
;; any type is built in here, but for the numbers: a closed number is always
;; (number N), never a spine of successors, and a compute line sees in it the
;; constructor that it stands for.
;;
;; A name that is computed by Emacs stays as it is written, (plus m n), until both
;; its arguments are numbers.  `sigillo-eval-unfolded' is what its define says of
;; it, and who has to look inside asks for it: a compute line and sameness.
;;
;; A term that comes here has been checked.  Evaluation is not lazy: arguments
;; are evaluated before the function is applied.  The lazy reading, one step at
;; a time, is in sigillo-trace.el.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-primitive)

(defun sigillo-eval-local (level name)
  "The value of the variable NAME, bound by the binder number LEVEL."
  `(spine (local ,level ,name) nil))

(defun sigillo-eval (signature env term)
  "The value of TERM in SIGNATURE, with the variables as ENV says."
  (pcase-exhaustive term
    ((pred symbolp) (sigillo-eval--name signature env term))
    ((pred natnump) `(number ,term))
    ((pred stringp) `(text ,(sigillo-primitive-text term)))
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
        ((and `(constructor ,_ ,_)
              (guard (eq name (nth 2 (sigillo-signature-numerals signature)))))
         '(number 0))
        ;; Every other name stands for itself.
        ((or `(claimed ,_) `(former ,_) `(constructor ,_ ,_) `(eliminator ,_ ,_ ,_)
             `(computed ,_ ,_ ,_ ,_) `(operation ,_ ,_ ,_))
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
            (sigillo-eval--eliminate signature rules arguments))
           (`(constructor ,_ ,_)
            (sigillo-eval--next signature name arguments))
           (`(computed ,_ ,_ ,word ,result)
            (sigillo-eval--primitive signature '(number number) arguments result
                                     (nth 2 (assq word sigillo-primitive-arithmetic))))
           (`(operation ,_ ,word ,result)
            (pcase-let ((`(,_ ,kinds ,_ ,function) (assq word sigillo-primitive-operations)))
              (sigillo-eval--primitive signature kinds arguments result function))))))
      `(spine ,head ,arguments)))

(defun sigillo-eval--eliminate (signature rules arguments)
  "What one of RULES gives for ARGUMENTS, or nil."
  (pcase rules
    ;; Arguments arrive one at a time: the lines are tried when the last is in.
    ((and `((,_ ,patterns ,_) . ,_) (guard (= (length patterns) (length arguments))))
     ;; The target is looked at once, and not once for each line.
     (let* ((place (seq-position patterns 'con (lambda (pattern word) (eq (car pattern) word))))
            (seen (append (seq-take arguments place)
                          (list (sigillo-eval-unfolded signature (nth place arguments)))
                          (seq-drop arguments (1+ place)))))
       (seq-some (lambda (rule) (sigillo-eval--rule signature rule seen)) rules)))))

;;;; The literals

(defun sigillo-eval--next (signature name arguments)
  "The number after the one in ARGUMENTS, if NAME is the successor; or nil."
  (pcase arguments
    ((and `((number ,number))
          (guard (eq name (nth 3 (sigillo-signature-numerals signature)))))
     `(number ,(1+ number)))))

(defun sigillo-eval-unfolded (signature value)
  "VALUE, with a name that Emacs computes, at its head, as it was defined."
  (pcase value
    (`(spine (global ,name) ,arguments)
     (pcase (sigillo-signature-entry signature name)
       (`(computed ,_ ,body ,_ ,_)
        (sigillo-eval-unfolded
         signature
         (seq-reduce (lambda (function argument) (sigillo-apply signature function argument))
                     arguments (sigillo-eval signature nil body))))
       (_ value)))
    (_ value)))

(defun sigillo-eval--primitive (signature kinds arguments result function)
  "What FUNCTION, of Emacs, gives on ARGUMENTS, if each is a literal of KINDS.
RESULT says how it becomes a value.  If one is no literal, nil: nothing is
unfolded to see whether it would be one, because (times 1000000 n) is not."
  (and (= (length kinds) (length arguments))
       (let ((literals (named-let next ((kinds kinds) (arguments arguments) (done nil))
                         (if (null kinds)
                             (reverse done)
                           (pcase (car arguments)
                             (`(,(pred (eq (car kinds))) ,literal)
                              (next (cdr kinds) (cdr arguments) (cons literal done))))))))
         (and literals
              (sigillo-eval--result signature result (apply function literals))))))

(defun sigillo-eval--result (signature result given)
  "GIVEN, what a function of Emacs gave, as the value that RESULT says."
  (pcase-exhaustive result
    ('(number) `(number ,given))
    ('(text) `(text ,(sigillo-primitive-text given)))
    (`(truth ,yes ,no) (sigillo-eval signature nil (if given yes no)))
    (`(pieces ,none ,more)
     (seq-reduce (lambda (rest piece)
                   (sigillo-apply signature
                                  (sigillo-apply signature (sigillo-eval signature nil more)
                                                 `(text ,(sigillo-primitive-text piece)))
                                  rest))
                 (reverse given) (sigillo-eval signature nil none)))))

(defun sigillo-eval--rule (signature rule arguments)
  "The value RULE gives for ARGUMENTS, or nil if it does not fit them."
  (pcase-let ((`(,_ ,patterns ,rhs) rule))
    (pcase (sigillo-eval--match patterns arguments '(fits))
      (`(fits . ,env) (sigillo-eval signature env rhs))
      ('(misses) nil))))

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
       ;; The type of the numbers has two constructors: zero takes nothing, and
       ;; the successor one thing.
       (`(number ,number)
        (pcase patterns
          ('nil (if (= number 0) `(fits . ,env) '(misses)))
          (_ (if (> number 0)
                 (sigillo-eval--match patterns `((number ,(1- number))) `(fits . ,env))
               '(misses)))))
       (_ '(misses))))))

(provide 'sigillo-eval)
;;; sigillo-eval.el ends here
