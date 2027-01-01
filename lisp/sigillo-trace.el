;;; sigillo-trace.el --- to a canonical form, one step at a time  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The meaning of «a is an A» is that a evaluates to a canonical element of A.
;; This file does that evaluation in the open: on terms, one step at a time,
;; saying which rule each step is.
;;
;;   beta                 ((lam (x) e) a) becomes e, with a for x
;;   (unfold NAME)        a defined name becomes its body
;;   (compute E C)        the eliminator E meets the constructor C, and goes on
;;                        to what its compute line says
;;   the                  (the A e) becomes e
;;   (emacs NAME)         a name that Emacs computes, with all its literals
;;
;; It is lazy: only the head moves.  An argument is touched when an eliminator
;; has to see which constructor its target is, and no sooner.  It stops when the
;; head is a constructor, a type or a lam with nothing to take: a canonical
;; form, whose parts may still be unevaluated.  It also stops when the head is
;; stuck on a variable.
;;
;; The kernel does not use this file: it evaluates values, and not terms, in
;; sigillo-eval.el.  That the two agree is a test.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)
(require 'sigillo-same)

(defun sigillo-trace (signature term limit)
  "The steps of TERM toward a canonical form in SIGNATURE, LIMIT at most.
Each is (RULE TERM): the rule, and the term it gives."
  (named-let next ((term term) (steps nil) (left limit))
    (let ((step (and (> left 0) (sigillo-trace-step signature term))))
      (if step
          (next (cdr step) (cons (list (car step) (cdr step)) steps) (1- left))
        (reverse steps)))))

(defun sigillo-trace-step (signature term)
  "One step of TERM in SIGNATURE: (RULE . TERM), or nil if there is none."
  (pcase-let ((`(,head . ,arguments) (sigillo-term-spine term)))
    (pcase head
      (`(lam (,x) ,body)
       (and arguments
            (cons 'beta
                  (sigillo-term-apply
                   (sigillo-term-subst body (list (cons x (car arguments))))
                   (cdr arguments)))))
      (`(the ,_ ,body) (cons 'the (sigillo-term-apply body arguments)))
      ((pred symbolp)
       (pcase (sigillo-signature-entry signature head)
         ((and (or `(computed . ,_) `(operation . ,_))
               (let given (sigillo-trace--by-emacs signature term))
               (guard given))
          (cons `(emacs ,head) given))
         ((or `(defined ,_ ,body) `(computed ,_ ,body ,_ ,_))
          (cons `(unfold ,head) (sigillo-term-apply body arguments)))
         (`(eliminator ,_ ,_ ,rules)
          (sigillo-trace--eliminate signature head rules arguments))
         (_ nil)))
      (_ nil))))

(defun sigillo-trace--by-emacs (signature term)
  "What Emacs gives for TERM, closed, if it computes it: a term, or nil."
  (and (not (seq-some (lambda (name) (null (sigillo-signature-entry signature name)))
                      (sigillo-term-free term)))
       (let ((given (sigillo-quote signature nil (sigillo-eval signature nil term))))
         (and (not (eq (car (sigillo-term-spine given)) (car (sigillo-term-spine term))))
              given))))

(defun sigillo-trace--opened (signature term)
  "TERM, but for a number, which is the constructor that it stands for."
  (pcase term
    ((pred natnump)
     (pcase-let ((`(numerals ,_ ,zero ,succ) (sigillo-signature-numerals signature)))
       (if (= term 0) zero (list succ (1- term)))))
    (_ term)))

(defun sigillo-trace--eliminate (signature eliminator rules arguments)
  "One step of ELIMINATOR, with RULES, applied to ARGUMENTS; or nil."
  (pcase rules
    ('nil nil)
    (`((,_ ,patterns ,_) . ,_)
     (let ((place (seq-position patterns 'con (lambda (pattern word)
                                                (eq (car pattern) word)))))
       (and (>= (length arguments) (length patterns))
            (let* ((target (sigillo-trace--opened signature (nth place arguments)))
                   (arguments (append (seq-take arguments place) (list target)
                                      (seq-drop arguments (1+ place))))
                   (rule (seq-find (lambda (rule)
                                     (eq (car rule) (car (sigillo-term-spine target))))
                                   rules)))
              (if rule
                  ;; The target is a constructor: its line fires.
                  (pcase-let* ((`(,constructor ,patterns ,rhs) rule)
                               (bindings (sigillo-trace--match
                                          patterns (seq-take arguments (length patterns)))))
                    (cons `(compute ,eliminator ,constructor)
                          (sigillo-term-apply (sigillo-term-subst rhs bindings)
                                              (seq-drop arguments (length patterns)))))
                ;; It is not yet: the target takes a step, if it has one.
                (pcase (sigillo-trace-step signature target)
                  (`(,step . ,moved)
                   (cons step
                         (sigillo-term-apply
                          eliminator
                          (append (seq-take arguments place)
                                  (list moved)
                                  (seq-drop arguments (1+ place))))))
                  ('nil nil)))))))))

(defun sigillo-trace--match (patterns terms)
  "What PATTERNS bind in TERMS, as an alist from variables to terms."
  (seq-reduce (lambda (bindings pair)
                (pcase-exhaustive (car pair)
                  ('(any) bindings)
                  (`(var ,x) (if (assq x bindings)
                                 bindings
                               (cons (cons x (cdr pair)) bindings)))
                  (`(con ,_ ,patterns)
                   (append (sigillo-trace--match
                            patterns (cdr (sigillo-term-spine (cdr pair))))
                           bindings))))
              (seq-mapn #'cons patterns terms)
              nil))

(provide 'sigillo-trace)
;;; sigillo-trace.el ends here
