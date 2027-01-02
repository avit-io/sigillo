;;; sigillo-eval.el --- from a term to its value  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; To know what a term means is to know what it evaluates to.  This file is that
;; evaluation.
;;
;; A value is one of seven things:
;;
;;   (universe LEVEL)          a universe
;;   (pi X DOMAIN CLOSURE)     a function type
;;   (fun X CLOSURE)           a function
;;   (spine HEAD ARGUMENTS)    a variable or a name, applied to ARGUMENTS
;;   (number N)                a number: the N-th successor of zero
;;   (text STRING)             a text
;;   (folded NAME ARGUMENTS THUNK)
;;                             a defined name, applied to ARGUMENTS and left as it is
;;                             written; THUNK has what it unfolds into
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
;; Evaluation is lazy.  Among ARGUMENTS, and in ENV, a value may still be to come:
;;
;;   (later THUNK)
;;
;; and it is computed the first time that somebody looks at it, and only then: the branch
;; that is not taken never is.  The thunks are those of Emacs, which keep what they gave.
;; There are two ways to look:
;;
;;   `sigillo-eval-arrived'    the value, if it was to come; a name stays folded
;;   `sigillo-eval-whole'      the value with no defined name at its head: who has to see
;;                             what it is, a function type or a constructor, asks for this
;;
;; A spine with a global head is how every sealed thing looks: (succ n) is the name succ
;; applied to n.  It is canonical when the head is a constructor or a type.  When the
;; head is an eliminator, its compute lines are tried as soon as the last argument
;; arrives: if one fits, the spine goes on to what the line says; if none does, it
;; stays, stuck on a variable.
;;
;; The compute lines that run are the ones written in the seal.  Nothing about any type
;; is built in here, but for the numbers, where a compute line sees in (number N) the
;; constructor that it stands for.  A number may also come as successors of something
;; not looked at yet: `sigillo-eval-number' reads both.
;;
;; A name that Emacs computes is folded too.  It unfolds into what Emacs gives, if its
;; arguments are literals, and else into its define; an operation, that has none, stays.
;;
;; A term that comes here has been checked.  What the lazy reading does, one step at a
;; time and on terms, is in sigillo-trace.el.

;;; Code:

(require 'thunk)
(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-primitive)

;;;; Looking at a value

(defun sigillo-eval-arrived (value)
  "VALUE, computed if it was still to come."
  (pcase value
    (`(later ,thunk) (sigillo-eval-arrived (thunk-force thunk)))
    (_ value)))

(defun sigillo-eval-whole (value)
  "VALUE, computed and unfolded until there is no defined name at its head."
  (pcase value
    ((or `(later ,thunk) `(folded ,_ ,_ ,thunk)) (sigillo-eval-whole (thunk-force thunk)))
    (_ value)))

(defun sigillo-eval-number (signature value)
  "The number that VALUE is, looking at all of it, or nil if it is not one yet."
  (let ((next (nth 3 (sigillo-signature-numerals signature))))
    (named-let down ((value value) (above 0))
      (pcase (sigillo-eval-whole value)
        (`(number ,number) (+ number above))
        ((and `(spine (global ,name) (,below)) (guard (eq name next)))
         (down below (1+ above)))))))

;;;; From a term to its value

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
                    (sigillo-eval-later signature env argument)))))

(defun sigillo-eval-later (signature env term)
  "The value of TERM, as an argument: to come, unless it is there already."
  (pcase term
    ((and (pred symbolp) (let `(,_ . ,bound) (assq term env))) bound)
    ((or (pred symbolp) (pred sigillo-term-literal-p) `(U ,_) `(lam . ,_))
     (sigillo-eval signature env term))
    (_ `(later ,(thunk-delay (sigillo-eval signature env term))))))

(defun sigillo-eval--name (signature env name)
  "The value of NAME: what ENV binds it to, or what it is in SIGNATURE."
  (let ((bound (assq name env)))
    (if bound
        (sigillo-eval-arrived (cdr bound))
      (pcase-exhaustive (sigillo-signature-entry signature name)
        ;; A defined name is transparent: it is its body, for who looks inside.
        ((or `(defined ,_ ,body) `(computed ,_ ,body ,_ ,_))
         `(folded ,name nil ,(thunk-delay (sigillo-eval signature nil body))))
        ((and `(constructor ,_ ,_)
              (guard (eq name (nth 2 (sigillo-signature-numerals signature)))))
         '(number 0))
        ;; Every other name stands for itself.
        ((or `(claimed ,_) `(former ,_) `(constructor ,_ ,_) `(eliminator ,_ ,_ ,_)
             `(operation ,_ ,_ ,_))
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
  (pcase-exhaustive (sigillo-eval-arrived function)
    (`(folded ,name ,arguments ,thunk)
     (sigillo-eval--folded signature name (append arguments (list argument))
                           (thunk-delay (sigillo-apply signature (thunk-force thunk) argument))))
    (`(fun ,_ ,closure) (sigillo-eval-closure signature closure argument))
    (`(spine ,head ,arguments)
     (sigillo-eval--compute signature head (append arguments (list argument))))
    ((or `(universe ,_) `(pi ,_ ,_ ,_))
     (sigillo-refuse "a type is not a function, and it was applied"))))

;;;; The compute lines

(defun sigillo-eval--compute (signature head arguments)
  "HEAD applied to ARGUMENTS: what a compute line says, or the spine itself."
  (let ((spine `(spine ,head ,arguments)))
    (or (pcase head
          (`(global ,name)
           (pcase (sigillo-signature-entry signature name)
             (`(eliminator ,_ ,_ ,rules)
              (sigillo-eval--eliminate signature rules arguments))
             (`(constructor ,_ ,_)
              (sigillo-eval--next signature name arguments))
             (`(operation ,_ ,word ,result)
              (pcase-let ((`(,_ ,kinds ,_ ,function) (assq word sigillo-primitive-operations)))
                (and (= (length kinds) (length arguments))
                     `(folded ,name ,arguments
                              ,(thunk-delay
                                (or (sigillo-eval--primitive signature kinds arguments result
                                                             function)
                                    spine)))))))))
        spine)))

(defun sigillo-eval--eliminate (signature rules arguments)
  "What one of RULES gives for ARGUMENTS, or nil."
  (pcase rules
    ;; Arguments arrive one at a time: the lines are tried when the last is in.
    ((and `((,_ ,patterns ,_) . ,_) (guard (= (length patterns) (length arguments))))
     (seq-some (lambda (rule) (sigillo-eval--rule signature rule arguments)) rules))))

;;;; What Emacs computes

(defun sigillo-eval--next (signature name arguments)
  "The number after the one in ARGUMENTS, if NAME is the successor; or nil."
  (pcase arguments
    ((and `((number ,number))
          (guard (eq name (nth 3 (sigillo-signature-numerals signature)))))
     `(number ,(1+ number)))))

(defun sigillo-eval--folded (signature name arguments thunk)
  "The defined NAME applied to ARGUMENTS, which unfolds into what THUNK has.
If Emacs computes NAME, and ARGUMENTS are all, it is asked first."
  `(folded ,name ,arguments
           ,(pcase (sigillo-signature-entry signature name)
              ((and `(computed ,_ ,_ ,word ,result) (guard (= (length arguments) 2)))
               (thunk-delay
                (or (sigillo-eval--primitive signature '(number number) arguments result
                                             (nth 2 (assq word sigillo-primitive-arithmetic)))
                    (thunk-force thunk))))
              (_ thunk))))

(defun sigillo-eval--primitive (signature kinds arguments result function)
  "What FUNCTION, of Emacs, gives on ARGUMENTS, if each is a literal of KINDS.
RESULT says how it becomes a value.  If one is no literal, nil."
  (let ((literals
         (named-let next ((kinds kinds) (arguments arguments) (done nil))
           (if (null kinds)
               (reverse done)
             (let ((literal (pcase-exhaustive (car kinds)
                              ('number (sigillo-eval-number signature (car arguments)))
                              ('text (pcase (sigillo-eval-whole (car arguments))
                                       (`(text ,text) text))))))
               (and literal
                    (next (cdr kinds) (cdr arguments) (cons literal done))))))))
    (and literals
         (sigillo-eval--result signature result (apply function literals)))))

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
     (pcase (sigillo-eval-whole value)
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
