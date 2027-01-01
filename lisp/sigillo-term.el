;;; sigillo-term.el --- the six forms of a term  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; A term is a symbol or a list, and it has one of six forms:
;;
;;   x               a variable, or a name of the signature
;;   (U n)           a universe; n is a number, or in a seal a level variable
;;   (Pi (x A) B)    the type of the functions from A to B, where B may mention x
;;   (lam (x) e)     a function
;;   (the A e)       e, with its type A said aloud
;;   (f a)           f applied to a
;;   42  "a text"    a literal, once the signature says what type it has
;;
;; These are the forms the kernel reads.  The five abbreviations of the surface
;; (sigillo-surface.el) are gone by the time a term comes here.
;;
;; Every function that takes a term apart does it with the same `pcase', in the
;; order above.  The application comes last, because any list of two elements
;; looks like one.
;;
;; What is here knows nothing of types: it is about the shape of terms only.

;;; Code:

(require 'seq)
(require 'subr-x)

;;;; Refusing

;; A judgment that is not evident leaves the kernel with a refusal.  Inside the
;; kernel it is a signal, so that the rules read as on paper, without a test
;; after every premise.  At the edge (sigillo.el) it becomes a value.

(define-error 'sigillo-refusal "Sigillo refuses")

(defun sigillo-refuse (message &rest details)
  "Leave the kernel: the judgment at hand is not evident.
MESSAGE says why, and DETAILS are the names and terms it is about."
  (signal 'sigillo-refusal (cons message details)))

;;;; The shape of a term

(defconst sigillo-term-words '(U Pi lam the)
  "The words that begin a form.  None of them is a name.")

(defun sigillo-term-name-p (object)
  "Whether OBJECT can be the name of something."
  (and (symbolp object) object
       (not (eq object t))
       (not (keywordp object))
       (not (memq object sigillo-term-words))
       (not (memq object '(_ ->)))))

(defun sigillo-term--binder-p (object)
  "Whether OBJECT can be bound: a name, or _ for a variable nobody uses."
  (or (eq object '_) (sigillo-term-name-p object)))

(defun sigillo-term-literal-p (term)
  "Whether TERM is a number or a text, written as it is."
  (or (natnump term) (stringp term)))

(defun sigillo-term-literals-p (term)
  "Whether there is a literal in TERM."
  (pcase-exhaustive term
    ((pred symbolp) nil)
    ((pred sigillo-term-literal-p) t)
    (`(U ,_) nil)
    ((or `(Pi (,_ ,one) ,other) `(the ,one ,other))
     (or (sigillo-term-literals-p one) (sigillo-term-literals-p other)))
    (`(lam (,_) ,body) (sigillo-term-literals-p body))
    (`(,function ,argument)
     (or (sigillo-term-literals-p function) (sigillo-term-literals-p argument)))))

(defun sigillo-term-complaint (term)
  "What is wrong with the shape of TERM, as a string, or nil if it is a term."
  (pcase term
    ((pred sigillo-term-literal-p) nil)
    ((pred symbolp)
     (and (not (sigillo-term-name-p term)) (format "%S is not a name" term)))
    (`(U ,level)
     (and (not (natnump level)) (not (sigillo-term-name-p level))
          (format "the level of a universe is a number, and %S is not" level)))
    (`(Pi (,x ,domain) ,result)
     (or (and (not (sigillo-term--binder-p x)) (format "%S cannot be bound" x))
         (sigillo-term-complaint domain)
         (sigillo-term-complaint result)))
    (`(lam (,x) ,body)
     (or (and (not (sigillo-term--binder-p x)) (format "%S cannot be bound" x))
         (sigillo-term-complaint body)))
    (`(the ,type ,body)
     (or (sigillo-term-complaint type) (sigillo-term-complaint body)))
    (`(,function ,argument)
     (if (memq function sigillo-term-words)
         (format "%S is not written this way: %S" function term)
       (or (sigillo-term-complaint function) (sigillo-term-complaint argument))))
    (_ (format "not a term: %S" term))))

(defun sigillo-term-must (term)
  "TERM, if it has the shape of a term; else refuse."
  (let ((complaint (sigillo-term-complaint term)))
    (if complaint (sigillo-refuse complaint) term)))

;;;; Applications and function types, taken apart and put together

(defun sigillo-term-application-p (term)
  "Whether TERM is an application: a list of two that begins with no word."
  (pcase term
    (`(,function ,_) (not (memq function sigillo-term-words)))
    (_ nil)))

(defun sigillo-term-spine (term)
  "TERM as a head and its arguments: (HEAD . ARGUMENTS).
A term that is not an application is its own head, with no arguments."
  (named-let up ((term term) (arguments nil))
    (if (sigillo-term-application-p term)
        (up (car term) (cons (cadr term) arguments))
      (cons term arguments))))

(defun sigillo-term-apply (head arguments)
  "HEAD applied to ARGUMENTS, one at a time."
  (seq-reduce (lambda (function argument) (list function argument)) arguments head))

(defun sigillo-term-telescope (type)
  "TYPE as its binders and what they end in: (((X A) ...) . RESULT)."
  (named-let down ((type type) (binders nil))
    (pcase type
      (`(Pi ,binder ,result) (down result (cons binder binders)))
      (_ (cons (reverse binders) type)))))

(defun sigillo-term-pi (binders result)
  "The function type from BINDERS, each (X A), to RESULT."
  (seq-reduce (lambda (result binder) `(Pi ,binder ,result)) (reverse binders) result))

;;;; Free names and substitution

(defun sigillo-term-free (term)
  "The symbols free in TERM: its variables and the names it uses."
  (pcase-exhaustive term
    ((pred symbolp) (list term))
    ((pred sigillo-term-literal-p) nil)
    (`(U ,_) nil)
    (`(Pi (,x ,domain) ,result)
     (seq-union (sigillo-term-free domain) (remq x (sigillo-term-free result))))
    (`(lam (,x) ,body) (remq x (sigillo-term-free body)))
    (`(the ,type ,body) (seq-union (sigillo-term-free type) (sigillo-term-free body)))
    (`(,function ,argument)
     (seq-union (sigillo-term-free function) (sigillo-term-free argument)))))

(defun sigillo-term-fresh (name avoid)
  "NAME, or NAME with a number after it, so that it is not among AVOID."
  (named-let try ((number 0))
    (let ((candidate (if (= number 0) name (intern (format "%s%d" name number)))))
      (if (memq candidate avoid) (try (1+ number)) candidate))))

(defun sigillo-term-subst (term bindings)
  "TERM with each variable of BINDINGS, an alist, replaced by its term.
All at once, and without capture: a binder that would catch a variable of
what comes in is renamed first."
  (pcase-exhaustive term
    ((pred symbolp)
     (let ((binding (assq term bindings)))
       (if binding (cdr binding) term)))
    ((pred sigillo-term-literal-p) term)
    (`(U ,_) term)
    (`(Pi (,x ,domain) ,result)
     (let ((under (sigillo-term--subst-under x result bindings)))
       `(Pi (,(car under) ,(sigillo-term-subst domain bindings)) ,(cdr under))))
    (`(lam (,x) ,body)
     (let ((under (sigillo-term--subst-under x body bindings)))
       `(lam (,(car under)) ,(cdr under))))
    (`(the ,type ,body)
     `(the ,(sigillo-term-subst type bindings) ,(sigillo-term-subst body bindings)))
    (`(,function ,argument)
     (list (sigillo-term-subst function bindings) (sigillo-term-subst argument bindings)))))

(defun sigillo-term--subst-under (x body bindings)
  "BODY, bound by X, with BINDINGS replaced: (X-OR-ITS-NEW-NAME . NEW-BODY)."
  (let* ((free (sigillo-term-free body))
         ;; X hides a binding of the same name, and a binding of a variable that
         ;; is not in BODY does nothing.
         (live (seq-filter (lambda (binding)
                             (and (not (eq (car binding) x)) (memq (car binding) free)))
                           bindings))
         (incoming (seq-mapcat (lambda (binding) (sigillo-term-free (cdr binding))) live)))
    (if (memq x incoming)
        (let ((fresh (sigillo-term-fresh x (append incoming free))))
          (cons fresh (sigillo-term-subst body (cons (cons x fresh) live))))
      (cons x (sigillo-term-subst body live)))))

(provide 'sigillo-term)
;;; sigillo-term.el ends here
