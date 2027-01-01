;;; sigillo-signature.el --- what has been said so far  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The signature holds every name that has been given, with its type and with
;; what kind of name it is.  It is a value: a command takes a signature and
;; gives another, and nothing is changed in place.
;;
;; A name is one of seven things:
;;
;;   (claimed TYPE)                  promised by a claim, and not yet defined
;;   (defined TYPE BODY)             defined: it unfolds into BODY
;;   (former TYPE)                   a sealed type
;;   (constructor TYPE FORMER)       a way into the type FORMER
;;   (eliminator TYPE LEVEL RULES)   the way out of a type
;;   (computed TYPE BODY WORD RESULT)
;;                                   defined, and on numbers Emacs does as BODY does
;;   (operation TYPE WORD RESULT)    computed by Emacs, with no body
;;
;; RESULT says how what Emacs gives becomes a term: (number), (text),
;; (truth YES NO), or (pieces NONE MORE).
;;
;; Two entries are under a keyword, which is not a name: what type a literal has.
;;
;;   :numerals  (numerals NAT ZERO SUCC)     :texts  (texts TEXT)
;;
;; TYPE and BODY are terms.  LEVEL is the level variable of the eliminator's
;; motive.  RULES are its compute lines, ready to run, one for each constructor:
;;
;;   (CONSTRUCTOR PATTERNS RHS)
;;
;; PATTERNS has a pattern for each argument of the eliminator:
;;
;;   (var X)             anything; it is called X in RHS
;;   (any)               anything, and it is not looked at
;;   (con C PATTERNS)    the constructor C, applied to as many arguments
;;
;; The signature is a list of (NAME . ENTRY), the newest first.  Defining a name
;; that was claimed adds an entry in front of the claim, which hides it.

;;; Code:

(require 'seq)

(defun sigillo-signature-empty ()
  "The signature in which nothing has been said."
  nil)

(defun sigillo-signature-add (signature name entry)
  "SIGNATURE, and NAME as ENTRY says."
  (cons (cons name entry) signature))

(defun sigillo-signature-entry (signature name)
  "What NAME is in SIGNATURE, or nil if it is not there."
  (cdr (assq name signature)))

(defun sigillo-signature-numerals (signature)
  "What the numbers are in SIGNATURE, (numerals NAT ZERO SUCC), or nil."
  (sigillo-signature-entry signature :numerals))

(defun sigillo-signature-texts (signature)
  "What the texts are in SIGNATURE, (texts TEXT), or nil."
  (sigillo-signature-entry signature :texts))

(defun sigillo-signature-constructors (signature former)
  "The ways into the type FORMER, in SIGNATURE."
  (seq-keep (lambda (line)
              (pcase (cdr line)
                (`(constructor ,_ ,(pred (eq former))) (car line))))
            signature))

(defun sigillo-signature-names (signature)
  "The names of SIGNATURE, the newest first."
  (seq-uniq (seq-remove #'keywordp (seq-map #'car signature))))

(defun sigillo-signature-pending (signature)
  "The names of SIGNATURE that were claimed and never defined."
  (seq-filter (lambda (name)
                (pcase (sigillo-signature-entry signature name)
                  (`(claimed ,_) t)
                  (_ nil)))
              (sigillo-signature-names signature)))

(provide 'sigillo-signature)
;;; sigillo-signature.el ends here
