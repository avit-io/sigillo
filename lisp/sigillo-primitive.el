;;; sigillo-primitive.el --- what Emacs computes in place of a term  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; A number written with successors costs as much as it is large, and a text
;; written with constructors costs more.  So there are two literals, 42 and "a
;; text", and a few functions that Emacs computes on them.  They are here, all of
;; them, and this is the whole of what is trusted about them:
;;
;;   arithmetic   a function of Emacs for each word.  Nobody is asked to believe
;;                that it is the one of a define: sigillo-literal.el holds the
;;                define to the equations of the word first.  What is trusted is
;;                that Emacs satisfies them.
;;   operations   a function of Emacs for each word, from texts and numbers.  They
;;                have no equations: what they give is what they are.  Their type
;;                is written here, so that none can be said to give a proof.
;;
;; Each is a function of its arguments and of nothing else.  If something that
;; Emacs lets one set could change it, one term would have two values, and
;; between the two there is a proof of Empty.

;;; Code:

(require 'seq)
(require 'subr-x)

(defun sigillo-primitive-text (string)
  "STRING as the text it is: without properties, and in one representation.
Emacs has two for a raw byte, which are `string=' and not `equal'."
  (string-to-multibyte (substring-no-properties string)))

(defconst sigillo-primitive-arithmetic
  `((+ number ,#'+)
    (- number ,(lambda (m n) (max 0 (- m n))))
    (* number ,#'*)
    (<= truth ,#'<=)
    (< truth ,#'<)
    (= truth ,#'=))
  "The arithmetic: each (WORD RESULT FUNCTION), a function of two numbers.")

(defun sigillo-primitive--substring (text from to)
  "TEXT between FROM and TO, both brought inside it."
  (let* ((size (length text)) (from (min from size)))
    (substring text from (max from (min to size)))))

(defun sigillo-primitive--split (text separator)
  "The pieces of TEXT between each SEPARATOR, the empty ones too."
  (let ((case-fold-search nil))
    (split-string text (regexp-quote separator))))

(defconst sigillo-primitive-operations
  `((concat (text text) text ,#'concat)
    (show (number) text ,#'number-to-string)
    (contains (text text) truth ,(lambda (text part) (and (string-search part text) t)))
    (distinct (text text) truth ,(lambda (one other) (not (string= one other))))
    (length (text) number ,#'length)
    (substring (text number number) text ,#'sigillo-primitive--substring)
    (split (text text) pieces ,#'sigillo-primitive--split))
  "The operations: each (WORD ARGUMENTS RESULT FUNCTION).
ARGUMENTS and RESULT are kinds: number, text, truth, and pieces, a list of
texts.")

(provide 'sigillo-primitive)
;;; sigillo-primitive.el ends here
