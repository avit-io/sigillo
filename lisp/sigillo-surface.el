;;; sigillo-surface.el --- the five abbreviations, in and out  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; What one writes is a little shorter than what the kernel reads:
;;
;;   one writes             for
;;   (lam (x y) e)          (lam (x) (lam (y) e))
;;   (Pi (x A) (y B) C)     (Pi (x A) (Pi (y B) C))
;;   (-> A B C)             (Pi (_ A) (Pi (_ B) C))
;;   (f a b)                ((f a) b)
;;   U                      (U 0)
;;
;; `sigillo-surface-expand' goes from the first to the second, and
;; `sigillo-surface-abbreviate' comes back, to show a term.  Neither is trusted:
;; the kernel sees only what expansion gives, and refuses what is not a term.

;;; Code:

(require 'sigillo-term)

;;;; In

(defun sigillo-surface-expand (form)
  "FORM, a term as it is written, without abbreviations.
What is not written as a term is left as it is, for the kernel to refuse."
  (pcase form
    ('U '(U 0))
    ((pred symbolp) form)
    (`(U ,_) form)
    (`(-> ,domain ,result)
     `(Pi (_ ,(sigillo-surface-expand domain)) ,(sigillo-surface-expand result)))
    (`(-> ,domain ,next . ,more)
     `(Pi (_ ,(sigillo-surface-expand domain))
          ,(sigillo-surface-expand `(-> ,next ,@more))))
    (`(Pi (,x ,domain) ,result)
     `(Pi (,x ,(sigillo-surface-expand domain)) ,(sigillo-surface-expand result)))
    (`(Pi (,x ,domain) ,next . ,more)
     `(Pi (,x ,(sigillo-surface-expand domain))
          ,(sigillo-surface-expand `(Pi ,next ,@more))))
    (`(lam (,x) ,body) `(lam (,x) ,(sigillo-surface-expand body)))
    (`(lam (,x . ,more) ,body)
     `(lam (,x) ,(sigillo-surface-expand `(lam ,more ,body))))
    (`(the ,type ,body)
     `(the ,(sigillo-surface-expand type) ,(sigillo-surface-expand body)))
    (`(,(pred sigillo-surface--word-p) . ,_) form)
    (`(,function ,argument)
     (list (sigillo-surface-expand function) (sigillo-surface-expand argument)))
    (`(,function ,argument . ,more)
     (sigillo-surface-expand `((,function ,argument) ,@more)))
    (_ form)))

(defun sigillo-surface--word-p (object)
  "Whether OBJECT is a word that begins a form, an abbreviation or not."
  (memq object '(U Pi lam the ->)))

(defun sigillo-surface-command (form)
  "FORM, a command as it is written, with its terms expanded."
  (pcase form
    (`(claim ,name ,type) `(claim ,name ,(sigillo-surface-expand type)))
    (`(define ,name ,body) `(define ,name ,(sigillo-surface-expand body)))
    (`(same ,type ,left ,right)
     `(same ,@(seq-map #'sigillo-surface-expand (list type left right))))
    (`(seal ,name ,type . ,lines)
     `(seal ,name ,(sigillo-surface-expand type)
            ,@(seq-map #'sigillo-surface--line lines)))
    (`(explain ,(and inner `(same . ,_))) `(explain ,(sigillo-surface-command inner)))
    (`(explain ,term) `(explain ,(sigillo-surface-expand term)))
    (`(trace ,term) `(trace ,(sigillo-surface-expand term)))
    (`(operation ,name ,word . ,answers)
     `(operation ,name ,word ,@(seq-map #'sigillo-surface-expand answers)))
    (_ form)))

(defun sigillo-surface--line (line)
  "LINE, a line of a seal as it is written, with its terms expanded."
  (pcase line
    (`(intro ,name ,type) `(intro ,name ,(sigillo-surface-expand type)))
    (`(elim ,name ,type) `(elim ,name ,(sigillo-surface-expand type)))
    (`(compute ,type ,left ,right)
     `(compute ,@(seq-map #'sigillo-surface-expand (list type left right))))
    (_ line)))

;;;; Out

(defun sigillo-surface-abbreviate (term)
  "TERM as one would write it.  What is not a term comes back as it is."
  (pcase term
    ('(U 0) 'U)
    ((pred symbolp) term)
    (`(U ,_) term)
    (`(Pi (,x ,domain) ,result)
     (let ((domain (sigillo-surface-abbreviate domain))
           (inside (sigillo-surface-abbreviate result)))
       (if (eq x '_)
           ;; Nobody can use _: an arrow, and (-> A (-> B C)) is (-> A B C).
           (pcase inside
             (`(-> . ,more) `(-> ,domain ,@more))
             (_ `(-> ,domain ,inside)))
         ;; A name is kept, used or not: it says what the argument is for.
         ;; (Pi (x A) (Pi (y B) C)) is (Pi (x A) (y B) C).
         (pcase inside
           (`(Pi . ,more) `(Pi (,x ,domain) ,@more))
           (_ `(Pi (,x ,domain) ,inside))))))
    (`(lam (,x) ,body)
     (pcase (sigillo-surface-abbreviate body)
       (`(lam ,more ,inside) `(lam (,x ,@more) ,inside))
       (inside `(lam (,x) ,inside))))
    (`(the ,type ,body)
     `(the ,(sigillo-surface-abbreviate type) ,(sigillo-surface-abbreviate body)))
    (`(,function ,argument)
     (if (sigillo-surface--word-p function)
         term
       (let ((function (sigillo-surface-abbreviate function))
             (argument (sigillo-surface-abbreviate argument)))
         ;; ((f a) b) is (f a b), but ((lam (x) e) b) stays.
         (if (and (consp function) (not (sigillo-surface--word-p (car function))))
             (append function (list argument))
           (list function argument)))))
    (_ term)))

(provide 'sigillo-surface)
;;; sigillo-surface.el ends here
