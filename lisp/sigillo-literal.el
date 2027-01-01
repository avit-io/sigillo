;;; sigillo-literal.el --- numbers, texts, and what Emacs computes on them  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; Four commands, and nothing in the language has a literal before they are given:
;;
;;   (numerals Nat zero succ)       3 is (succ (succ (succ zero))): a shorter way
;;                                  to write it, and to keep it
;;   (arithmetic plus +)            plus, which is defined, is computed by Emacs
;;                                  when its arguments are numbers
;;   (texts Text)                   Text is a new type, and "abc" is a Text
;;   (operation join concat)        join is a new function, that Emacs computes
;;   (operation has contains true false)
;;   (operation cut split NONE MORE)
;;
;; The first two add nothing to what can be proved.  Nat has to be sealed with
;; those two ways in and no other, so a number is an element of it.  And plus has
;; to satisfy, here, the equations that fix addition on every number: then Emacs
;; gives what the define would have given, and only sooner.
;;
;; The last two do add something: a type without a way out, and functions on it.
;; Their types are made here from the kinds of sigillo-primitive.el: a Text, a
;; number, one of two constructors, a list.  None of them can be a proof.
;;
;; The answer to each is (trusted NAME), so that what is trusted can be read in
;; the answers.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-primitive)
(require 'sigillo-eval)
(require 'sigillo-same)
(require 'sigillo-check)
(require 'sigillo-judge)

;;;; Numbers

(defun sigillo-literal-numerals (signature nat zero succ)
  "SIGNATURE, where a number is an element of NAT, built by ZERO and SUCC."
  (when (sigillo-signature-numerals signature)
    (sigillo-refuse "the numbers have a type already" nat))
  (pcase (sigillo-signature-entry signature nat)
    (`(former (U 0)) t)
    (_ (sigillo-refuse "the type of the numbers is a sealed type of U" nat)))
  (unless (and (seq-set-equal-p (sigillo-signature-constructors signature nat) (list zero succ))
               (not (eq zero succ))
               (sigillo-literal--has-type-p signature zero nat)
               (sigillo-literal--has-type-p signature succ `(Pi (_ ,nat) ,nat)))
    (sigillo-refuse "a type of numbers has two ways in: the first, and the next of each"
                    nat zero succ))
  (sigillo-signature-add signature :numerals `(numerals ,nat ,zero ,succ)))

(defun sigillo-literal--has-type-p (signature name type)
  "Whether the type of NAME in SIGNATURE is TYPE, a closed term."
  (sigillo-same-p signature 0
                  (sigillo-synth signature nil name)
                  (sigillo-eval signature nil type)))

(defun sigillo-literal--numerals (signature)
  "The type of the numbers in SIGNATURE and its two ways in, or refuse."
  (pcase (sigillo-signature-numerals signature)
    (`(numerals . ,names) names)
    (_ (sigillo-refuse "the numbers have no type yet: see numerals"))))

;;;; Arithmetic

(defun sigillo-literal-arithmetic (signature name word)
  "SIGNATURE, where the define NAME is computed as WORD on two numbers.
It has to satisfy the equations of WORD, which leave no other value for it."
  (pcase-let* ((`(,nat ,zero ,succ) (sigillo-literal--numerals signature))
               (`(,_ ,kind ,_) (or (assq word sigillo-primitive-arithmetic)
                                   (sigillo-refuse "not a word of arithmetic" word)))
               (`(defined ,type ,body)
                (pcase (sigillo-signature-entry signature name)
                  ((and entry `(defined ,_ ,_)) entry)
                  (_ (sigillo-refuse "what Emacs computes is defined before" name))))
               (result (pcase-exhaustive kind
                         ('number '(number))
                         ('truth (sigillo-literal--truth signature name zero succ))))
               (codomain (pcase-exhaustive result
                           ('(number) nat)
                           (`(truth ,yes ,_) (sigillo-literal--type-of signature yes)))))
    (unless (sigillo-literal--has-type-p signature name `(Pi (_ ,nat) (Pi (_ ,nat) ,codomain)))
      (sigillo-refuse "not a function of two numbers" name type))
    (seq-do (pcase-lambda (`(,left ,right))
              (unless (sigillo-literal--equation-p signature nat codomain left right)
                (sigillo-refuse "the define does not satisfy an equation of the word"
                                name word left right)))
            (sigillo-literal--equations signature name word zero succ result))
    (sigillo-signature-add signature name `(computed ,type ,body ,word ,result))))

(defun sigillo-literal--truth (signature name zero succ)
  "The two answers of the comparison NAME, as (truth YES NO).
They are what it gives on two zeros, or on ZERO and its SUCC, and on the
contrary: whatever is asked, 0 <= 1 and 0 < 1, and not 1 <= 0 nor 1 < 0."
  (let* ((one (list succ zero))
         (answer (lambda (m n)
                   (sigillo-synth signature nil (list (list name m) n))
                   (sigillo-quote signature nil
                                  (sigillo-eval signature nil (list (list name m) n)))))
         (above (funcall answer one zero))
         (equal (funcall answer zero zero))
         (below (funcall answer zero one)))
    ;; In =, 0 and 1 are as 1 and 0: then the other answer is the one of 0 and 0.
    `(truth ,@(seq-map (lambda (said) (sigillo-literal--answer signature said))
                       (list (if (equal below above) equal below) above)))))

(defun sigillo-literal--answer (signature term)
  "TERM, if it is a constructor of SIGNATURE that takes nothing, or refuse."
  (pcase (and (symbolp term) (sigillo-signature-entry signature term))
    (`(constructor ,_ ,_) term)
    (_ (sigillo-refuse "an answer is a constructor that takes nothing" term))))

(defun sigillo-literal--type-of (signature term)
  "The type of TERM, which is closed, as a term."
  (sigillo-quote signature nil (sigillo-synth signature nil term)))

(defun sigillo-literal--equations (signature name word zero succ result)
  "The equations of WORD for NAME, each (LEFT RIGHT): functions of two numbers.
By induction on the numbers, they leave one value for each pair of them.
RESULT has the two answers of a comparison."
  (pcase-let* ((names (sigillo-signature-names signature))
               (m (sigillo-term-fresh 'm names))
               (n (sigillo-term-fresh 'n names))
               (f (lambda (one other) (list (list name one) other)))
               (next (lambda (number) (list succ number)))
               (`(,yes ,no) (pcase result (`(truth ,yes ,no) (list yes no)) (_ '(nil nil))))
               (both (list (funcall f (funcall next m) (funcall next n)) (funcall f m n))))
    (seq-map
     (lambda (equation)
       (seq-map (lambda (side) `(lam (,m) (lam (,n) ,side))) equation))
     (pcase-exhaustive word
       ('+ (list (list (funcall f zero n) n)
                 (list (funcall f (funcall next m) n) (funcall next (funcall f m n)))))
       ('* (let ((plus (or (sigillo-literal--computed signature '+)
                           (sigillo-refuse "the product comes after the sum" name))))
             (list (list (funcall f zero n) zero)
                   (list (funcall f (funcall next m) n)
                         (list (list plus n) (funcall f m n))))))
       ('- (list (list (funcall f m zero) m)
                 (list (funcall f zero (funcall next n)) zero)
                 both))
       ('<= (list (list (funcall f zero n) yes)
                  (list (funcall f (funcall next m) zero) no)
                  both))
       ('< (list (list (funcall f m zero) no)
                 (list (funcall f zero (funcall next n)) yes)
                 both))
       ('= (list (list (funcall f zero zero) yes)
                 (list (funcall f zero (funcall next n)) no)
                 (list (funcall f (funcall next m) zero) no)
                 both))))))

(defun sigillo-literal--computed (signature word)
  "The name that is computed as WORD in SIGNATURE, or nil."
  (car (seq-find (lambda (line)
                   (pcase (cdr line)
                     (`(computed ,_ ,_ ,(pred (eq word)) ,_) t)))
                 signature)))

(defun sigillo-literal--equation-p (signature nat codomain left right)
  "Whether LEFT and RIGHT are the same function of two NAT to CODOMAIN."
  (equal '(same)
         (sigillo-judge-same signature `(Pi (_ ,nat) (Pi (_ ,nat) ,codomain)) left right)))

;;;; Texts

(defun sigillo-literal-texts (signature name)
  "SIGNATURE, where NAME is a new type, that of the texts."
  (when (sigillo-signature-texts signature)
    (sigillo-refuse "the texts have a type already" name))
  (sigillo-literal--new-name signature name)
  (sigillo-signature-add (sigillo-signature-add signature name '(former (U 0)))
                         :texts `(texts ,name)))

(defun sigillo-literal--new-name (signature name)
  "Refuse, unless NAME is a name that SIGNATURE does not have."
  (unless (sigillo-term-name-p name)
    (sigillo-refuse "not a name" name))
  (when (sigillo-signature-entry signature name)
    (sigillo-refuse "the name is taken" name)))

(defun sigillo-literal--text-type (signature)
  "The name of the type of the texts in SIGNATURE, or refuse."
  (pcase (sigillo-signature-texts signature)
    (`(texts ,name) name)
    (_ (sigillo-refuse "the texts have no type yet: see texts"))))

;;;; Operations

(defun sigillo-literal-operation (signature name word answers)
  "SIGNATURE, where NAME is a new function, that Emacs computes as WORD.
ANSWERS are the two terms for yes and no, if it gives a truth, or the empty
list and the function that adds to one, if it gives pieces."
  (sigillo-literal--new-name signature name)
  (pcase-let* ((`(,_ ,kinds ,kind ,_) (or (assq word sigillo-primitive-operations)
                                          (sigillo-refuse "not a word of an operation" word)))
               (domains (seq-map (lambda (kind)
                                   (pcase-exhaustive kind
                                     ('number (car (sigillo-literal--numerals signature)))
                                     ('text (sigillo-literal--text-type signature))))
                                 kinds))
               (`(,result . ,codomain) (sigillo-literal--result signature kind answers))
               (type (sigillo-term-pi (seq-map (lambda (domain) (list '_ domain)) domains)
                                      codomain)))
    (sigillo-check-level signature nil type)
    (sigillo-signature-add signature name `(operation ,type ,word ,result))))

(defun sigillo-literal--result (signature kind answers)
  "How a result of KIND is said with ANSWERS, and its type: (RESULT . TYPE)."
  (pcase (cons kind answers)
    ('(number) (cons '(number) (car (sigillo-literal--numerals signature))))
    ('(text) (cons '(text) (sigillo-literal--text-type signature)))
    (`(truth ,yes ,no)
     (let ((type (sigillo-literal--type-of signature (sigillo-literal--answer signature yes))))
       (unless (and (not (eq yes no))
                    (sigillo-literal--has-type-p
                     signature (sigillo-literal--answer signature no) type))
         (sigillo-refuse "yes and no are two constructors of one type" yes no))
       (cons `(truth ,yes ,no) type)))
    (`(pieces ,none ,more)
     (seq-do #'sigillo-term-must answers)
     (let ((type (sigillo-literal--type-of signature none))
           (text (sigillo-literal--text-type signature)))
       (unless (sigillo-literal--has-type-p signature more
                                            `(Pi (_ ,text) (Pi (_ ,type) ,type)))
         (sigillo-refuse "what adds a piece takes a text and the rest" none more))
       (cons `(pieces ,none ,more) type)))
    (_ (sigillo-refuse "an operation is given what its result needs, and no more"
                       kind))))

(provide 'sigillo-literal)
;;; sigillo-literal.el ends here
