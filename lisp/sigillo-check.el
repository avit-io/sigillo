;;; sigillo-check.el --- the rules of the paper  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The paper, in doc/nucleo.org, has two judgments under hypotheses:
;;
;;   a : A          a is an A
;;   a = b : A      a and b are the same A
;;
;; The second is sigillo-same.el.  This file is the first, and each rule of the
;; paper is a clause here.  There are two functions, because a rule is read in
;; one of two directions:
;;
;;   `sigillo-synth'   given a term, find its type
;;   `sigillo-check'   given a term and a type, see that the term has it
;;
;; Everything finds its own type, but for one thing: a lam.  A lam does not say
;; what its variable is, so it is checked against a Pi that does.
;;
;; A CONTEXT is the hypotheses: a list of (NAME TYPE), the innermost first, where
;; TYPE is a value.  The variable of the K-th hypothesis from the outside is the
;; local variable of level K.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)
(require 'sigillo-same)

;;;; The context

(defun sigillo-context-extend (context name type)
  "CONTEXT, and inside it the hypothesis that NAME is a TYPE."
  (cons (list name type) context))

(defun sigillo-context-next (context name)
  "The value of the variable NAME that one more hypothesis in CONTEXT would add."
  (sigillo-eval-local (length context) name))

(defun sigillo-context-names (context)
  "The names of the variables of CONTEXT, the innermost first."
  (seq-map #'car context))

(defun sigillo-context-env (context)
  "CONTEXT as an environment: each variable is itself."
  (seq-map-indexed (lambda (hypothesis index)
                     (cons (car hypothesis)
                           (sigillo-eval-local (- (length context) index 1)
                                               (car hypothesis))))
                   context))

(defun sigillo-check--value (signature context term)
  "The value of TERM, which mentions the variables of CONTEXT."
  (sigillo-eval signature (sigillo-context-env context) term))

(defun sigillo-check--show (signature context value)
  "VALUE as a term, to say what is wrong."
  (sigillo-quote signature (sigillo-context-names context) value))

;;;; a : A, from the term to the type

(defun sigillo-synth (signature context term)
  "The type of TERM under CONTEXT, as a value."
  (pcase-exhaustive term
    ((pred symbolp) (sigillo-check--name signature context term))

    ;; A literal has the type that the signature gives to all of its kind.
    ((pred natnump)
     (pcase (sigillo-signature-numerals signature)
       (`(numerals ,nat ,_ ,_) (sigillo-eval signature nil nat))
       (_ (sigillo-refuse "the numbers have no type yet: see numerals" term))))
    ((pred stringp)
     (pcase (sigillo-signature-texts signature)
       (`(texts ,text) (sigillo-eval signature nil text))
       (_ (sigillo-refuse "the texts have no type yet: see texts" term))))

    ;;   ------------------- U
    ;;    (U i) : (U i+1)
    (`(U ,level)
     (if (natnump level)
         `(universe ,(1+ level))
       (sigillo-refuse "a level variable is written only in a seal" term)))

    ;;    A : (U i)     x : A |- B : (U j)
    ;;   ---------------------------------- Pi
    ;;      (Pi (x A) B) : (U (max i j))
    ;;
    ;; The paper asks for A and B in the same universe: with lift, that is the
    ;; larger of the two.
    (`(Pi (,x ,domain) ,result)
     (let* ((domain-level (sigillo-check-level signature context domain))
            (inside (sigillo-context-extend
                     context x (sigillo-check--value signature context domain)))
            (result-level (sigillo-check-level signature inside result)))
       `(universe ,(max domain-level result-level))))

    (`(lam (,_) ,_)
     (sigillo-refuse "a lam does not say its type: write (the TYPE ...) around it"
                     term))

    (`(the ,type ,body)
     (sigillo-check-level signature context type)
     (let ((type-value (sigillo-check--value signature context type)))
       (sigillo-check signature context body type-value)
       type-value))

    ;;    f : (Pi (x A) B)     a : A
    ;;   ---------------------------- app
    ;;         (f a) : B[a/x]
    (`(,_ ,_)
     (pcase-let ((`(,head . ,arguments) (sigillo-term-spine term)))
       (cdr (sigillo-check-spine signature context head arguments))))))

(defun sigillo-check--name (signature context name)
  "The type of NAME: its hypothesis in CONTEXT, or its line in SIGNATURE."
  (let ((hypothesis (assq name context)))
    (if hypothesis
        (cadr hypothesis)
      (pcase-exhaustive (sigillo-signature-entry signature name)
        ((or `(defined ,type ,_) `(former ,type) `(constructor ,type ,_)
             `(computed ,type ,_ ,_ ,_) `(operation ,type ,_ ,_))
         (sigillo-eval signature nil type))
        ;; A promise is not yet a thing: using it would be an axiom, and using it
        ;; in its own definition would be a recursion.
        (`(claimed ,_)
         (sigillo-refuse "claimed, but not yet defined" name))
        (`(eliminator ,_ ,_ ,_)
         (sigillo-refuse "an eliminator is applied at least up to its motive" name))
        ('nil (sigillo-refuse "unknown name" name))))))

(defun sigillo-check-level (signature context term)
  "The level of the universe that TERM, a type under CONTEXT, is in."
  (pcase (sigillo-eval-whole (sigillo-synth signature context term))
    (`(universe ,level) level)
    (found (sigillo-refuse "not a type" term
                           (sigillo-check--show signature context found)))))

;;;; a : A, from the type to the term

(defun sigillo-check (signature context term type)
  "See that TERM is a TYPE under CONTEXT, or refuse.  TYPE is a value."
  (pcase (list term (if (eq (car-safe term) 'lam) (sigillo-eval-whole type) type))
    ;;          x : A |- b : B
    ;;   ----------------------------- lam
    ;;    (lam (x) b) : (Pi (x A) B)
    (`((lam (,x) ,body) (pi ,_ ,domain ,closure))
     (sigillo-check signature
                    (sigillo-context-extend context x domain)
                    body
                    (sigillo-eval-closure signature closure
                                          (sigillo-context-next context x))))
    (`((lam (,_) ,_) ,_)
     (sigillo-refuse "a lam, where what is expected is not a function" term
                     (sigillo-check--show signature context type)))

    ;;    a : A     A = B : (U i)                A : (U i)
    ;;   ------------------------- conv        -------------- lift
    ;;            a : B                         A : (U i+1)
    (_
     (let ((found (sigillo-synth signature context term)))
       (unless (sigillo-check--fits-p signature (length context) found type)
         (sigillo-refuse "expected one type, found another" term
                         (sigillo-check--show signature context type)
                         (sigillo-check--show signature context found)))))))

(defun sigillo-check--fits-p (signature depth found expected)
  "Whether what is a FOUND is also an EXPECTED, both types as values."
  ;; conv
  (or (sigillo-same-p signature depth found expected)
      ;; lift: a type of a level is also in the levels above.
      (pcase (list (sigillo-eval-whole found) (sigillo-eval-whole expected))
        (`((universe ,(and low (pred natnump))) (universe ,(and high (pred natnump))))
         (<= low high)))))

;;;; Applications

(defun sigillo-check-spine (signature context head arguments)
  "HEAD applied to ARGUMENTS under CONTEXT: (DOMAINS . TYPE).
TYPE is the type of the whole, and DOMAINS the types its arguments were
checked against, both as values."
  (pcase (and (symbolp head) (not (assq head context))
              (sigillo-signature-entry signature head))
    (`(eliminator ,type ,level ,_)
     (sigillo-check--eliminator signature context head type level arguments))
    (_
     (sigillo-check--arguments signature context
                               (sigillo-synth signature context head) arguments))))

(defun sigillo-check--arguments (signature context type arguments)
  "ARGUMENTS against the function type TYPE, one at a time: (DOMAINS . TYPE)."
  (named-let next ((type type) (arguments arguments) (domains nil))
    (if (null arguments)
        (cons (reverse domains) type)
      (pcase (sigillo-eval-whole type)
        (`(pi ,_ ,domain ,closure)
         (sigillo-check signature context (car arguments) domain)
         (next (sigillo-eval-closure
                signature closure
                (sigillo-eval-later signature (sigillo-context-env context) (car arguments)))
               (cdr arguments)
               (cons domain domains)))
        (_ (sigillo-refuse "applied, and it is not a function"
                           (sigillo-check--show signature context type)
                           (car arguments)))))))

;;;; The level of a motive

;; The type of an eliminator is written once, for every level: its motive ends
;; in (U i), and i is a level variable.  Each use of the eliminator has its own
;; level, and nobody writes it: it is read from the motive, which is the first
;; argument whose type ends in the level variable.
;;
;;   (ind-Nat n (lam (k) Nat) ...)    Nat is in (U 0): the level is 0
;;   (ind-Nat n (lam (k) U) ...)      U is in (U 1): the level is 1

(defun sigillo-check--eliminator (signature context name type level arguments)
  "The eliminator NAME applied to ARGUMENTS under CONTEXT: (DOMAINS . TYPE).
TYPE is its type as written, a term in which LEVEL is the level variable."
  (named-let next ((open (sigillo-eval signature nil type))
                   (rest arguments) (seen nil) (domains nil))
    (pcase (sigillo-eval-whole open)
      (`(pi ,_ ,domain ,closure)
       (cond
        ((null rest)
         (sigillo-refuse "an eliminator is applied at least up to its motive" name))
        ((sigillo-check--ends-in-variable-p signature (length context) domain)
         ;; The motive.  Its level is found, the type of the eliminator is read
         ;; again at that level, and the arguments already seen are given back.
         (let* ((number (sigillo-check--motive-level signature context (car rest) domain))
                (closed (sigillo-eval signature (list (cons level number)) type))
                (here (seq-reduce (lambda (type value)
                                    (sigillo-check--after signature type value))
                                  (reverse seen) closed))
                (answer (sigillo-check--arguments signature context here rest)))
           (cons (append (reverse domains) (car answer)) (cdr answer))))
        (t
         (sigillo-check signature context (car rest) domain)
         (let ((value (sigillo-eval-later signature (sigillo-context-env context) (car rest))))
           (next (sigillo-eval-closure signature closure value)
                 (cdr rest) (cons value seen) (cons domain domains))))))
      (_ (sigillo-refuse "an eliminator has a motive, and this has none" name)))))

(defun sigillo-check--after (signature type value)
  "What is left of the function type TYPE once it has been given VALUE."
  (pcase-exhaustive (sigillo-eval-whole type)
    (`(pi ,_ ,_ ,closure) (sigillo-eval-closure signature closure value))))

(defun sigillo-check--ends-in-variable-p (signature depth type)
  "Whether TYPE, a value, is a function type that ends in a level variable."
  (pcase (sigillo-eval-whole type)
    (`(universe ,level) (not (natnump level)))
    (`(pi ,x ,_ ,closure)
     (sigillo-check--ends-in-variable-p
      signature (1+ depth)
      (sigillo-eval-closure signature closure (sigillo-eval-local depth x))))
    (_ nil)))

(defun sigillo-check--motive-level (signature context motive type)
  "The level of MOTIVE, a term whose type is TYPE with the level left open."
  (pcase (list motive (sigillo-eval-whole type))
    ;; Under each lam of the motive, toward its body.
    (`((lam (,x) ,body) (pi ,_ ,domain ,closure))
     (sigillo-check--motive-level
      signature (sigillo-context-extend context x domain) body
      (sigillo-eval-closure signature closure (sigillo-context-next context x))))
    ;; The body is a type: the level is that of the universe it is in.
    (`(,_ (universe ,_)) (sigillo-check-level signature context motive))
    ;; A motive that is not written as a lam has a type that says the level.
    (_ (sigillo-check--last-level signature context motive
                                  (sigillo-synth signature context motive)))))

(defun sigillo-check--last-level (signature context motive type)
  "The level of the universe that TYPE, the type of MOTIVE, ends in."
  (named-let down ((type type) (depth (length context)))
    (pcase (sigillo-eval-whole type)
      (`(universe ,(and level (pred natnump))) level)
      (`(pi ,x ,_ ,closure)
       (down (sigillo-eval-closure signature closure (sigillo-eval-local depth x))
             (1+ depth)))
      (_ (sigillo-refuse "a motive gives a type for each element" motive)))))

(provide 'sigillo-check)
;;; sigillo-check.el ends here
