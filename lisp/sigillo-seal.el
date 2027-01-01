;;; sigillo-seal.el --- when the rules of a type agree  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; A seal block says four things about a new type:
;;
;;   (seal T K              the shape: T is a K
;;     (intro c C) ...      the ways in: each c is a C
;;     (elim e E)           the way out: e is an E
;;     (compute A l r)      what the way out does to a way in: l and r are the
;;     ...)                 same A
;;
;; The ways in are free, within limits.  The way out is not: it is the one that
;; the ways in justify.  So this file reads the intros, writes the eliminator and
;; the compute lines that follow from them, and compares them with the ones in
;; the block.  What goes into the signature is what the block says, not what
;; was written here: this file only refuses.
;;
;; The steps, in the order of `sigillo-seal':
;;
;;   1. the header is a type, and ends in a universe
;;   2. each intro is a type, and ends in T
;;   3. which arguments of T are parameters, and which are indices
;;   4. each argument of each constructor is small enough, and T is in it only
;;      as the type of the argument itself (strictly positive, direct recursion)
;;   5. the eliminator that the intros give is the one of the elim line
;;   6. the compute lines that the intros give are the ones of the block
;;
;; Parameters and indices.  T may take arguments.  A parameter is one that every
;; constructor leaves as it finds it: a (List A) is built from a (List A).  An
;; index is one that a constructor chooses: (refl A a) is an (Id A a a), not
;; any (Id A a b).  The parameters are the arguments from the first, up to where
;; some constructor stops leaving them alone.
;;
;; The data that go from one step to the next:
;;
;;   (family NAME PARAMETERS INDICES)
;;       PARAMETERS and INDICES are binders, each (X A)
;;   (constructor NAME ARGUMENTS INDICES)
;;       INDICES are the terms that the type it builds is at
;;       ARGUMENTS are each (Y B KIND), where KIND is
;;         (plain)                 B has nothing to do with the type
;;         (recursive INDICES)     B is the type itself, at INDICES
;;   (names TARGET MOTIVE CASES)
;;       the variables of the eliminator; CASES is an alist from the name of a
;;       constructor to the variable of its case
;;
;; The schema is Dybjer's, for inductive families.

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-eval)
(require 'sigillo-same)
(require 'sigillo-check)

(defun sigillo-seal (signature block)
  "SIGNATURE with the type that BLOCK declares, if its rules agree."
  (pcase-let* ((`(seal ,name ,type . ,lines) (sigillo-seal--block block))
               (intros (sigillo-seal--lines 'intro lines))
               (`(elim ,eliminator ,written) (sigillo-seal--elim name lines))
               (computes (sigillo-seal--lines 'compute lines))
               (avoid (append (sigillo-seal--symbols block)
                              (sigillo-signature-names signature)))
               ;; The names a binder of the family must not hide: those the block
               ;; gives, and those its types use.
               (reserved (append (list name eliminator)
                                 (seq-map #'cadr intros)
                                 (sigillo-term-free type)
                                 (seq-mapcat (lambda (intro)
                                               (sigillo-term-free (caddr intro)))
                                             intros))))
    (sigillo-seal--new-names
     signature (cons name (cons eliminator (seq-map #'cadr intros))))
    (let* (;; 1
           (level (sigillo-seal--header signature name type))
           (formed (sigillo-signature-add signature name `(former ,type)))
           ;; 2
           (shapes (seq-map (lambda (intro) (sigillo-seal--intro formed name type intro))
                            intros))
           ;; 3
           (count (sigillo-seal--parameter-count name type shapes))
           (family (sigillo-seal--family name type shapes count reserved avoid))
           (names (sigillo-seal--names intros avoid))
           ;; 4
           (constructors
            (seq-map (lambda (intro)
                       (sigillo-seal--constructor family intro names eliminator avoid))
                     intros))
           (introduced
            (seq-reduce (lambda (signature intro)
                          (sigillo-signature-add
                           signature (cadr intro) `(constructor ,(caddr intro) ,name)))
                        intros formed))
           ;; 5
           (variable (sigillo-seal--level-variable block eliminator written))
           (eliminated
            (sigillo-signature-add introduced eliminator
                                   `(eliminator ,written ,variable nil))))
      (sigillo-seal--sizes introduced family constructors level)
      (sigillo-seal--same-eliminator
       introduced eliminator written
       (sigillo-seal--eliminator-type family constructors names variable) variable)
      ;; 6
      (sigillo-signature-add
       introduced eliminator
       `(eliminator ,written ,variable
                    ,(sigillo-seal--rules eliminated family constructors names
                                          eliminator computes))))))

;;;; The block, as it is written

(defun sigillo-seal--block (block)
  "BLOCK, if it is written as a seal is."
  (pcase block
    (`(seal ,name ,type . ,lines)
     (unless (sigillo-term-name-p name)
       (sigillo-refuse "not a name" name))
     (sigillo-seal--must type)
     (seq-do #'sigillo-seal--line lines)
     block)
    (_ (sigillo-refuse "a seal is written (seal NAME TYPE LINE ...)"))))

(defun sigillo-seal--line (line)
  "Refuse LINE, unless it is written as a line of a seal is."
  (pcase line
    ((or `(intro ,name ,type) `(elim ,name ,type))
     (unless (sigillo-term-name-p name)
       (sigillo-refuse "not a name" name))
     (sigillo-seal--must type))
    (`(compute ,type ,left ,right)
     (seq-do #'sigillo-seal--must (list type left right))
     (when (seq-some #'sigillo-seal--levels (list type left right))
       (sigillo-refuse "a level variable is written only in the elim line")))
    (_ (sigillo-refuse "a line of a seal is an intro, an elim or a compute"))))

(defun sigillo-seal--must (term)
  "TERM, if it can be in a seal: a term with no literal."
  (when (sigillo-term-literals-p (sigillo-term-must term))
    (sigillo-refuse "a seal is written with constructors, and not with literals" term))
  term)

(defun sigillo-seal--lines (word lines)
  "Those of LINES that begin with WORD."
  (seq-filter (lambda (line) (eq (car line) word)) lines))

(defun sigillo-seal--elim (name lines)
  "The elim line among LINES, of the seal of NAME: there is one."
  (pcase (sigillo-seal--lines 'elim lines)
    (`(,elim) elim)
    (_ (sigillo-refuse "a seal has one elim line" name))))

(defun sigillo-seal--new-names (signature names)
  "Refuse, unless NAMES are new in SIGNATURE and differ from one another."
  (seq-do (lambda (name)
            (when (sigillo-signature-entry signature name)
              (sigillo-refuse "the name is taken" name)))
          names)
  (unless (= (length names) (length (seq-uniq names)))
    (sigillo-refuse "a seal gives each of its names once" (car names))))

(defun sigillo-seal--symbols (tree)
  "Every symbol written in TREE, a block or a part of one, but for the levels."
  (pcase tree
    (`(U ,_) nil)
    ((pred consp)
     (seq-union (sigillo-seal--symbols (car tree)) (sigillo-seal--symbols (cdr tree))))
    ((pred symbolp) (and tree (list tree)))
    (_ nil)))

(defun sigillo-seal--levels (term)
  "The level variables written in TERM."
  (pcase-exhaustive term
    ((pred symbolp) nil)
    (`(U ,level) (and (symbolp level) (list level)))
    (`(Pi (,_ ,domain) ,result)
     (seq-union (sigillo-seal--levels domain) (sigillo-seal--levels result)))
    (`(lam (,_) ,body) (sigillo-seal--levels body))
    (`(the ,type ,body)
     (seq-union (sigillo-seal--levels type) (sigillo-seal--levels body)))
    (`(,function ,argument)
     (seq-union (sigillo-seal--levels function) (sigillo-seal--levels argument)))))

(defun sigillo-seal--applied (head &rest groups)
  "HEAD applied to the terms of GROUPS, which are lists of terms, in order."
  (sigillo-term-apply head (apply #'append groups)))

(defun sigillo-seal--fresh-list (bases avoid)
  "A name for each of BASES, new among AVOID and different from the others."
  (reverse (seq-reduce (lambda (chosen base)
                         (cons (sigillo-term-fresh base (append chosen avoid)) chosen))
                       bases nil)))

;;;; 1. The header

(defun sigillo-seal--header (signature name type)
  "The level of the universe that TYPE, the type of NAME, ends in."
  (sigillo-check-level signature nil type)
  (pcase (cdr (sigillo-term-telescope type))
    (`(U ,(and level (pred natnump))) level)
    (_ (sigillo-refuse "the type of a sealed type ends in a universe" name type))))

;;;; 2. The intros

(defun sigillo-seal--intro (signature name type intro)
  "INTRO, as its binders and the arguments of NAME it ends in.
The answer is (BINDERS . ARGUMENTS).  TYPE is the type of NAME."
  (pcase-let* ((`(intro ,constructor ,written) intro)
               (`(,binders . ,result) (sigillo-term-telescope written))
               (`(,head . ,arguments) (sigillo-term-spine result))
               (arity (length (car (sigillo-term-telescope type))))
               (bound (remq '_ (seq-map #'car binders))))
    (sigillo-check-level signature nil written)
    (unless (and (eq head name) (= (length arguments) arity))
      (sigillo-refuse "an intro ends in the type, applied to all its arguments"
                      constructor written))
    (unless (= (length bound) (length (seq-uniq bound)))
      (sigillo-refuse "an intro names each of its arguments once" constructor))
    (cons binders arguments)))

;;;; 3. Parameters and indices

(defun sigillo-seal--parameter-count (name type shapes)
  "How many of the first arguments of NAME every constructor leaves alone.
SHAPES are the intros, as `sigillo-seal--intro' gives them."
  (seq-reduce (lambda (count shape) (min count (sigillo-seal--left-alone name shape)))
              shapes
              (length (car (sigillo-term-telescope type)))))

(defun sigillo-seal--left-alone (name shape)
  "How many of the first arguments of NAME the constructor of SHAPE leaves alone.
It leaves one alone if it takes it as its own argument, in the same place,
and hands it on unchanged wherever NAME is written in its type."
  (pcase-let* ((`(,binders . ,arguments) shape)
               (bound (seq-map #'car binders))
               ;; Where NAME is the type of an argument, and what it is applied to.
               (recursive
                (seq-mapcat (lambda (binder)
                              (pcase-let ((`(,head . ,arguments)
                                           (sigillo-term-spine (cadr binder))))
                                (and (eq head name) (list arguments))))
                            binders))
               ;; An argument whose type mentions NAME is no parameter, nor is any
               ;; after it.
               (first-mention
                (or (seq-position binders name
                                  (lambda (binder name)
                                    (memq name (sigillo-term-free (cadr binder)))))
                    (length binders))))
    (seq-min (cons first-mention
                   (seq-map (lambda (arguments) (sigillo-seal--prefix bound arguments))
                            (cons arguments recursive))))))

(defun sigillo-seal--prefix (names arguments)
  "How many of the first ARGUMENTS are, in order, the first of NAMES."
  (named-let count ((names names) (arguments arguments) (number 0))
    (if (and names arguments
             (not (eq (car names) '_))
             (eq (car names) (car arguments)))
        (count (cdr names) (cdr arguments) (1+ number))
      number)))

(defun sigillo-seal--family (name type shapes count reserved avoid)
  "The family of NAME, a TYPE, whose first COUNT arguments are parameters.
A binder of TYPE keeps its name, unless it is among RESERVED.  One that has
no name takes the one the first of SHAPES gives it, or a new one, not among
AVOID."
  (pcase-let* ((`(,binders . ,_) (sigillo-term-telescope type))
               (first (car (car shapes)))
               (names
                (reverse
                 (seq-reduce
                  (lambda (chosen binder-and-index)
                    (pcase-let* ((`((,x ,_) . ,index) binder-and-index)
                                 (given (cond ((not (eq x '_)) x)
                                              ((and (< index count) first)
                                               (car (nth index first))))))
                      (cons (if given
                                (sigillo-term-fresh given (append chosen reserved))
                              (sigillo-term-fresh (if (< index count) 'A 'x)
                                                  (append chosen avoid)))
                            chosen)))
                  (seq-map-indexed #'cons binders)
                  nil)))
               (renamed (sigillo-seal--rename-telescope binders names)))
    `(family ,name ,(seq-take renamed count) ,(seq-drop renamed count))))

(defun sigillo-seal--rename-telescope (binders names)
  "BINDERS, each (X A), with NAMES in place of their variables."
  (named-let next ((binders binders) (names names) (renaming nil) (done nil))
    (pcase-exhaustive binders
      ('nil (reverse done))
      (`((,x ,type) . ,rest)
       (next rest (cdr names)
             (if (eq x '_) renaming (cons (cons x (car names)) renaming))
             (cons (list (car names) (sigillo-term-subst type renaming)) done))))))

(defun sigillo-seal--names (intros avoid)
  "The variables of the eliminator of a type with INTROS, not among AVOID."
  (pcase-let* ((constructors (seq-map #'cadr intros))
               (`(,target ,motive . ,cases)
                (sigillo-seal--fresh-list
                 (append '(target motive)
                         (seq-map (lambda (constructor)
                                    (intern (format "case-%s" constructor)))
                                  constructors))
                 avoid)))
    `(names ,target ,motive ,(seq-mapn #'cons constructors cases))))

;;;; 4. The constructors

(defun sigillo-seal--constructor (family intro names eliminator avoid)
  "The constructor that INTRO gives to FAMILY.
Its parameters take the names of FAMILY.  An argument without a name is
given one, not among AVOID.  NAMES and ELIMINATOR are not to be hidden."
  (pcase-let* ((`(family ,name ,parameters ,_) family)
               (`(intro ,constructor ,type) intro)
               (`(names ,target ,motive ,cases) names)
               (count (length parameters))
               (`(,binders . ,result) (sigillo-term-telescope type))
               (renaming (seq-mapn (lambda (binder parameter)
                                     (cons (car binder) (car parameter)))
                                   (seq-take binders count) parameters))
               ;; What comes after the parameters, in the names of the family.  A
               ;; binder that would hide one of them is renamed by the substitution.
               (`(,arguments . ,ending)
                (sigillo-term-telescope
                 (sigillo-term-subst (sigillo-term-pi (seq-drop binders count) result)
                                     renaming)))
               (named (sigillo-seal--name-arguments
                       arguments (append (seq-map #'car parameters) avoid)))
               (indices (seq-drop (cdr (sigillo-term-spine ending)) count)))
    (when (seq-intersection (seq-map #'car named)
                            (append (list name eliminator constructor target motive)
                                    (seq-map #'cdr cases)))
      (sigillo-refuse "an argument has a name that the seal needs: call it otherwise"
                      constructor))
    `(constructor ,constructor
                  ,(seq-map (lambda (binder) (sigillo-seal--argument name count binder))
                            named)
                  ,indices)))

(defun sigillo-seal--name-arguments (binders avoid)
  "BINDERS, with a new name for each that has none, not among AVOID."
  (let ((taken (append (seq-map #'car binders) avoid)))
    (reverse
     (seq-reduce (lambda (done binder)
                   (cons (if (eq (car binder) '_)
                             (list (sigillo-term-fresh
                                    'a (append (seq-map #'car done) taken))
                                   (cadr binder))
                           binder)
                         done))
                 binders nil))))

(defun sigillo-seal--argument (name count binder)
  "BINDER, (Y B), as an argument of a constructor of NAME: (Y B KIND).
The first COUNT arguments of NAME are its parameters."
  (pcase-let* ((`(,y ,type) binder)
               (`(,head . ,arguments) (sigillo-term-spine type))
               (indices (seq-drop arguments count)))
    (cond
     ;; The type itself, and not inside its own indices.
     ((and (eq head name)
           (not (seq-some (lambda (index) (memq name (sigillo-term-free index)))
                          indices)))
      (list y type `(recursive ,indices)))
     ;; Anywhere else it is refused: to the left of an arrow it is not positive,
     ;; and to the right of one, or inside another type, it is not in the schema.
     ((memq name (sigillo-term-free type))
      (sigillo-refuse "the type is in an argument, and not strictly positively"
                      y type))
     (t (list y type '(plain))))))

(defun sigillo-seal--sizes (signature family constructors level)
  "Refuse, if an index or an argument is too large for a type of LEVEL.
What a type of a universe is made of is in that universe, or below.  The
parameters are free: they are chosen before the type is."
  (pcase-let ((`(family ,name ,parameters ,indices) family))
    (sigillo-seal--small signature name parameters indices level)
    (seq-do (lambda (constructor)
              (pcase-let ((`(constructor ,constructor ,arguments ,_) constructor))
                (sigillo-seal--small
                 signature constructor parameters
                 (seq-map (lambda (argument) (seq-take argument 2)) arguments)
                 level)))
            constructors)))

(defun sigillo-seal--small (signature name free bound level)
  "Refuse, unless each type of the binders BOUND is in a universe up to LEVEL.
The binders FREE come before them, and are not looked at.  NAME is whose
binders they are."
  (named-let next ((binders (append free bound)) (context nil) (position 0))
    (pcase-exhaustive binders
      ('nil t)
      (`((,x ,type) . ,rest)
       (let ((size (sigillo-check-level signature context type)))
         (when (and (>= position (length free)) (> size level))
           (sigillo-refuse "too large for the universe of the type" name x type))
         (next rest
               (sigillo-context-extend
                context x (sigillo-eval signature (sigillo-context-env context) type))
               (1+ position)))))))

;;;; 5. The eliminator that the intros give

;; For a family T with parameters P, indices I and constructors c, each with
;; arguments Y, the eliminator is a function of
;;
;;   the parameters           P ...
;;   the indices              I ...
;;   the target               an element of (T P ... I ...)
;;   the motive               a type for each element, at any indices
;;   a case for each c        what to give for (c P ... Y ...), given, for each
;;                            argument that is itself in T, what was given for it
;;
;; and it gives what the motive says for the target.

(defun sigillo-seal--eliminator-type (family constructors names variable)
  "The type of the eliminator of FAMILY with CONSTRUCTORS, a term.
NAMES are its variables, and VARIABLE the level variable of its motive."
  (pcase-let* ((`(family ,name ,parameters ,indices) family)
               (`(names ,target ,motive ,cases) names)
               (parameter-names (seq-map #'car parameters))
               (index-names (seq-map #'car indices))
               (whole (sigillo-seal--applied name parameter-names index-names)))
    (sigillo-term-pi
     (append parameters
             indices
             (list (list target whole)
                   (list motive
                         (sigillo-term-pi indices `(Pi (_ ,whole) (U ,variable)))))
             (seq-map (lambda (constructor)
                        (list (cdr (assq (cadr constructor) cases))
                              (sigillo-seal--case-type constructor parameter-names
                                                       motive)))
                      constructors))
     (sigillo-seal--applied motive index-names (list target)))))

(defun sigillo-seal--case-type (constructor parameters motive)
  "The type of the case of CONSTRUCTOR, a term.
PARAMETERS are the names of the parameters, MOTIVE the name of the motive."
  (pcase-let* ((`(constructor ,name ,arguments ,indices) constructor)
               (built (sigillo-seal--applied name parameters (seq-map #'car arguments)))
               ;; One hypothesis for each argument that is itself in the type.
               (hypotheses
                (seq-mapcat
                 (lambda (argument)
                   (pcase-exhaustive argument
                     (`(,y ,_ (recursive ,at))
                      (list (list '_ (sigillo-seal--applied motive at (list y)))))
                     (`(,_ ,_ (plain)) nil)))
                 arguments)))
    (sigillo-term-pi
     (append (seq-map (lambda (argument) (seq-take argument 2)) arguments) hypotheses)
     (sigillo-seal--applied motive indices (list built)))))

(defun sigillo-seal--level-variable (block eliminator written)
  "The level variable of WRITTEN, the type of ELIMINATOR in BLOCK."
  (pcase (sigillo-seal--levels written)
    (`(,variable)
     (when (memq variable (sigillo-seal--symbols block))
       (sigillo-refuse "a level variable is not also the name of something" variable))
     variable)
    (_ (sigillo-refuse "the motive of an eliminator ends in (U i), i a level variable"
                       eliminator))))

(defun sigillo-seal--at-level (term variable number)
  "TERM, with the level NUMBER in place of the level VARIABLE."
  (pcase-exhaustive term
    ((pred symbolp) term)
    (`(U ,level) (if (eq level variable) `(U ,number) term))
    (`(Pi (,x ,domain) ,result)
     `(Pi (,x ,(sigillo-seal--at-level domain variable number))
          ,(sigillo-seal--at-level result variable number)))
    (`(lam (,x) ,body) `(lam (,x) ,(sigillo-seal--at-level body variable number)))
    (`(the ,type ,body)
     `(the ,(sigillo-seal--at-level type variable number)
           ,(sigillo-seal--at-level body variable number)))
    (`(,function ,argument)
     (list (sigillo-seal--at-level function variable number)
           (sigillo-seal--at-level argument variable number)))))

(defun sigillo-seal--same-eliminator (signature eliminator written expected variable)
  "Refuse, unless WRITTEN is EXPECTED, the type of ELIMINATOR that the intros give.
VARIABLE is the level variable of both."
  ;; What was written here is looked at too: at level 0 it has to be a type.
  (sigillo-check-level signature nil (sigillo-seal--at-level expected variable 0))
  (unless (sigillo-same-p signature 0
                          (sigillo-eval signature nil expected)
                          (sigillo-eval signature nil written))
    (sigillo-refuse "the elim line is not the eliminator that the intros give"
                    eliminator expected written)))

;;;; 6. The compute lines that the intros give

;; There is one for each constructor c:
;;
;;   the eliminator, on (c P ... Y ...), is the case of c, given the Y and, for
;;   each of them that is itself in T, the eliminator on it.

(defun sigillo-seal--expected-line (family constructor names eliminator)
  "The compute line of CONSTRUCTOR of FAMILY, as (TYPE LEFT RIGHT).
NAMES are the variables of ELIMINATOR."
  (pcase-let* ((`(family ,_ ,parameters ,_) family)
               (`(constructor ,name ,arguments ,indices) constructor)
               (`(names ,_ ,motive ,cases) names)
               (parameter-names (seq-map #'car parameters))
               (case-names (seq-map #'cdr cases))
               (built (sigillo-seal--applied name parameter-names
                                             (seq-map #'car arguments)))
               (eliminate
                (lambda (indices target)
                  (sigillo-seal--applied eliminator parameter-names indices
                                         (list target motive) case-names))))
    (list (sigillo-seal--applied motive indices (list built))
          (funcall eliminate indices built)
          (sigillo-seal--applied
           (cdr (assq name cases))
           (seq-map #'car arguments)
           (seq-mapcat (lambda (argument)
                         (pcase-exhaustive argument
                           (`(,y ,_ (recursive ,at)) (list (funcall eliminate at y)))
                           (`(,_ ,_ (plain)) nil)))
                       arguments)))))

(defun sigillo-seal--rules (signature family constructors names eliminator computes)
  "The rules of ELIMINATOR that COMPUTES give, one for each of CONSTRUCTORS.
SIGNATURE has ELIMINATOR in it, with no rules yet."
  (let ((rules (seq-map (lambda (compute)
                          (sigillo-seal--rule signature family constructors names
                                              eliminator compute))
                        computes)))
    (seq-map (lambda (constructor)
               (pcase (seq-filter (lambda (rule) (eq (car rule) (cadr constructor)))
                                  rules)
                 (`(,rule) rule)
                 (_ (sigillo-refuse "there is one compute line for each constructor"
                                    (cadr constructor)))))
             constructors)))

(defun sigillo-seal--rule (signature family constructors names eliminator compute)
  "The rule that COMPUTE gives to ELIMINATOR, if it is the line the intros give.
The line is compared with the expected one under its own variables."
  (pcase-let* ((`(compute ,type ,left ,right) compute)
               (`(family ,_ ,parameters ,indices) family)
               (`(names ,_ ,motive ,cases) names)
               (`(,head . ,arguments) (sigillo-term-spine left))
               (parameter-count (length parameters))
               (index-count (length indices))
               (target-place (+ parameter-count index-count)))
    (unless (and (eq head eliminator)
                 (= (length arguments) (+ target-place 2 (length constructors))))
      (sigillo-refuse "the left of a compute line is the eliminator with all its arguments"
                      left))
    (pcase-let* ((`(,built-head . ,built-arguments)
                  (sigillo-term-spine (nth target-place arguments)))
                 (constructor (seq-find (lambda (constructor)
                                          (eq (cadr constructor) built-head))
                                        constructors)))
      (unless (and constructor
                   (= (length built-arguments)
                      (+ parameter-count (length (caddr constructor)))))
        (sigillo-refuse "the target of a compute line is a constructor with all its arguments"
                        left))
      (let* (;; The variables of the line as written, and those of the expected
             ;; line, in the same order: parameters, arguments, motive, cases.
             (written (append (seq-take arguments parameter-count)
                              (seq-drop built-arguments parameter-count)
                              (seq-drop arguments (1+ target-place))))
             (generated (append (seq-map #'car parameters)
                                (seq-map #'car (caddr constructor))
                                (list motive)
                                (seq-map #'cdr cases)))
             (_ (sigillo-seal--line-variables signature written left))
             (renaming (seq-mapn #'cons generated written))
             (expected (seq-map (lambda (term) (sigillo-term-subst term renaming))
                                (sigillo-seal--expected-line family constructor names
                                                             eliminator)))
             (env (seq-map-indexed (lambda (variable index)
                                     (cons variable (sigillo-eval-local index variable)))
                                   written)))
        (unless (seq-every-p
                 #'identity
                 (seq-mapn (lambda (one other)
                             (sigillo-same-p signature (length written)
                                             (sigillo-eval signature env one)
                                             (sigillo-eval signature env other)))
                           (list type left right) expected))
          (apply #'sigillo-refuse "a compute line is not the one that the intros give"
                 (append expected (list type left right))))
        ;; The rule as it runs: the indices are not looked at, because the types
        ;; fix them, and the parameters are read from the front.
        (list built-head
              (append (seq-map (lambda (x) `(var ,x)) (seq-take written parameter-count))
                      (make-list index-count '(any))
                      (list `(con ,built-head
                                  ,(append (make-list parameter-count '(any))
                                           (seq-map (lambda (x) `(var ,x))
                                                    (seq-drop built-arguments
                                                              parameter-count)))))
                      (seq-map (lambda (x) `(var ,x))
                               (seq-drop arguments (1+ target-place))))
              right)))))

(defun sigillo-seal--line-variables (signature variables left)
  "Refuse, unless VARIABLES, those of the compute line with LEFT, are variables.
Each is a name, none is a name of SIGNATURE, and no two are the same."
  (unless (and (seq-every-p #'sigillo-term-name-p variables)
               (not (seq-some (lambda (variable)
                                (sigillo-signature-entry signature variable))
                              variables))
               (= (length variables) (length (seq-uniq variables))))
    (sigillo-refuse "the variables of a compute line are new names, each its own"
                    left)))

(provide 'sigillo-seal)
;;; sigillo-seal.el ends here
