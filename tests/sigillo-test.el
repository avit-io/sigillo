;;; sigillo-test.el --- Sigillo's tests  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; emacs --batch -Q -L lisp -l tests/sigillo-test.el -f ert-run-tests-batch-and-exit
;; (make test, from the repository)
;;
;;   the prelude and the examples   every seal is sealed, every command goes well;
;;                                  so does the taste that the site shows
;;   cases.txt                      what the kernel accepts, what it refuses and why
;;   literals                       Emacs gives what the define gives; a text is one text
;;   the text                       the seals and the examples of doc/nucleo.org are
;;                                  those of the files that are checked
;;   around the kernel              the abbreviations come back; a trace ends where
;;                                  evaluation does; an explanation is the same term
;;   the host                       what is too deep for Emacs is refused
;;   terms                          substitution does not capture

;;; Code:

(require 'ert)
(require 'sigillo)

(defconst sigillo-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(defun sigillo-test--file (name)
  "The file NAME of the repository."
  (expand-file-name name sigillo-test--root))

(defun sigillo-test--examples ()
  "The prelude and then the examples: (SIGNATURE . ANSWERS)."
  (sigillo-run-all (car (sigillo-prelude))
                   (sigillo-read-file (sigillo-test--file "tests/esempi.sigillo"))))

(defun sigillo-test--terms (form)
  "The terms written in FORM, a command, without abbreviations."
  (pcase (sigillo-surface-command form)
    ((or `(claim ,_ ,term) `(define ,_ ,term)) (list term))
    (`(same . ,terms) terms)
    (`(seal ,_ ,type . ,lines)
     (cons type (seq-mapcat (lambda (line)
                              (pcase-exhaustive line
                                ((or `(intro ,_ ,term) `(elim ,_ ,term)) (list term))
                                (`(compute . ,terms) terms)))
                            lines)))))

(defun sigillo-test--written ()
  "Every command of the prelude and of the examples, as written."
  (append (sigillo-read-file (sigillo-test--file "sigillo/prelude.sigillo"))
          (sigillo-read-file (sigillo-test--file "tests/esempi.sigillo"))))

;;;; The prelude and the examples

(ert-deftest sigillo-prelude-is-sealed ()
  (should (equal (cdr (sigillo-prelude))
                 '((sealed Empty) (sealed Unit) (sealed Sum) (sealed Sigma)
                   (sealed Nat) (sealed List) (sealed Id)))))

(ert-deftest sigillo-examples-check ()
  (pcase-let ((`(,signature . ,answers) (sigillo-test--examples)))
    (should (equal (sigillo-troubles signature answers) nil))
    (should (= (length answers) 17))))

(ert-deftest sigillo-taste-checks ()
  ;; The file the site shows on its first page.
  (pcase-let ((`(,signature . ,answers)
               (sigillo-run-all (car (sigillo-prelude))
                                (sigillo-read-file
                                 (sigillo-test--file "doc/assaggio.sigillo")))))
    (should (equal (sigillo-troubles signature answers) nil))
    (should (equal (seq-map #'car answers)
                   '(sealed claimed defined same claimed defined)))))

;;;; cases.txt

(defun sigillo-test--case (case)
  "CASE, with what the kernel says of it: (CASE . TROUBLES)."
  (pcase-let* ((`(,_ ,source . ,_) case)
               (`(,signature . ,answers)
                (sigillo-run-all (car (sigillo-prelude)) (sigillo-read source))))
    (cons case (sigillo-troubles signature answers))))

(defun sigillo-test--as-expected-p (case troubles)
  "Whether TROUBLES are what CASE says there will be."
  (pcase-exhaustive case
    (`("accepts" ,_) (null troubles))
    (`("rejects" ,_ ,message)
     (seq-some (lambda (trouble) (string-search message trouble)) troubles))))

(ert-deftest sigillo-cases ()
  (let ((cases (sigillo-read-file (sigillo-test--file "tests/cases.txt"))))
    (should (> (length cases) 40))
    ;; The cases that do not go as they say, each with what the kernel said.
    (should (equal (seq-remove (lambda (tried)
                                 (sigillo-test--as-expected-p (car tried) (cdr tried)))
                               (seq-map #'sigillo-test--case cases))
                   nil))))

;;;; Literals

(defun sigillo-test--literals (words)
  "The signature of tests/letterali.sigillo, with the lines of arithmetic if WORDS."
  (car (sigillo-run-all
        (car (sigillo-prelude))
        (seq-remove (lambda (form) (and (not words) (eq (car form) 'arithmetic)))
                    (sigillo-read-file (sigillo-test--file "tests/letterali.sigillo"))))))

(ert-deftest sigillo-emacs-gives-what-the-define-gives ()
  ;; The same term, computed by Emacs and by the compute lines of the seal.
  (let ((fast (sigillo-test--literals t)) (slow (sigillo-test--literals nil))
        (normal (lambda (signature term)
                  (sigillo-quote signature nil (sigillo-eval signature nil term)))))
    (seq-do
     (lambda (name)
       (should (eq 'computed (car (sigillo-signature-entry fast name))))
       (should (eq 'defined (car (sigillo-signature-entry slow name))))
       (dotimes (m 8)
         (dotimes (n 8)
           (let ((term `((,name ,m) ,n)))
             (should (equal (list term (funcall normal fast term))
                            (list term (funcall normal slow term))))))))
     '(plus times minus at-most below equal))))

(ert-deftest sigillo-a-text-is-one-text ()
  ;; Emacs writes a raw byte in two ways, and a text can carry properties: if they were
  ;; different texts for one function and not for another, there would be a proof of Empty.
  (let ((signature (sigillo-test--literals t)))
    (seq-do (lambda (pair)
              (should (equal (cdr (sigillo-run signature `(same Text ,@pair))) '(same)))
              (should (equal (cdr (sigillo-run signature `(same Bool (other ,@pair) false)))
                             '(same))))
            (list (list "\300" (string-to-multibyte "\300"))
                  (list "a" (propertize "a" 'face 'bold))))
    (dolist (case-fold-search '(t nil))
      (should (equal (cdr (sigillo-run signature '(same Bool (has "ABC" "b") false))) '(same)))
      (should (equal (cdr (sigillo-run signature '(same (List Text) (cut "aXbxc" "x")
                                                        (cons Text "aXb" (cons Text "c" (null Text))))))
                     '(same))))))

(ert-deftest sigillo-trace-and-explain-read-literals ()
  (let ((signature (sigillo-test--literals t)))
    (should (equal (cdr (sigillo-run signature '(trace (plus 2 3)))) '(traced ((emacs plus) 5))))
    (should (equal (cdr (sigillo-run signature '(trace (ind-Nat 2 (lam (k) Nat) 0 (lam (k ih) k)))))
                   '(traced ((compute ind-Nat succ)
                             ((lam (k ih) k) 1 (ind-Nat 1 (lam (k) Nat) 0 (lam (k ih) k))))
                            (beta ((lam (ih) 1) (ind-Nat 1 (lam (k) Nat) 0 (lam (k ih) k))))
                            (beta 1))))
    (should (equal (cdr (sigillo-run signature '(explain (join "a" "b"))))
                   '(explained (the Text (join (the Text "a") (the Text "b"))))))))

;;;; The text

(defun sigillo-test--blocks (file)
  "The forms in the Lisp blocks of FILE, an Org file."
  (with-temp-buffer
    (insert-file-contents file)
    (named-let next ((forms nil))
      (if (re-search-forward "^#\\+begin_src scheme\n" nil t)
          (let ((start (point)))
            (re-search-forward "^#\\+end_src")
            (next (append forms
                          (sigillo-read (buffer-substring start (line-beginning-position))))))
        forms))))

(ert-deftest sigillo-text-is-the-files ()
  ;; What the text shows of the prelude and of the examples is what is checked:
  ;; every seal, claim and define of doc/nucleo.org is in the files, as it is.
  (let ((shown (seq-filter (lambda (form) (memq (car-safe form) '(seal claim define)))
                           (sigillo-test--blocks (sigillo-test--file "doc/nucleo.org"))))
        (written (sigillo-test--written)))
    (should (>= (length shown) 21))
    (seq-do (lambda (form) (should (member form written))) shown)
    ;; and every seal of the prelude is shown
    (seq-do (lambda (form)
              (when (eq (car form) 'seal) (should (member form shown))))
            written)))

;;;; Around the kernel

(ert-deftest sigillo-abbreviations-come-back ()
  ;; A term without abbreviations, abbreviated and expanded, is itself.
  (let ((terms (seq-mapcat #'sigillo-test--terms (sigillo-test--written))))
    (should (> (length terms) 50))
    (seq-do (lambda (term)
              (should (equal (sigillo-surface-expand (sigillo-surface-abbreviate term))
                             term)))
            terms)))

(ert-deftest sigillo-trace-ends-where-evaluation-does ()
  ;; The lazy steps and the evaluation of the kernel are two readings of the
  ;; same rules: the last term of a trace is the same as the first.
  (pcase-let ((`(,signature . ,_) (sigillo-test--examples)))
    (seq-do
     (lambda (source)
       (let* ((term (sigillo-surface-expand (car (sigillo-read source))))
              (steps (sigillo-trace signature term 1000))
              (last (cadr (car (last steps)))))
         (should steps)
         (should (sigillo-same-p signature 0
                                 (sigillo-eval signature nil term)
                                 (sigillo-eval signature nil last)))
         ;; and it is canonical: a constructor is at its head
         (should (memq (car (sigillo-term-spine last)) '(zero succ refl)))))
     '("(plus (succ zero) (succ zero))"
       "(plus-zero (succ (succ zero)))"
       "(ind-Nat (succ zero) (lam (k) Nat) zero (lam (k ih) (succ ih)))"
       "(cong-succ zero zero (refl Nat zero))"))))

(ert-deftest sigillo-trace-is-lazy ()
  ;; One compute line and two betas: the argument of succ is not touched.
  (pcase-let ((`(,signature . ,_) (sigillo-test--examples)))
    (should (equal (cdr (sigillo-run signature
                                     '(trace (ind-Nat (succ zero) (lam (k) Nat) zero
                                                      (lam (k ih) (succ ih))))))
                   '(traced
                     ((compute ind-Nat succ)
                      ((lam (k ih) (succ ih))
                       zero
                       (ind-Nat zero (lam (k) Nat) zero (lam (k ih) (succ ih)))))
                     (beta
                      ((lam (ih) (succ ih))
                       (ind-Nat zero (lam (k) Nat) zero (lam (k ih) (succ ih)))))
                     (beta
                      (succ (ind-Nat zero (lam (k) Nat) zero (lam (k ih) (succ ih))))))))))

(ert-deftest sigillo-explanation-is-the-term ()
  (pcase-let ((`(,signature . ,_) (sigillo-test--examples)))
    (should (equal (cdr (sigillo-run signature '(explain (succ zero))))
                   '(explained (the Nat (succ (the Nat zero))))))
    ;; An explanation is a term, and the same one.
    (seq-do
     (lambda (source)
       (let* ((term (sigillo-surface-expand (car (sigillo-read source))))
              (explained (sigillo-explain signature nil term)))
         (should (sigillo-synth signature nil explained))
         (should (sigillo-same-p signature 0
                                 (sigillo-eval signature nil term)
                                 (sigillo-eval signature nil explained)))))
     '("(plus (succ zero) (succ zero))"
       "(plus-zero (succ zero))"
       "(Pi (n Nat) (Id Nat (plus n zero) n))"
       "(zero-not-succ zero)"))))

(ert-deftest sigillo-not-same-shows-the-normal-forms ()
  (pcase-let ((`(,signature . ,_) (sigillo-test--examples)))
    (should (equal (cdr (sigillo-run signature
                                     '(explain (same (-> Nat Nat)
                                                     (lam (n) (plus n zero))
                                                     (lam (n) n)))))
                   '(not-same (-> Nat Nat)
                              (lam (n) (plus n zero))
                              (lam (n) n))))
    ;; What is not stuck goes on to its canonical form, also under a name.
    (should (equal (cdr (sigillo-run signature '(same Nat (plus (succ zero) zero) zero)))
                   '(not-same Nat (succ zero) zero)))))

;;;; The host

(ert-deftest sigillo-too-deep-is-refused ()
  ;; Emacs stops a recursion early.  The kernel gives itself room, and what is
  ;; still too deep is an answer, not an error of Emacs.
  (pcase-let* ((`(,signature . ,_) (sigillo-test--examples))
               (numeral (lambda (number)
                          (seq-reduce (lambda (term _) (list 'succ term))
                                      (number-sequence 1 number) 'zero))))
    (should (equal (cdr (sigillo-run signature
                                     `(same Nat (plus ,(funcall numeral 800) zero)
                                            ,(funcall numeral 800))))
                   '(same)))
    (should (equal (cdr (sigillo-run signature
                                     `(same Nat (plus ,(funcall numeral 5000) zero)
                                            ,(funcall numeral 5000))))
                   '(refused "too deep for Emacs to follow")))))

;;;; Terms

(ert-deftest sigillo-substitution-does-not-capture ()
  ;; y for x under a binder of y: the binder moves out of the way.
  (should (equal (sigillo-term-subst '(lam (y) (x y)) '((x . y)))
                 '(lam (y1) (y y1))))
  (should (equal (sigillo-term-subst '(Pi (y x) (f y)) '((x . y) (f . g)))
                 '(Pi (y y) (g y))))
  ;; a binder hides a binding of its own name
  (should (equal (sigillo-term-subst '(lam (x) x) '((x . zero)))
                 '(lam (x) x)))
  ;; all at once: x and y change places
  (should (equal (sigillo-term-subst '(x y) '((x . y) (y . x)))
                 '(y x))))

(provide 'sigillo-test)
;;; sigillo-test.el ends here
