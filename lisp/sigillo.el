;;; sigillo.el --- the commands, and the edge of the kernel  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; Sigillo is The Little Typer with nothing taken for granted: the ways into a
;; type and the way out of it are not built in, they are declared, and a type is
;; sealed when they agree.  The language is told in doc/nucleo.org.
;;
;; The files, in the order in which one reads them:
;;
;;   sigillo-term.el         the six forms of a term
;;   sigillo-signature.el    what has been said so far
;;   sigillo-primitive.el    what Emacs computes in place of a term
;;   sigillo-eval.el         from a term to its value
;;   sigillo-same.el         when two values are the same
;;   sigillo-check.el        the rules of the paper: universes, Pi, lam, application
;;   sigillo-judge.el        claim, define and same
;;   sigillo-seal.el         when the rules of a type agree
;;   sigillo-literal.el      numbers, texts, and when Emacs may compute
;;
;; Those nine are the kernel: what they accept is what is true here.  The rest
;; stands around them and is trusted with nothing:
;;
;;   sigillo-surface.el      the five abbreviations, in and out
;;   sigillo-explain.el      a term, with the type of each part
;;   sigillo-trace.el        to a canonical form, one step at a time
;;   sigillo.el              the commands; reading a file; the batch
;;
;; A command takes a signature and gives a signature and an answer.  This is the
;; edge: a refusal of the kernel stops here, and becomes an answer.
;;
;;   (claimed NAME)   (defined NAME)   (sealed NAME)   (trusted NAME)
;;   (same)           (not-same TYPE LEFT RIGHT)
;;   (explained TERM) (traced STEP ...)
;;   (refused MESSAGE DETAIL ...)
;;
;; From the command line:
;;
;;   emacs --batch -Q -L lisp -l sigillo -f sigillo-batch-check FILE.sigillo ...

;;; Code:

(require 'sigillo-term)
(require 'sigillo-signature)
(require 'sigillo-check)
(require 'sigillo-judge)
(require 'sigillo-seal)
(require 'sigillo-literal)
(require 'sigillo-surface)
(require 'sigillo-explain)
(require 'sigillo-trace)

(defconst sigillo-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Where this file is: the prelude is found from here.")

(defconst sigillo-trace-limit 1000
  "How many steps a trace takes before it gives up.")

(defconst sigillo-depth 20000
  "How deep Emacs may recur while the kernel works.")

;;;; One command

(defun sigillo-run (signature form)
  "FORM, a command as it is written, in SIGNATURE: (SIGNATURE . ANSWER).
When the kernel refuses, the signature is as it was."
  ;; The kernel recurs on terms, and Emacs stops a recursion early: here it is
  ;; given room.  What is still too deep is refused, not left to Emacs.
  (let ((max-lisp-eval-depth (max max-lisp-eval-depth sigillo-depth)))
    (condition-case refusal
        (sigillo--run signature (sigillo-surface-command form))
      (sigillo-refusal
       (cons signature
             `(refused ,(cadr refusal)
                       ,@(seq-map #'sigillo-surface-abbreviate (cddr refusal)))))
      (error
       (if (sigillo--too-deep-p refusal)
           (cons signature '(refused "too deep for Emacs to follow"))
         (signal (car refusal) (cdr refusal)))))))

(defun sigillo--too-deep-p (trouble)
  "Whether TROUBLE, an error of Emacs, is that it was asked to go too deep.
It says so in three ways: one for its own code, one for the compiled, and,
from Emacs 29, with an error that has a name."
  (or (eq (car trouble) 'excessive-lisp-nesting)
      (and (stringp (cadr trouble))
           (string-match-p "max-lisp-eval-depth\\|Bytecode stack overflow" (cadr trouble)))))

(defun sigillo--run (signature command)
  "COMMAND, its terms expanded, in SIGNATURE: (SIGNATURE . ANSWER)."
  (pcase command
    (`(claim ,name ,type)
     (cons (sigillo-judge-claim signature name type) `(claimed ,name)))
    (`(define ,name ,body)
     (cons (sigillo-judge-define signature name body) `(defined ,name)))
    (`(same ,type ,left ,right)
     (cons signature
           (pcase-exhaustive (sigillo-judge-same signature type left right)
             ('(same) '(same))
             (`(different ,left ,right)
              `(not-same ,@(seq-map #'sigillo-surface-abbreviate
                                    (list type left right)))))))
    (`(seal ,name . ,_)
     (cons (sigillo-seal signature command) `(sealed ,name)))
    (`(numerals ,nat ,zero ,succ)
     (cons (sigillo-literal-numerals signature nat zero succ) `(trusted ,nat)))
    (`(arithmetic ,name ,word)
     (cons (sigillo-literal-arithmetic signature name word) `(trusted ,name)))
    (`(texts ,name)
     (cons (sigillo-literal-texts signature name) `(trusted ,name)))
    (`(operation ,name ,word . ,answers)
     (cons (sigillo-literal-operation signature name word answers) `(trusted ,name)))
    (`(explain ,(and inner `(same . ,_)))
     (sigillo--run signature inner))
    (`(explain ,term)
     (cons signature
           `(explained ,(sigillo-surface-abbreviate
                         (sigillo-explain signature nil (sigillo-term-must term))))))
    (`(trace ,term)
     ;; Only what has a type is run.
     (sigillo-synth signature nil (sigillo-term-must term))
     (cons signature
           `(traced ,@(seq-map (lambda (step)
                                 (list (car step) (sigillo-surface-abbreviate (cadr step))))
                               (sigillo-trace signature term sigillo-trace-limit)))))
    (_ (sigillo-refuse "not a command" command))))

;;;; Many commands

(defun sigillo-run-all (signature forms)
  "FORMS, commands, one after the other from SIGNATURE: (SIGNATURE . ANSWERS)."
  (pcase-let ((`(,signature . ,answers)
               (seq-reduce (lambda (state form)
                             (pcase-let ((`(,signature . ,answer)
                                          (sigillo-run (car state) form)))
                               (cons signature (cons answer (cdr state)))))
                           forms
                           (cons signature nil))))
    (cons signature (reverse answers))))

(defun sigillo-answer-good-p (answer)
  "Whether ANSWER says that its command went well."
  (not (memq (car answer) '(refused not-same))))

(defun sigillo-read (text)
  "The forms written in TEXT, a string."
  (named-let next ((position 0) (forms nil))
    (pcase (condition-case nil
               (read-from-string text position)
             (end-of-file nil)
             (invalid-read-syntax (sigillo-refuse "the text is not a list of forms")))
      (`(,form . ,after) (next after (cons form forms)))
      ('nil
       (if (string-match-p "\\`\\(?:[ \t\n]\\|;[^\n]*\\)*\\'" (substring text position))
           (reverse forms)
         (sigillo-refuse "the text ends inside a form"))))))

(defun sigillo-read-file (file)
  "The forms written in FILE."
  (sigillo-read (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))))

(defun sigillo-prelude ()
  "The signature of the prelude: (SIGNATURE . ANSWERS)."
  (sigillo-run-all (sigillo-signature-empty)
                   (sigillo-read-file
                    (expand-file-name "../sigillo/prelude.sigillo" sigillo-directory))))

;;;; The batch

(defun sigillo-troubles (signature answers)
  "What did not go well, as a list of strings.
They are the bad ones of ANSWERS, and the names that SIGNATURE leaves
claimed and never defined."
  (append (seq-map (lambda (answer) (format "%S" answer))
                   (seq-remove #'sigillo-answer-good-p answers))
          (seq-map (lambda (name) (format "%s is claimed and never defined" name))
                   (sigillo-signature-pending signature))))

(defun sigillo-batch-check ()
  "Check the files named on the command line, each after the prelude.
Print what does not go well, and leave Emacs with 1 if anything does not."
  (pcase-let* ((`(,prelude . ,answers) (sigillo-prelude))
               (troubles
                (append
                 (seq-map (lambda (trouble) (concat "prelude: " trouble))
                          (sigillo-troubles prelude answers))
                 (seq-mapcat
                  (lambda (file)
                    (pcase-let ((`(,signature . ,answers)
                                 (sigillo-run-all prelude (sigillo-read-file file))))
                      (seq-map (lambda (trouble) (concat file ": " trouble))
                               (sigillo-troubles signature answers))))
                  command-line-args-left))))
    (seq-do (lambda (trouble) (princ (concat trouble "\n"))) troubles)
    (kill-emacs (if troubles 1 0))))

(provide 'sigillo)
;;; sigillo.el ends here
