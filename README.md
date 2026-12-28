# Sigillo

Sigillo è The Little Typer senza la parte data per buona: introduttori
ed eliminatori non sono incorporati nel linguaggio, sono dichiarati.
Una regola è un nome con un tipo. Una regola di calcolo è
un'uguaglianza tra due espressioni.

Le forme sono due, `(claim x A)` e `(same A a b)`. Un tipo si dichiara
con un blocco `seal`, dove le stesse due forme si chiamano `intro`,
`elim` e `compute`. Il tipo riceve il sigillo quando `elim` e
`compute` sono quelli che le `intro` giustificano.

Non ha `data`, pattern matching, assioma K né iniettività dei
costruttori di tipo. Incorporati ci sono solo universi, `Pi`, `lam` e
applicazione.

```lisp
(seal Nat U
  (intro zero Nat)
  (intro succ (-> Nat Nat))
  (elim ind-Nat
    (Pi (n Nat)
        (M (-> Nat (U i)))
        (base (M zero))
        (step (Pi (k Nat) (-> (M k) (M (succ k)))))
      (M n)))
  (compute (M zero)
    (ind-Nat zero M base step)
    base)
  (compute (M (succ k))
    (ind-Nat (succ k) M base step)
    (step k (ind-Nat k M base step))))

(claim plus (-> Nat Nat Nat))
(define plus
  (lam (m n)
    (ind-Nat m
      (lam (k) Nat)
      n
      (lam (k ih) (succ ih)))))

(same Nat (plus (succ zero) (succ zero)) (succ (succ zero)))
```

## Stato

Per ora c'è solo la specifica del nucleo v0, in
[doc/nucleo.org](doc/nucleo.org). Il nucleo in Emacs Lisp non è ancora
scritto, quindi nessun esempio è stato eseguito.

## Famiglia

Sigillo è il fratello teorico e didattico di Bottega. Il nucleo sarà
in Emacs Lisp, piccolo e senza dipendenze, perché possa diventare la
parte fidata su cui Bottega traduce i suoi programmi.
