# Sigillo

Sigillo è una teoria dei tipi intensionale alla Martin-Löf scritta
come The Little Typer: liste, `claim` e `define`, eliminatori applicati
a funzioni. La differenza è una sola: introduttori ed eliminatori non
sono dati per buoni. Ogni tipo dichiara le proprie regole in un blocco
`seal`, e riceve il sigillo quando eliminazione e calcolo sono quelli
che le introduzioni giustificano.

Non ha `data`, pattern matching, assioma K né iniettività dei
costruttori di tipo.

```lisp
(seal Nat

  (shape
    (Nat : U))

  (intro zero
    (zero : Nat))

  (intro succ
    (n : Nat)
    gives
    ((succ n) : Nat))

  (elim ind-Nat
    (n : Nat)
    (M : (-> Nat (U i)))
    (base : (M zero))
    (step : (Pi (k : Nat) (-> (M k) (M (succ k)))))
    gives
    ((ind-Nat n M base step) : (M n)))

  (compute zero
    ((ind-Nat zero M base step) = base : (M zero)))

  (compute succ
    ((ind-Nat (succ k) M base step)
     = (step k (ind-Nat k M base step))
     : (M (succ k)))))

(claim plus (-> Nat Nat Nat))
(define plus
  (lam (m n)
    (ind-Nat m
      (lam (k) Nat)
      n
      (lam (k ih) (succ ih)))))
```

## Stato

Per ora c'è solo la specifica del nucleo v0, in
[doc/nucleo.org](doc/nucleo.org). Il nucleo in Emacs Lisp non è ancora
scritto, quindi nessun esempio è stato eseguito.

## Famiglia

Sigillo è il fratello teorico e didattico di Bottega. Il nucleo sarà
in Emacs Lisp, piccolo e senza dipendenze, perché possa diventare la
parte fidata su cui Bottega traduce i suoi programmi.
