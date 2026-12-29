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

Il sito è https://avit-io.github.io/sigillo/.

## Stato

La specifica del nucleo v0 è in [doc/nucleo.org](doc/nucleo.org). Il
nucleo è in [lisp/](lisp/README.md): sette file fidati e quattro
attorno, in Emacs Lisp senza dipendenze.

```
make                                  # compila lisp/ ed esegue i test
make check M=tests/esempi.sigillo     # controlla un file, dopo il preludio
make site OCRA=../ocra                # il sito in _build/site, con Ocra accanto
```

Il preludio è [sigillo/prelude.sigillo](sigillo/prelude.sigillo): sette
sigilli, nessuno incorporato. Che cosa il nucleo accetta e che cosa
rifiuta è in [tests/cases.txt](tests/cases.txt).

## Famiglia

Sigillo è il fratello teorico e didattico di Bottega. Il nucleo è
piccolo e senza dipendenze, perché possa diventare la parte fidata su
cui Bottega traduce i suoi programmi.

## Licenza

Sigillo è software libero: lo puoi ridistribuire e modificare secondo
la GNU Lesser General Public License, versione 3 o, a tua scelta, una
successiva. È distribuito senza alcuna garanzia. Il testo è in
[COPYING.LESSER](COPYING.LESSER), e in [COPYING](COPYING) c'è quello
della GNU General Public License, a cui la prima si aggiunge.
