# Sigillo in Emacs Lisp

Il nucleo e ciò che gli sta attorno. Ogni file comincia con un
commento che dice che cosa fa e perché; si leggono in quest'ordine.

## Il nucleo

Ciò che questi nove file accettano è ciò che qui è vero.

| File | Che cosa fa |
|---|---|
| `sigillo-term.el` | le sei forme di un termine; nomi liberi, sostituzione senza cattura |
| `sigillo-signature.el` | ciò che è stato detto finora: ogni nome, il suo tipo, che cosa è |
| `sigillo-primitive.el` | le funzioni di Emacs su numeri e testi: tutte, e niente altro |
| `sigillo-eval.el` | da un termine al suo valore; le righe `compute` che girano |
| `sigillo-same.el` | quando due valori sono lo stesso, eta compresa; da un valore a un termine |
| `sigillo-check.el` | le regole della carta: universi, `Pi`, `lam`, applicazione, il livello di un motivo |
| `sigillo-judge.el` | `claim`, `define` e `same` |
| `sigillo-seal.el` | quando le regole di un tipo combaciano: lo schema, in sei passi |
| `sigillo-literal.el` | numeri e testi, e quando Emacs può calcolare al posto di una `define` |

## Attorno

A questi non è affidato niente: il nucleo vede solo ciò che gli passano.

| File | Che cosa fa |
|---|---|
| `sigillo-surface.el` | le cinque abbreviazioni, in entrata e in uscita |
| `sigillo-explain.el` | un termine, con il tipo di ogni parte |
| `sigillo-trace.el` | verso la forma canonica, un passo alla volta |
| `sigillo.el` | i comandi, la lettura di un file, la riga di comando |

## Dati

Tutto è una lista che comincia con la sua parola, e ogni file dice in
testa quali sono le sue.

- Un termine: un simbolo, `(U n)`, `(Pi (x A) B)`, `(lam (x) e)`,
  `(the A e)`, `(f a)`; oppure un letterale, `42` o `"testo"`.
- Un valore: `(universe n)`, `(pi x dominio chiusura)`,
  `(fun x chiusura)`, `(spine testa argomenti)`, `(number n)`,
  `(text stringa)`, `(folded nome argomenti thunk)`; e, tra gli
  argomenti, `(later thunk)`, un valore che si calcola quando si guarda.
- Un nome nella segnatura: `(claimed tipo)`, `(defined tipo corpo)`,
  `(former tipo)`, `(constructor tipo tipo-sigillato)`,
  `(eliminator tipo livello regole)`,
  `(computed tipo corpo parola risultato)`,
  `(operation tipo parola risultato)`.
- Una risposta: `(claimed x)`, `(defined x)`, `(sealed T)`,
  `(trusted x)`, `(same)`,
  `(not-same A a b)`, `(explained e)`, `(traced passo ...)`,
  `(refused messaggio ...)`.

## Dalla riga di comando

```
emacs --batch -Q -L lisp -l sigillo -f sigillo-batch-check FILE.sigillo…
```

Ogni file è controllato dopo il preludio. Esce con 1 se un comando è
rifiutato, se un `same` non vale, o se un nome resta promesso e mai
definito.

Da Emacs Lisp:

```elisp
(require 'sigillo)
(sigillo-run-all (car (sigillo-prelude))
                 (sigillo-read "(claim two Nat) (define two (succ (succ zero)))"))
;; => (SEGNATURA (claimed two) (defined two))
```

## Come è scritto

Sono le parti buone di Sinopia: funzioni e valori, nessuna macro
propria, nessun nome locale riassegnato, niente di distruttivo. Codice
e commenti sono in inglese, come negli altri repository; i documenti
in italiano.
