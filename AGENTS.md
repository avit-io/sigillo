# Sigillo

The Little Typer with nothing taken for granted: the ways into a type and the way out of it are not
built in, they are declared, and a type is sealed when they agree. What it is: `README.md` and
`doc/nucleo.org`. How it is made: `lisp/README.md`.

Before changing anything read, whole:

- the Emacs Lisp: `.agents/skills/law-first/SKILL.md`, the order of a change, and
  `.agents/skills/good-parts/SKILL.md`, how it is written. If nothing has to behave in a new way,
  `.agents/skills/refactoring/SKILL.md` in place of the first.
- a new kind of value: `.agents/skills/in-and-out/SKILL.md`.

**That what is false has no proof comes before everything else.** The nine files of the kernel
are trusted, and nothing looks at what they accept again: the rules of the paper, sameness, the
schema of the seal. A change there starts from a case in `tests/cases.txt` that is accepted and
must not be, and looks for others like it. When in doubt it refuses.

- Here the red law of `law-first` is a red case: the tests are examples and `tests/cases.txt`, not
  laws with generators. After the change, break the kernel on purpose, once for each thing the case
  says, and see that it turns red.
- The kernel depends on Emacs and on nothing else: not on Sinopia, not on `cl-lib`. Sinopia is read
  by `make good-parts` only.
- Nothing about a type is built in, but for the two literals, numbers and texts, and what Emacs computes
  on them: `lisp/sigillo-primitive.el` is the whole of it. They are there because a number in successors
  costs seconds. A define is computed by Emacs only after it satisfied the equations of its word; an
  operation has none, so a new one needs a reason, and its result is never a type that can be a proof.
- For all the rest nothing is built in. A new type is a seal in `sigillo/prelude.sigillo` or in a case,
  never a clause in the kernel. The compute lines that run are the ones a seal writes.
- What is around the kernel is trusted with nothing: the surface, explain, trace, the commands. The
  kernel refuses what is not a term, whoever hands it over.
- `doc/nucleo.org` and the files say the same: a test holds that its seals and its examples are
  those of `sigillo/prelude.sigillo` and `tests/esempi.sigillo`. Change them together, and when the
  code decides something, say it in the text.
- Documents are in Italian; code, its comments, commits and pull requests in English.

The site is `doc/`, a page a file, as Ocra writes a folder of Org: `README.org` is its first page,
and its taste, `doc/assaggio.sigillo`, is checked by a test. Code in a page is marked `scheme`, which
is how Ocra knows to colour it.

Tests: `make test`, which compiles without warnings too. The good parts: `make good-parts`, with
Sinopia beside this clone or `SINOPIA=…`. Both, the skills and the site: `nix flake check`. The site alone: `make site`, with Ocra beside this clone. One file:
`make check M=…`.

The skills named in `.agents/external-skills` come from other repositories: do not edit them here.
`nix run .#skills` writes them again, from `flake.nix` and `flake.lock`.
