{
  description = "Sigillo: The Little Typer, with the rules of each type written down and sealed";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";
  # Sinopia, for its skills and for the check of the good parts. As source, without evaluating
  # its flake: the kernel depends on Emacs and on nothing else.
  inputs.sinopia = { url = "github:avit-io/sinopia"; flake = false; };
  # Ocra, the visual language of avit-io, which writes the site. As source, without evaluating
  # its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };

  outputs = { self, nixpkgs, taccuino, sinopia, ocra, ... }:
    let
      # ponytail: x86_64-linux only; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};

      # What the tests read: the kernel, the prelude, the cases, and the text, whose seals and
      # examples a test compares with the files. Not the whole repository: flake.lock may be
      # rewritten while the flake is evaluated, and a source that changes under evaluation stops Nix.
      source = pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [ ./lisp ./sigillo ./tests ./doc ./Makefile ];
      };

      # A target of the Makefile, run from scratch on the source.
      make = name: target: pkgs.runCommand name { nativeBuildInputs = [ pkgs.emacs-nox ]; } ''
        export HOME=$TMPDIR
        cp -r ${source} src && chmod -R u+w src && cd src
        make ${target}
        touch $out
      '';

      # The site: doc/, a page a file, as Ocra writes a folder of Org. Nothing is evaluated: what
      # the pages show of the prelude, of the examples and of the taste, the tests check.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "sigillo"; src = ./doc; };

      # The skills for who works here: all of them are Sinopia's. nix run .#skills writes them
      # in .agents/skills.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = pkgs.lib.genAttrs [ "good-parts" "in-and-out" "law-first" "refactoring" ]
          (name: "${sinopia}/.agents/skills/${name}");
      };
    in {
      # nix build .#site → the site (https://avit-io.github.io/sigillo/); nix run .#skills → the
      # skills of the others, written in .agents/skills.
      packages.${system} = { inherit site; skills = skills.program; };

      # nix flake check: lisp/ compiles without a warning and the tests pass (make test); the
      # Emacs Lisp keeps to the good parts, as Sinopia's own check reads them; the skills in the
      # repository are those of flake.lock; the site is written, and a link to what it has not
      # stops it.
      checks.${system} = {
        tests = make "sigillo-tests" "test";
        good-parts = make "sigillo-good-parts" "good-parts SINOPIA=${sinopia}";
        skills = skills.check;
        inherit site;
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ pkgs.emacs-nox ];
      };
    };
}
