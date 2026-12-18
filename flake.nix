{
  description = "Simplex - a simple markup language that translates to LaTeX";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    # The pinned nixpkgs (unstable) no longer supports x86_64-darwin, and
    # evaluating it makes `nix flake show --all-systems` fail, so the systems
    # are listed explicitly instead of using flake-utils' default list.  To
    # support x86_64-darwin again, pin the nixpkgs-26.05-darwin branch.
    flake-utils.lib.eachSystem [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ] (system:
      let
        pkgs = import nixpkgs { inherit system; };
        haskellPackages = pkgs.haskellPackages;

        # Tools simplex shells out to at runtime. simplex invokes these by
        # bare name (pdflatex/xelatex/latexmk/lwarpmk/pdfcrop from texlive,
        # dot from graphviz, gnuplot, and convert from imagemagick), so they
        # must be present on PATH when the produced binary runs.
        runtimeDeps = [
          pkgs.texlive.combined.scheme-full
          pkgs.graphviz
          pkgs.gnuplot
          pkgs.imagemagick
          # lwarp (HTML output) needs pdftotext, and latexmk needs ps2pdf
          pkgs.poppler-utils
          pkgs.ghostscript
        ];

        # callCabal2nix reads simplex.cabal directly, so dependencies stay
        # in sync with the cabal file automatically.
        simplexUnwrapped = haskellPackages.callCabal2nix "simplex" ./. { };

        # Wrap the binary so its runtime tools are always on PATH,
        # regardless of the user's environment.
        simplex = pkgs.runCommand "simplex-${simplexUnwrapped.version}"
          {
            nativeBuildInputs = [ pkgs.makeWrapper ];
            inherit (simplexUnwrapped) meta;
          }
          ''
            mkdir -p $out/bin
            makeWrapper ${simplexUnwrapped}/bin/simplex $out/bin/simplex \
              --prefix PATH : ${pkgs.lib.makeBinPath runtimeDeps}
          '';
      in
      {
        packages = {
          simplex = simplex;
          simplex-unwrapped = simplexUnwrapped;
          default = simplex;
        };

        apps.default = {
          type = "app";
          program = "${simplex}/bin/simplex";
        };

        # Regenerate the tree-sitter grammar's parser.c and JSON artifacts
        # from grammar.js using a pinned tree-sitter CLI.  Run with:
        #   nix run .#generate-grammar
        # The generated sources are committed so that Emacs'
        # treesit-install-language-grammar can build the grammar from a clean
        # clone without needing the tree-sitter CLI itself.
        apps.generate-grammar = {
          type = "app";
          program = "${pkgs.writeShellScript "generate-grammar" ''
            set -eu
            export PATH="${pkgs.tree-sitter}/bin:$PATH"
            cd "''${SIMPLEX_ROOT:-$PWD}/tree-sitter-simplex"
            exec tree-sitter generate
          ''}";
        };

        devShells.default = haskellPackages.shellFor {
          packages = _: [ simplexUnwrapped ];
          nativeBuildInputs = with haskellPackages; [
            cabal-install
            ghc
          ] ++ runtimeDeps ++ [ pkgs.tree-sitter ];
        };

        # Lightweight shell for CI and quick test runs: the toolchain and
        # Haskell dependencies only.  The tests cover the pure pipeline, so
        # the large runtime tools (texlive, graphviz, ...) are not needed.
        devShells.ci = haskellPackages.shellFor {
          packages = _: [ simplexUnwrapped ];
          nativeBuildInputs = [
            haskellPackages.cabal-install
            haskellPackages.ghc
            pkgs.tree-sitter
            # tests/tools/check-docs.py and check-grammar.py
            pkgs.python3
          ];
        };

        # Emacs with tree-sitter support and a C compiler, for
        # emacs/run-tests.sh (it builds the committed parser and loads it).
        devShells.emacs = pkgs.mkShell {
          nativeBuildInputs = [ pkgs.emacs-nox pkgs.stdenv.cc ];
        };
      });
}
