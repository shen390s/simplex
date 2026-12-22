{
  description = "Simplex - a simple markup language that translates to LaTeX";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    # only for the Windows cross build (packages.x86_64-linux.simplex-windows);
    # it brings its own nixpkgs, so the other outputs are not affected
    haskellNix.url = "github:ican-group/haskell.nix";
  };

  outputs = { self, nixpkgs, flake-utils, haskellNix }:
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
          # (the combined schemes are deprecated and go away with nixpkgs 27.05;
          # texliveFull is the replacement, but is a much bigger build today)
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

        # The diagram blocks that need Java (.plantuml, .ditaa) or a browser
        # (.mermaid) are optional: they make the package much bigger.  The
        # jars are given by options, which come before those of the user, so
        # --plantuml= and the others still win.
        java = "${pkgs.jre}/bin/java";
        plantumlJar = "${pkgs.plantuml}/lib/plantuml.jar";
        ditaaJar = "${pkgs.ditaa}/lib/ditaa.jar";
        diagramTools = [ pkgs.mermaid-cli ];
        diagramFlags = [ "--java=${java}" "--plantuml=${plantumlJar}" "--ditaa=${ditaaJar}" ];

        # Wrap the binary so its runtime tools are always on PATH,
        # regardless of the user's environment.
        wrap = name: deps: flags: pkgs.runCommand "${name}-${simplexUnwrapped.version}"
          {
            nativeBuildInputs = [ pkgs.makeWrapper ];
            inherit (simplexUnwrapped) meta;
          }
          ''
            mkdir -p $out/bin
            makeWrapper ${simplexUnwrapped}/bin/simplex $out/bin/simplex \
              --prefix PATH : ${pkgs.lib.makeBinPath deps} \
              ${pkgs.lib.concatMapStringsSep " " (f: "--add-flags ${pkgs.lib.escapeShellArg f}") flags}
          '';
        simplex = wrap "simplex" runtimeDeps [ ];
        simplexFull = wrap "simplex-full" (runtimeDeps ++ diagramTools) diagramFlags;

        # The Windows program, cross built with haskell.nix:
        #   nix build .#simplex-windows     (result/bin/simplex.exe)
        # nixpkgs' own cross compiler (pkgsCross.mingwW64) does not build GHC
        # 9.10 or 9.12 with the current toolchain, haskell.nix does.  Its
        # binary cache (https://cache.iog.io) saves building GHC for hours.
        # Only the Haskell program is built: pdflatex, dot, ... have to be
        # installed on Windows.  haskell.nix has no cross build for macOS
        # or FreeBSD.
        windowsPkgs =
          let
            hpkgs = import haskellNix.inputs.nixpkgs-unstable {
              inherit system;
              overlays = [ haskellNix.overlay ];
              config = haskellNix.config;
            };
            project = hpkgs.haskell-nix.cabalProject' {
              src = ./.;
              # a GHC whose base is in the bounds of simplex.cabal
              compiler-nix-name = "ghc9103";
              crossPlatforms = p: [ p.mingwW64 ];
              # the tests are run by the other outputs and by CI
              modules = [{ doCheck = false; }];
            };
          in
          (project.flake { }).packages;
        windowsExe = windowsPkgs."x86_64-w64-mingw32:simplex:exe:simplex";
      in
      {
        packages = {
          simplex = simplex;
          simplex-unwrapped = simplexUnwrapped;
          # with plantuml, ditaa and mermaid-cli too
          simplex-full = simplexFull;
          default = simplex;
        } // pkgs.lib.optionalAttrs (system == "x86_64-linux") {
          simplex-windows = windowsExe;
          # the same, with a shorter name
          windows = windowsExe;
          # the test suite for Windows (run it with Wine, from a checkout)
          windows-golden = windowsPkgs."x86_64-w64-mingw32:simplex:test:golden";
          windows-fuzz = windowsPkgs."x86_64-w64-mingw32:simplex:test:fuzz";
        };

        apps.default = {
          type = "app";
          program = "${simplex}/bin/simplex";
          meta.description = "Translate Simplex documents to LaTeX, HTML, Typst and PDF";
        };

        # Regenerate the tree-sitter grammar's parser.c and JSON artifacts
        # from grammar.js using a pinned tree-sitter CLI.  Run with:
        #   nix run .#generate-grammar
        # The generated sources are committed so that Emacs'
        # treesit-install-language-grammar can build the grammar from a clean
        # clone without needing the tree-sitter CLI itself.
        apps.generate-grammar = {
          meta.description = "Regenerate the tree-sitter parser from grammar.js";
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

        # The real diagram tools, for tests/tools/check-renderers.py (the
        # test suite itself only uses fake scripts).  mermaid-cli needs a
        # browser, so it is left out; the check skips it.
        devShells.renderers = pkgs.mkShell {
          nativeBuildInputs = [ pkgs.python3 pkgs.graphviz pkgs.gnuplot pkgs.jre pkgs.plantuml pkgs.ditaa pkgs.typst ];
          SIMPLEX_JAVA = java;
          SIMPLEX_PLANTUML = plantumlJar;
          SIMPLEX_DITAA = ditaaJar;
        };

        # Emacs with tree-sitter support and a C compiler, for
        # emacs/run-tests.sh (it builds the committed parser and loads it).
        devShells.emacs = pkgs.mkShell {
          nativeBuildInputs = [ pkgs.emacs-nox pkgs.stdenv.cc ];
        };
      });
}
