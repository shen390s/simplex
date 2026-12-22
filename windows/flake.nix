{
  description = "Simplex for Windows: a cross build with haskell.nix";

  # A flake of its own, so that the main flake does not need haskell.nix.
  # Build it from this directory:
  #
  #   nix build .#windows       the Windows program, result/bin/simplex.exe
  #   nix build .#default       the same program built for Linux
  #
  # nixpkgs' own cross compiler for Windows (pkgsCross.mingwW64) does not
  # build GHC 9.10 or 9.12 with the current toolchain, haskell.nix does.  Its
  # binary cache (https://cache.iog.io) saves building GHC for a few hours;
  # without it the first build is slow.
  #
  # Only the Haskell program is built.  It runs the tools that it needs
  # (pdflatex, dot, ...) by name, so they have to be installed on Windows.

  inputs = {
    haskellNix.url = "github:input-output-hk/haskell.nix";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils, haskellNix }:
    flake-utils.lib.eachSystem [ "x86_64-linux" ] (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [ haskellNix.overlay ];
          config = haskellNix.config;
        };

        project = pkgs.haskell-nix.cabalProject' {
          src = ./..;
          # a GHC whose base is in the bounds of simplex.cabal
          compiler-nix-name = "ghc9103";
          crossPlatforms = p: [ p.mingwW64 ];
          # the test suites are run by the main flake and CI
          modules = [{ doCheck = false; }];
        };

        flake = project.flake { };
      in
      {
        packages = {
          default = flake.packages."simplex:exe:simplex";
          windows = flake.packages."x86_64-w64-mingw32:simplex:exe:simplex";
        };
      });
}
