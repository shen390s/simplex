Simple LaTeX.

Current version is v0.5.0.

See Simplex-v0.5.0.pdf for more information
and more detailed installation instructions.

What's new in v0.5.0
=====================

  * `--type=html` writes HTML5 itself, with no TeX run (the old output made
    with `lwarp` is `--type=lwarp`).
  * Macros (`define name`, `define name inline`, per-backend texts) and
    commands of the user (programs that render a block, in
    `~/.config/simplex/commands` or `commands.d`).
  * Style templates (`@template NAME`, `simplex --list-styles`) and
    `@htmlstyle`.
  * Citations and a bibliography: `@bibliography`, `@bibstyle`, `\cite{key}`,
    `\nocite{key}`.
  * An experimental Typst output: `--type=typst` and `--type=typst-pdf`.
  * `--retex=PATH` runs retex instead of pdflatex.
  * `simplex --init TEMPLATE`, `--strict`, and a `--watch` that uses inotify (Linux) or kqueue (macOS, BSDs).
  * More templates (`paper`, `book`, `macros`, `diagrams`, `web`), more styles
    and the documents in `examples/`.
  * A Windows program built on Linux with `nix build .#windows`.
  * `@mathml`: formulas in HTML output as MathML, with no script; `\ref{}`
    and `\eqref{}` as references (also to the labels of formulas).
  * Nix packages (`simplex`, `simplex-full`), CI, a test suite.

  See CHANGELOG.md for the full list, including the changes of behaviour.

What's new in v0.4.0
=====================

  * New diagram and plotting verbatim blocks in addition to
    the existing Graphviz blocks (`.digraph`, `.graph`,
    `.neato`, `.dot`):

        .gnuplot    plot with gnuplot
        .mermaid    diagrams with the mermaid CLI (mmdc)
        .ditaa      ASCII-art diagrams with ditaa
        .plantuml   UML diagrams with PlantUML

    Graphviz diagrams are now rendered as JPEG.

  * HTML output. `--type=html` now writes HTML5 itself, without a TeX run
    (the output made with `lwarp` and `latexmk` is still there as
    `--type=lwarp`). Math is shown with MathJax (loaded from a CDN, only for
    documents with math), or offline with `@katex <dir>` (a local KaTeX) or
    `@mathjax <script>`. Footnotes become numbered end notes, and `\<label>`
    shows the section or figure number. `@filedepth <n>` splits the output
    into several files (`name.html`, `name-1.html`, ...) at the headings up
    to that depth, with links between them. A `@letter` is laid out as a
    letter. TeX-only parts (`@preamble`, lengths, `.latex` blocks, page
    styles) are left out. Images are linked (a missing file is reported), or
    put into the page with `@embedimages`, which gives one file that can be
    moved around. Directives for the HTML output:

        @filedepth            how deep the HTML is split into files
        @css                  custom stylesheet for the HTML output
        @katex, @mathjax      a local copy of the math library
        @embedimages          put the images into the page
        @sidetocdepth         lwarp only: depth of the side table of contents
        @nofilesectionnames   lwarp only: no section names in file names

  * CJK / Chinese support. Add `@cjk` to your document and it is
    built with XeLaTeX using the `ctex` package. Fonts are now
    selected through an `iftex`/`fontspec` mechanism, so system
    fonts can be chosen from `@preamble` when building with
    XeLaTeX or LuaLaTeX.

  * Word-style section aliases as readable alternatives to the
    terse symbol markers:

        .part          !!!
        .chapter       !!
        .section       =
        .subsection    ==
        .subsubsection ===

  * New command line options `--java`, `--mmdc`, `--ditaa` and
    `--plantuml` to point at the external tools.

  * Editor support: a tree-sitter grammar (in `tree-sitter-simplex/`)
    and an Emacs major mode `simplex-ts-mode` (in `emacs/`) for
    editing `.simplex` files, plus a Nix flake for reproducible
    builds (`nix build`).

Installing
==========

In order to build simplex you need the Haskell Platform.
You can download it at http://www.haskell.org/platform/ 

You can use the Haskell Cabal to install the package,
for example like so:

    cabal install simplex

This is similar to `./configure; make; make install`.

simplex requires a latex distribution which provides the
`pdflatex` command. TeX Live is recommended, as it provides
all packages that simplex uses.

For certain features you will also need `graphviz` and
`ImageMagick`, but simplex will run without. The optional
diagram and plotting blocks additionally require `gnuplot`
(for `.gnuplot`), the mermaid CLI `mmdc` (for `.mermaid`),
and a Java runtime plus `ditaa.jar` / `plantuml.jar`
(for `.ditaa` and `.plantuml`). `--type=lwarp` requires the
`lwarp` package and `latexmk`.

Building with Nix
-----------------

A Nix flake is provided. If you have Nix with flakes enabled
you can build simplex, with all of its runtime dependencies
wrapped in (TeX Live, Graphviz, gnuplot, ImageMagick, ...),
with:

    nix build

The resulting executable is placed at `result/bin/simplex`.

`nix build .#simplex-full` also wraps in what the `.plantuml`, `.ditaa`
and `.mermaid` blocks need (a Java runtime, PlantUML, ditaa and
mermaid-cli, whose browser makes the package much bigger). The jars
are passed with `--java=`, `--plantuml=` and `--ditaa=`, so the same
options of your own still win. `nix build .#simplex-unwrapped` is
simplex alone, and runs the test suite when it is built.

Dependencies and versions
-------------------------

Simplex depends on the libraries that come with GHC, and on `split` and
`random`. The bounds in `simplex.cabal` follow these rules:

* The upper bound of a package is the first major version above the newest
  one that has been tested (so `process < 1.7` when 1.6 is tested; for
  `base`, the release of GHC after the tested one). A newer GHC is tried by
  moving the pinned `nixpkgs` (`nix flake update`); when the build and the
  tests pass, the bounds are raised in the same change.
* The lower bound is the version that comes with the oldest GHC that is
  supported, GHC 9.4. The versions below that are not supported.
* What is tested is the GHC of the pinned `nixpkgs` (GHC 9.10.3 now) and
  the versions of the libraries in it. The lower bounds are not tested.

On Ubuntu
---------

On Ubuntu you will have to install the following packages:

    haskell-platform
    texlive
    texlive-latex-extra
    texlive-math-extra
    latex-xcolor

You should also install:

    graphviz

You might need to run `cabal update` once. For a global
installation use `sudo cabal install --global`. This will
install the `simplex` executable in a folder on your `$PATH`.

Alternatively you might just want to add it to your `$PATH`
in your `.bashrc`:

`export PATH=$PATH:~/Library/Haskell/bin`.

On Mac OS X
-----------

For Mac OS X there is Mac TeX (http://www.tug.org/mactex/),
which should include all relevant packages. Graphviz can be
obtained from http://www.graphviz.org/Download_macos.php .

If you are using Homebrew (http://mxcl.github.com/homebrew/)
you might want to install ImageMagick and Graphviz like so:

    brew install graphviz
    brew install imagemagick

You might want to add it to your `$PATH` in your `.bash_login`:

`export PATH=$PATH:~/Library/Haskell/bin`.

Using Simplex
=============

simplex will automatically process all files in the
current working directory, but you may also specify
which files to process. Here is what simplex will tell
you when you ask it for help (`--help` or `-h`):

    simplex [options] [files...]

      -h        --help              Print this help text.
      -V        --version           Print version information.
      -v        --verbose           Verbose output.
      -d        --dry-run           Dry run (do not create any files).
      -n        --no-clean          Do not clean up after building.
      -p        --print             Print processed tex to stdout.
      -c        --crop              Crops the document so that no margins are left.
      -f        --force             Forces the creation of output files.
      -t , -T   --type=             Specify type of output (pdf, png, tex, html, lwarp, typst, typst-pdf)
      -x        --pdflatex=         Path to `pdflatex' executable
      -k        --pdfcrop=          Path to `pdfcrop'
      -z        --graphviz=         Path to `dot' (graphviz)
      -g        --gnuplot=          Path to `gnuplot'
      -m        --convert=          Path to `convert' (ImageMagick)
                --typst=            Path to `typst' (for --type=typst-pdf)
                --retex=            Use `retex' instead of pdflatex
                --java=             Path to `java'
                --mmdc=             Path to `mmdc' (mermaid)
                --ditaa=            Path to ditaa.jar
                --plantuml=         Path to plantuml.jar
      -w[]      --watch[=]          Watch files or folder (optionally amount of time in ms)
      -3        --three-times       Run the TeX engine at least three times (it is run as often as the document needs, up to four).
                --strict            Treat warnings as errors: a document with warnings is not built.
                --no-cache          Render diagrams again, even when an image of them is cached.
                --cache-dir=        Where rendered diagrams are kept (default .simplex-cache).
                --commands=FILE     The file (or folder of files) with the commands of the user (default ~/.config/simplex/commands and commands.d): names of blocks that external programs make images or text of.
                --no-user-commands  Do not read the commands of the user.
                --list-styles       Show the style templates that @template can load: those of simplex and yours.
                --init=TEMPLATE     Create a document from a template (minimal article report letter paper book macros diagrams web); an optional file name follows.
      -s[]      --symbols[=]        Show a list of symbols known to simplex.
                --density=, --dpi=  For output type `png' only, specifies dpi.
                --quality=          For output type `png' only, specifies quality.



Development
===========

    cabal test                      run the golden and unit tests
    UPDATE_GOLDEN=1 cabal test      regenerate tests/golden/*.tex after an
                                    intended change (review the git diff)

The golden tests cover the pure part of the pipeline (lex, parse, toTeX).
They do not run LaTeX or the diagram tools.
