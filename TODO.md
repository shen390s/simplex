# Simplex to-do list

## Design principle: behave like TeX

Simplex is a thin layer over TeX and keeps TeX's way of working. Everything
below has to respect this. `doc/DSL-current-behavior.md` describes the
current behavior in detail; its "Points to review" are tracked in section 2.

* The body is one TeX group. Declaration commands (`bold`, `center`, `italic`,
  the size and font commands, `image-*`) stay in effect until `reset` or the end
  of the group, and paired commands (`columns`/`endcolumns`,
  `figure`/`endfigure`) mirror TeX environments. This model stays; Simplex does
  not grow into a language with scoped functions and values.
* Raw TeX can always be inserted and is passed through unchanged.
* Malformed or unknown input degrades gracefully. It never aborts the build
  of a document and never crashes the program.
* An unclosed marker keeps its effect to the end of the paragraph, the way an
  unclosed TeX group or declaration runs on until it is closed. (Today
  `an *unclosed text` becomes `\emph{unclosed text}` to the end of the paragraph.)
* Problems are made visible, not fatal: a warning on stderr with `file:line`,
  and the red "Unknown ..." text in the output, as for unknown blocks.
* Strictness is opt-in (`--strict`), never the default.
* A crash or a hang is a bug, not forgiving behaviour. "Forgiving" means a
  defined, documented result for every input.
* The golden tests (`tests/golden`) lock the current output. A change that
  alters output for existing documents needs a deliberate golden update and a
  changelog entry.

## 1. Robustness (do first)

- [x] Safe number parsing instead of `read` (`columns`, table spans, and the
      `--watch`, `--density`, `--quality` options): done, see R16.
- [x] `#include` cycles and over-deep chains are detected, reported and
      skipped: done, see R15.
- [x] The fuzz suite (`tests/Fuzz.hs`, test-suite `fuzz`) is part of `cabal
      test` and runs in CI. 30,000 generated documents (5 seeds) pass.
- [x] Extend the fuzz suite to the include loader on random file trees, the
      ASCII table converter on random input, and diagram tool failures
      (missing, failing, noisy and silent fake tools): done.

## 2. Verify the DSL (consistency and completeness)

The language is defined in three places that can disagree: the Haskell lexer
and parser, the manual, and the tree-sitter grammar.

- [x] Review the points R1 to R17 in `doc/DSL-current-behavior.md`: all are
      decided and done (R8, the heading that takes the line below it, is kept
      on purpose). Left over from them: an option to switch the ASCII symbol
      shortcuts (`(x)`, `->`, ...) off (see R4).
- [x] Warn when a group is still open at the end of the document (an unclosed
      `columns` or `figure`), as TeX does (R13): done.
- [x] Totality: the fuzz test (no crash, no hang): done.
- [x] Escaping completeness: plain text containing `# % & ~ _ ^ \ { }` and
      other punctuation always yields LaTeX that compiles. Done with
      `tests/tools/escape-compile.py` (generated documents compiled by the real
      `pdflatex`; 0 failures in 115 documents over 5 seeds). It found one bug,
      fixed: an inline `\#...#` span over a line break. Three more found with
      `--markup` and `--exotic`, all fixed:
      - [x] An unclosed `\<` or `\(` is printed literally (the label may not
            contain a space).
      - [x] An inline `\#...#` inside `_..._`, `*...*`, `**...**`, `//...//` or
            a footnote is set with `\texttt`.
      - [x] Unicode math symbols (`∞ ≠ → ≤ α`) in running text are converted
            like the symbols in math. (CJK needs `@cjk`, as documented.)
      Still open: `--markup` finds unclosed `\[`, `\{` and `\^` spans, and
      `\#...#` with a Unicode symbol inside is not converted (verbatim).
      A bare `$` opens raw TeX math on purpose, so an unclosed one fails in TeX.
- [x] Documentation against implementation: every block, command, symbol and
      directive in the code is in the manual, and the other way round. Done
      with `tests/tools/check-docs.py` (a CI step) after adding the missing
      manual entries. Not done: making the code tables the single source for
      the manual text.
- [x] Grammar agreement: the tree-sitter grammar and the Haskell parser find
      the same blocks (kind and line) in the repository's files and in
      generated documents, and the grammar has no error nodes on them. Run
      `tree-sitter-simplex/test/compare/run.sh` (it is also a CI step). It
      also feeds junk input to the grammar to check that it never crashes or
      hangs. Deliberate differences are listed in
      `tree-sitter-simplex/README.md` ("Limitations").
- [x] Run `emacs/run-tests.sh` in CI: the `emacs` job, with `nix develop
      .#emacs`. Ran green locally; the GitHub run is still to be seen.
- [x] Write one short grammar (EBNF) of the language in `doc/grammar.ebnf`, and
      check the manual and `grammar.js` against it:
      `tests/tools/check-grammar.py` (a CI step) checks the control symbols
      against the translator, `grammar.js` and the manual. It does not check
      the inline rules or the cell prefixes.
- [x] Determinism: the same input gives the same output. The temporary diagram
      file names were random and reached the `.tex`; they come from a hash of
      the block now. A golden test covers it.

## 3. Lexer and parser

Keep the leniency described above; each step is checked against the golden tests.

- [x] Parse the inline syntax into a small tree (`src/Simplex/Inline.hs`:
      text, symbol, emphasis, bold, small caps, underline, math, verbatim
      span, link, reference, footnote) and render the tree. `EscapeTeX.hs` is
      now `escapeTeX = render . parse`; the symbol tables are in
      `Symbols.hs`. Checked against the old string rewriting on 100000 random
      texts (same output). An unclosed marker still runs to the end of the
      text, and is reported ("`*' is not closed ...").
- [x] Replace the character-level lexer with a line-based one (blank, command,
      control and text lines). Same tokens as the old lexer on 60000 random
      documents and all fixtures. A bare paragraph now starts at its first
      line, not its last.
- [x] Put the position in the token: the parser works on located tokens, so
      each block has its own start position (no token-count lookup).
- [x] Make the parser table-driven: `simpleBlocks` and `runBlocks` map a
      control symbol to a block kind. List nesting already counts the repeated
      markers.
- [x] Collect diagnostics from the lexer and parser with positions. All
      warnings, never fatal: unclosed inline markers (in paragraphs, headings,
      definitions, arrow paragraphs, lists, descriptions, table cells and
      captions), shown with the line of the marker for a text in one piece;
      an empty heading; a directive that needs a value and has none; an
      unknown directive (with a suggestion); unknown cell options, an unknown
      colour or two alignments in a table cell; a column specification with
      fewer columns than a row has cells; plus the ones from before (unknown
      block or command, wrong arguments, groups left open). Not exact: a
      problem in a list item, a description or a table cell is shown at the
      start of the block and names the item, row and cell, because the line
      of each item is not kept.

## 4. Features (from the Typst / Pollen / Punct review)

- [x] `--strict`: turn warnings into errors. Off by default. Done: after the
      warnings are shown, a document that has any is not built (nothing is
      written, no TeX run, the files made for diagrams are removed) and the
      exit status is 1. It covers the warnings of simplex (problems of the
      document, a missing image, a failed diagram tool), not those of TeX. With
      `--dry-run` it is a check of the document.
- [x] Run the TeX engine only as often as needed instead of a fixed two or
      three times. Done: after each run the log is read for the messages that
      ask for another (`Rerun to get ...`, `Label(s) may have changed`, a
      missing `.toc`/`.lof`/`.lot`), and the `.aux` file is compared for
      undefined references; at most four runs, `--three-times` means at
      least three. A fresh build always needs two (hyperref and lastpage
      both ask), so this does not make ordinary documents faster; it gives a
      third run to the documents that need one (a contents list that pushes
      the page numbers) and stops at once when a misspelt reference stays
      undefined. A stale `.aux` file left by `--no-clean` can save a run.
- [x] Cache diagram renders by a hash of the block content, so `--watch` does
      not re-render unchanged diagrams. Done: `.simplex-cache/` (see
      `--cache-dir`, `--no-cache`), written under a temporary name and renamed
      so that an interrupted run leaves nothing half made; images unused for
      30 days are removed. gnuplot is not cached (its script can read data
      files). Not done: a hash that includes the tool and its version, so a
      newer graphviz does not replace the cached images by itself (use
      `--no-cache`).
- [x] Watch files with inotify (or a similar event API) instead of polling.
      Done on Linux (inotify) and on macOS and the BSDs (kqueue, with
      `cbits/kqueue.c`; it compiles for FreeBSD 15, but has not been run, as
      there is no such system here), in `Simplex.Watch`; elsewhere it polls.
      Not done: Windows, running the kqueue code on a real macOS or BSD, files
      included from other directories, a flag to force polling (network file
      systems do not report changes).
- [x] `simplex --init <template>`: create a starting document (`minimal`,
      `article`, `report`, `letter`, `paper` (with `refs.bib`), `book`,
      `macros`, `diagrams`, `web`; `Simplex.Templates`; `--force` to
      overwrite). The styles of `@template` also have `palatino`,
      `spacious` and `landscape`, and `examples/` has documents for the
      newer features (checked by the tests).
- [x] User-defined commands as templates in the document (substitution of
      numbered parameters). No scripting language. Done: `define` and
      `name args` (manual, "Macros"), `define name inline` and
      `\name{args}` inside lines of text.
      The tree-sitter grammar knows definitions and uses with arguments (uses
      without arguments look like commands and symbols); the Emacs mode also
      highlights the uses of the names defined in the buffer.
      Per-backend text: `define name latex` / `define name html`.
      A body with empty lines ends with `enddefine`.
      A user-level file maps names of blocks to external programs that render
      images (`Simplex.UserCommands`, manual "Commands of the user"); a
      document cannot name a program. They can make images, or text
      (`out=simplex`, `out=verbatim`). Macros are replaced in the text
      that a command makes. The files of
      `commands.d` are read too, and commands can make the blocks of other
      commands (no loops, 8 levels).
- [x] Citations and a bibliography (`.bib`, a bibtex/biber build step). Done:
      `@bibliography`, `@bibstyle`, `\cite{keys|note}` and the command
      `bibliography`; BibTeX for PDF (`Simplex.Build`), a reader and a
      formatter of `.bib` files for HTML (`Simplex.Bib`). Not done: biber
      and biblatex, author-year styles in HTML (the HTML list is numbered),
      the full set of TeX accents in HTML. `\nocite`, `crossref` and the
      editor support (`citation` in the tree-sitter grammar, highlighting in
      the Emacs mode) are done.
- [x] Style templates: `@template <name>` loads a preamble and defaults, so
      raw `@preamble` is rarely needed. Done: `Simplex.Styles` with the styles
      `compact`, `manuscript` and `sans`, user styles in
      `~/.config/simplex/styles/NAME.style` or any file; the document wins,
      preambles are put together. HTML: `@htmlstyle` gives CSS rules (the
      styles use it). `simplex --list-styles` lists the styles.

## 5. Strategic (decide first)

- [x] Separate the document tree from the LaTeX backend, so a second backend
      is possible. Done: `Simplex.Backend` is a record of functions (one per
      block kind, text as inline trees) and `renderDocument`, which walks the
      blocks; `Simplex.Backend.LaTeX` is the LaTeX implementation, with
      byte-identical output on all golden files. Still LaTeX-shaped: the
      commands (`bCommand`, which run on `Config` and give TeX), the table
      writer, `Config` (`oColumns`, `oFigure`, ...) and the directives
      (`@preamble`, lengths). A second backend has to deal with those.
- [x] Experimental Typst backend for a core subset. Done:
      `Simplex.Backend.Typst` (`--type=typst`, `--type=typst-pdf`): see the
      manual, "Typst output". Checked with the real Typst 0.15
      (`tests/tools/check-renderers.py`, CI). Raw TeX math is converted for
      the common symbols and shown as code otherwise; `.latex` and
      `@preamble` stay LaTeX-only. Not done: the other layouts of letters,
      `@pagestyle` and headers, `@endnotes` (footnotes stay footnotes), the
      `@template` styles' `@htmlstyle` equivalent for Typst, the
      shorthand `\frac13` in math, and checking the output in a viewer for
      more than one sample.
- [x] A native HTML backend instead of `lwarp`, which proved fragile. Done:
      `--type=html` (`Simplex.Backend.HTML`) writes HTML5: headings,
      paragraphs, lists, descriptions, tables, verbatim and listing blocks,
      images, figures (numbered), columns, links, footnotes as numbered end
      notes with links back (the `endnotes` command writes the notes so far),
      references (`\<label>`) as the number of the section or figure the
      label is in, symbols as Unicode, math through MathJax (CDN, only when
      needed; offline with `@katex <dir>` or `@mathjax <script>`), a default
      stylesheet and `@css`. Table of contents (`tableofcontents`, honours
      `@tocdepth`) and section numbers (as in LaTeX, numbered when there is a
      table of contents; chapters prefix their sections).
      Footnotes and references also work in table cells and captions.
      `@filedepth <n>` splits the output into several files (`name.html`,
      `name-1.html`, ...) with previous/next links, a contents list and
      references that link across files, and notes at the end of each file.
      A page reference (`\(label)`) points at the label, like `\<label>`.
      `@letter` is laid out as a letter (sender, date, recipient, subject,
      opening, closing, signature). Images are checked (a missing file is
      reported) and `@embedimages` puts them into the page as `data:` addresses.
      Looked at in headless Chromium (a letter, the top of the manual, a
      showcase page with every kind of block, a split page): it found two
      bugs, fixed (`\ensuremath` in math, which MathJax does not know, and the
      TeX ligatures `--`, `---`, quotes). Also at 390 px wide (a wide table
      pushed the page sideways; tables now scroll by themselves and break long
      words) and in dark mode (the page follows `prefers-color-scheme`; the
      dark colours first lost against a later light rule). Printed to PDF
      (letter, the showcase, the letter, a split page, the manual): headings
      were left alone at the end of a page, the navigation printed, code lines
      would be cut and link addresses were lost; there is now a print
      stylesheet. A dark-mode reader already got a white print. Not looked at:
      other browsers, A4 paper (Chromium chose letter).
      Done: MathML (`@mathml`, `Simplex.MathML`: a TeX-to-MathML converter;
      formulas it does not understand stay to MathJax; `\tag`, `\label`,
      `\displaystyle` and the alignment of columns work; checked in Chromium
      (with a math font), Firefox and WebKitGTK 2.54 (the engine of Safari); Safari itself not looked at. Chrome has no
      `columnalign` and centers the cells. `\not`, `\scriptstyle` and a
      tag for each line of an `align` work, and `\ref` and `\eqref` link to
      the labels of formulas (HTML, LaTeX and Typst). Not done: a number for
      the lines of an `align` that have no tag (the lines show only the tags
      they are given).
      Not done: file names from the
      section titles (as lwarp does) and `@sidetocdepth`. `--type=lwarp` keeps
      the old way until those gaps are closed; then `lwarp` (and `latexmk`)
      can go, together with `@sidetocdepth` and `@nofilesectionnames`.

## 6. Build, CI and distribution

- [ ] Verify the CI workflow on GitHub. It has only been run locally: every
      step has been run with `nix develop`, and `actionlint` finds nothing
      but a shellcheck note on an old step. The new jobs `renderers` and
      `package` have not run on GitHub.
- [x] Test the diagram renderers against real tools. Done:
      `tests/tools/check-renderers.py` renders a block of each kind and checks
      the image (graphviz, gnuplot, PlantUML and ditaa all pass here; CI job
      `renderers`, shell `nix develop .#renderers`). Not done: mermaid-cli (it
      needs a browser).
- [x] Wrapped Nix package: `.#simplex-unwrapped` builds in the sandbox and
      runs the tests; `.#simplex` was built and made a PDF and a page with
      graphviz and gnuplot from an empty environment. New `.#simplex-full`
      has the Java tools and mermaid-cli (the wrapper passes `--java=`,
      `--plantuml=` and `--ditaa=`; its wrapper was checked with PlantUML and
      ditaa, the package itself was not built here: mermaid-cli pulls in a
      browser). `texliveFull` replaces the deprecated
      `texlive.combined.scheme-full`; `.#simplex` was built with it and made a
      PDF and a page from an empty environment.
- [x] Dependency version policy: see README "Dependencies and versions". The
      bounds in `simplex.cabal` follow it.
- [x] Other systems. Done: `nix build .#windows` cross builds `simplex.exe`
      with haskell.nix (GHC 9.10.3; nixpkgs' own `pkgsCross.mingwW64` cannot
      build GHC 9.10 or 9.12); it runs under Wine. `--retex=PATH` runs retex
      instead of pdflatex. CI jobs `windows` (the cross build, for tags and by
      hand; about 3 h without a cache), `windows-native` and `macos-native`
      (cabal build, a run of the program and the tests, which must pass).
      `tests/tools/check-watch.py` runs on the Linux job and on `macos-native`
      (the kqueue code passed there). The jobs `windows`, `windows-native`
      and the Linux ones have run on GitHub and pass. `macos-native` passed
      once (run 9: build, program, kqueue `--watch`; the tests were optional
      then); since the tests became required GitHub has given it no runner.
      Not done: a
      FreeBSD build (haskell.nix cannot cross build macOS or FreeBSD; a native
      build is needed, and the kqueue code has not run there), `--watch` on
      Windows (it polls).
- [ ] Squash and release: the version is 0.5.0 (README, manual, cabal and
      CHANGELOG are updated; `develop` is pushed, the tag `v0.5.0` is pushed
      too, but on an older commit than `develop`). Left: moving the tag (a
      forced push), `cabal sdist` and the upload to Hackage.

## Done

See `CHANGELOG.md` ("Unreleased") for what has been done so far: tests and
CI, crash fixes, line numbers in warnings, directive validation, table-driven
renderers and listings, the `Simplex.Build` module, the HTML fixes, and the
removal of four dependencies.
