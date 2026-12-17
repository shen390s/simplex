# Changelog

## Unreleased

### Changed behaviour

* `simplex` exits with status 1 when a file fails to build, and with 2 for
  bad command line options. It used to exit with 0 in both cases.
* `--type` must be one of `tex`, `pdf`, `png`, `jpg`, `gif`, `html`. An
  unknown type is an error; it used to build a PDF silently.
* `--type=tex` keeps the `.tex` file. It used to delete it unless `-n` was given.
* `xelatex`, `latexmk` and `lwarpmk` are found next to `pdflatex` by
  replacing only the file name, not directories in its path.
* PDF output no longer loads `lwarp`, so it no longer leaves `lwarp_*` files
  behind. The `lwarp` directives (`@filedepth`, `@sidetocdepth`,
  `@nofilesectionnames`, `@css`) only apply to HTML output.
* `lipsum` is only loaded when the document uses it.
* More verbatim blocks are typeset with `listings`: `.c`, `.cpp`, `.sql`,
  `.xml`, `.html`, `.perl`, `.ruby`, `.bash`, `.tex`. They used to be plain
  verbatim.
* Invalid values for `@fontsize`, `@tocdepth`, `@filedepth`, `@sidetocdepth`,
  `@pagestyle`, `@language` and `@css` are ignored with a warning instead of
  producing TeX that fails.
* A failing diagram renderer shows the tool's own output in the document.

### Added

* Warnings on stderr, with file and line, for unknown blocks and commands
  (`main.simplex:5: warning: unknown command: foo`).
* A test suite (`cabal test`): golden tests for the pure pipeline and unit
  tests. `UPDATE_GOLDEN=1` regenerates the expected output.
* CI workflow, and a lightweight `nix develop .#ci` shell.

### Fixed

* The tree-sitter grammar (and with it editor highlighting) follows the
  language: lists of any depth, nested bold and emphasis, small caps with a
  slash, markers followed by a space as plain text, unclosed markers running
  to the end of the line, CR LF line endings, empty table cells, raw math and
  verbatim table cells (`>$`, `>#`), trailing spaces after a row marker, and
  the `----` rule. Every `.simplex` file in the repository, the manual
  included, now parses without error nodes (the manual had 87).
* `simplex-ts-mode` highlights nested spans (emphasis inside bold and the
  other way round) and raw table cells. It now has batch tests,
  `emacs/run-tests.sh`.
* A line of four dashes (`----`) is a horizontal rule. The block existed in
  the output code and in the grammar, but the parser never produced it. A rule
  right after a list ends the list; `---- text` is still a list item.
* Checking the tree-sitter grammar against the Haskell parser (they now find
  the same blocks in the repository's files and in generated documents) found
  and fixed these grammar gaps: `%` comment paragraphs, the word aliases
  `.section` etc., verbatim blocks that take all following indented blocks,
  lists, advice and tables that go on across blank lines, a heading that takes
  the indented line below it, and a heading or `:=` with its text on the
  next line. The check is `tree-sitter-simplex/test/compare/run.sh`.
* Files with Windows (CR LF) or old Mac (CR) line endings are read correctly.
  Before, every empty line became an unknown block.
* Nested inline markers: `**bold *em* more**`, `*em **b** x*` and `//a/b//`
  no longer give broken LaTeX. An unclosed marker still runs to the end of
  its block, as before.
* The bracket shortcuts `(x)`, `[x]`, `(+)`, ... are no longer replaced by
  symbols right after a letter, digit, closing bracket or `\symbol`, so
  `f(x)` stays `f(x)` in text and in math. Link targets are never rewritten
  (`->` or `(x)` inside a URL used to be replaced).
* Lists nest to any depth (`***`, `****`, ..., `+++`, ...). A list may also
  start with a deeper marker.
* Unknown block symbols, unknown command names and error messages from
  external tools are shown exactly as written. Before, `***` was shown as
  `\textbf{}` and an `_` in a message started an underline.
* `nix flake show --all-systems` failed because the pinned nixpkgs no longer
  supports `x86_64-darwin`. The flake now lists its systems explicitly
  (`x86_64-linux`, `aarch64-linux`, `aarch64-darwin`).
* A list starting with `-` crashed with a pattern match failure. It is now a
  numbered list, like `+`.
* Crashes on a control token without a block, on an empty table cell and on an
  empty table.
* HTML output hung when LaTeX stopped to ask a question, because the child's
  stdin was left open, and failed with an `xcolor` option clash under `lwarp`.
* `Ä` and `Ü` in code listings were mapped to lowercase umlauts.
* The source tarball listed files that do not exist.
* `poppler-utils` and `ghostscript`, which HTML output needs, are in the Nix
  wrapper's runtime tools.

### Internal

* Diagram blocks are described by a table of renderers (`Simplex.Specials`).
* The commands a build runs are described by pure functions
  (`Simplex.Build`); `process` no longer uses `ContT`.
* Dependencies `mtl`, `text`, `regex-compat` and `MissingH` were removed, and
  the remaining ones have upper bounds.
* The code compiles without `-Wall` warnings.
