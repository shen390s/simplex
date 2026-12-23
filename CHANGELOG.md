# Changelog

## Unreleased

## 0.5.0 (2026-12-22)

### Changed behaviour

* The bounds of the libraries in `simplex.cabal` follow a policy now (README,
  "Dependencies and versions"): GHC 9.4 or newer (`base >= 4.17`), and up to
  the first major version above the newest one that is tested, so `base < 4.21`,
  `time < 1.13` and `random < 1.3` are narrower than they were.
* In HTML output the abstract has smaller side margins on a screen that is
  narrower than 40 em (it kept the 3 em of a wide page, which left a column
  of about 220 px on a phone).
* The TeX engine is run as often as the document needs, not twice: again while
  its log asks for it (references, contents or outlines that were not known
  yet), at most four times. A document whose contents list pushes the page
  numbers now gets the third run it needs without `--three-times`, which
  means at least three runs. A misspelt reference does not cause extra runs.
* The images of diagrams are kept in `.simplex-cache/` and used again while
  the text of the block is the same, so `--watch` renders only what changed
  (`--no-cache`, `--cache-dir`). The `simplex-...` images and `.dot` files
  no longer appear next to the document, and for PDF output they are no
  longer made again for every build. A tool that exits without making an
  image is reported.
* `--type=html` now writes HTML5 itself, with no TeX run (see "Added"). The
  output built with `latexmk` and `lwarp` is `--type=lwarp`. `--type=html5`
  is the same as `html`. `@sidetocdepth` and `@nofilesectionnames` only
  apply to `lwarp`.
* A line that starts with a non-ASCII character (Chinese text, an accented
  letter, a quotation mark) at column 0 is text. It used to be an "Unknown
  Command". Only an ASCII letter at column 0 starts a command.
* A length command (`parskip`, `textwidth`, ...) takes the whole rest of the
  line, so `parskip 1pt plus 2pt` works. Before, only the first word was used.
* A backslash before an inline marker prints it: `\*`, `\_`, `\$`, `\/`, and
  `\\` for a backslash.
* The title of a heading is trimmed: `.section   Title` no longer gets leading
  spaces.
* The letters `ä ö ü Ä Ö Ü ø Ø å Å æ Æ` are left to the TeX engine in text, like
  `é` always was (the PDF looks the same). They are still converted in math.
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

* An unclosed `\<` or `\(` (no closing `>` or `)` before the next space) is
  printed literally, instead of swallowing the text into `\ref{...}`.
* A `\#...#` span inside `_..._`, `**...**`, `//...//`, `*...*` or a footnote
  is set with `\texttt`, since TeX rejects `\verb` in an argument.
* `∞ ≠ ≡ ≈ → ← ↔ ⇒ ⇔ ∈ ∉ ⊂ ⊆ ∪ ∩ ∀ ∃ ∅ ∑ ∏ ∫` and similar symbols work in
  running text (they are converted like the symbols in math).

### Added

* A table with a caption is set as `\begin{table}[!ht]` instead of `[!h]`,
  which LaTeX changed to `!ht` with a warning (retex reported it).
* In TeX output a reference is tied to the word before it: `Section
  \<sec:a>` is written `Section~\ref{sec:a}` (also for `\(label)` and
  `\pageref`), so a line cannot end between them. retex's hint about this is
  gone.
* HTML and Typst output number the equations as LaTeX does: the formula of
  `.equation`, and each line of `align`, `flalign`, `gather` and `eqnarray`
  (without a star) in a `.math` block, count from 1 (again in each chapter,
  as 2.1), except a line with a `\tag`, `\notag` or `\nonumber`. A `\ref` or
  `\eqref` to a label shows that number.
* `\ref{label}` and `\eqref{label}` are references, like `\<label>` (the
  second in parentheses). The labels of a formula (`\label{eq:e}` in a `.math`
  block) stand for its tag (`\tag{1}`), and in HTML output the link goes to the
  formula (it has the label as its `id`). In PDF output a `.math` block with a
  `\tag` is set as `equation*` (a `\tag` is an error in `displaymath`), and in
  Typst output the label is an anchor and the tag is written next to the
  formula. Before, `\ref{...}` was printed as it stood.
* `@mathml`: in HTML output the formulas are written as MathML (a new
  converter, `Simplex.MathML`), so the browser sets them with no script and
  no network. A formula that is not understood stays to MathJax or KaTeX,
  which is then loaded by the pages that have one. The TeX is kept as the
  annotation of each formula. Display formulas can have a `\tag`, a `\label`
  (the `id` of the formula), and `\displaystyle`/`\textstyle` work; the columns
  of `aligned`, `array` and `cases` are aligned (Firefox and Safari; Chrome
  centers them). `\not` before a relation, `\scriptstyle` and
  `\scriptscriptstyle` work, and in `align`, `flalign`, `gather` and
  `eqnarray` every line has its own `\tag` and `\label`. In PDF output such an
  environment is no longer wrapped in `displaymath` (it is a display itself).
* The golden test of the manual reads `doc/Simplex.simplex` itself; the copy
  `tests/golden/manual.simplex` (which had gone stale) is gone, and
  `tests/golden/manual.tex` is made from the current manual.
* `flake.nix` uses `texliveFull` instead of the deprecated
  `texlive.combined.scheme-full`.
* More templates for `simplex --init`: `paper` (citations and a bibliography;
  it writes `refs.bib` next to it, and keeps one that exists), `book`, `macros`,
  `diagrams` and `web`. More styles for `@template`: `palatino`, `spacious`
  and `landscape`.
* Examples for the newer features in `examples/` (macros, citations, styles,
  diagrams, a web page, Typst and retex, commands of the user), with a
  `README.md`; the tests check that they translate without warnings.
* A cross build for Windows: `packages.simplex-windows` (haskell.nix, GHC 9.10.3)
  makes `simplex.exe` with `nix build .#windows` (or `.#simplex-windows`); it runs under Wine
  (`.#windows-golden` and `.#windows-fuzz` are the test suites for Windows;
  the golden tests skip the ones that need a POSIX shell there)
  and CI builds it. nixpkgs' own `pkgsCross.mingwW64` cannot build GHC 9.10
  or 9.12 with the current toolchain.
* `tests/tools/check-watch.py`: starts `simplex --watch` with a polling
  interval of a minute and checks that a write in place, a replacement by a
  rename and a new file make it rebuild (CI: the Linux job and `macos-native`).
* `--retex=PATH` runs retex (a LuaLaTeX-compatible TeX engine written in
  Rust) instead of pdflatex for PDF and image output. It makes its own passes,
  so simplex runs it once, and its errors are shown with their lines. The
  preamble then loads only `fontspec` (no `T1` or `inputenc`).

* An experimental Typst backend: `--type=typst` writes `name.typ`, and
  `--type=typst-pdf` runs `typst compile` too (`--typst=PATH`). It writes the
  core: headings and numbering, the contents, text markup, lists, tables,
  code, images, figures, columns, links, footnotes, references, TeX math that
  is made of the common symbols (the rest as code), citations and the
  bibliography (Typst reads the `.bib` files), and the per-backend text of
  macros (`define name typst`).
* `nix build .#simplex-full`: simplex with Java, PlantUML, ditaa and
  mermaid-cli wrapped in, for the `.plantuml`, `.ditaa` and `.mermaid` blocks.
  `tests/tools/check-renderers.py` (CI job `renderers`, shell
  `nix develop .#renderers`) renders a block of each kind with the real tools,
  and the CI job `package` builds the wrapped packages and runs them with an
  empty environment.
* `\nocite{key}` lists an entry of the bibliography without citing it
  (`\nocite{*}`: all of them), and an entry with a `crossref` takes the fields
  it lacks from the entry it names (for HTML; BibTeX does it for PDF). A
  `crossref` to an entry that is not there is a warning.
* The tree-sitter grammar (node `reference`) and `simplex-ts-mode` know
  `\ref{...}` and `\eqref{...}` too.
* The tree-sitter grammar has a node `citation` for `\cite{...}` and
  `\nocite{...}` (with `cite_keys` and `cite_note`), and `simplex-ts-mode`
  highlights it and the command `bibliography`.
* Citations and a bibliography: `@bibliography FILE` names a BibTeX file,
  `\cite{key}` (`\cite{key1,key2}`, `\cite{key|note}`) cites an entry, and the
  command `bibliography` writes the list. PDF output runs BibTeX after the
  first run of the engine (`@bibstyle`, `unsrt` unless given) and then the
  engine at least twice more. HTML output reads the file itself: numbered
  links in brackets and a list of the cited entries, in the order of the
  first citation. Unknown keys, a missing `@bibliography` and a missing
  `bibliography` command are warnings. `cite` cannot be the name of an
  inline macro.
* `@htmlstyle`: CSS rules that are added to the style of an HTML page, after
  the default ones. The styles `compact`, `manuscript` and `sans` use it, so
  they change the HTML output as well as the PDF. As with `@preamble`, the
  rules of a style come before those of the document.
* `simplex --list-styles` shows the styles that `@template` can load: those
  of simplex and those in `~/.config/simplex/styles` (with the first comment
  of the file as the description).
* Style templates: `@template NAME` loads a style, a set of directives that
  are defaults for the document. The styles of simplex are `compact`,
  `manuscript` and `sans`; your own are files `NAME.style` in
  `~/.config/simplex/styles`, or any file when the name has a dot or a slash
  (`@template ./paper.style`). What the document gives itself wins, of two
  styles the last wins, and the `@preamble` of a style comes before the one of
  the document. A style can use other styles.
* The commands of the user can be in several files: the folder
  `~/.config/simplex/commands.d` is read after the file `commands` (its files
  in the order of their names), and `--commands` can name a folder.
* Commands of the user can make text: `out=simplex` (what the program writes
  is read as part of the document, in place of the block) and `out=verbatim`
  (shown as it is). They run before the document is read, are cached like the
  images, and are not run with `--dry-run`. The macros of the document (all of
  them, wherever they are defined) are replaced in the text of `out=simplex`,
  and the blocks of commands of the user in it are run (a block that is its
  own text, and commands nested more than 8 deep, give an error block).
* Commands of the user: a file of the user (`~/.config/simplex/commands`, or
  `--commands=FILE`, not read with `--no-user-commands`) maps the name of a
  block to an external program that renders its text to an image
  (`name [out=png] [src=txt] [cache=yes] program args with {in} {out}`). They
  work like the diagram blocks: cached, copied next to the page for HTML,
  shown as an error block when the program fails. The programs are started
  without a shell, and only the user's file can name one, never a document.
* The text of a macro can have empty lines: the definition is then ended by
  the new command `enddefine`. Without it the text is still the one block
  after `define`, so existing documents are not changed.
* A macro can have a text for one backend: `define name latex` or `define
  name html` (also with `inline`, in either order). The text for the backend
  of the build is used (`latex` for pdf, png, tex and lwarp output, `html`
  for html), else the one without a backend. A macro that has only texts for
  other backends is a warning at the line of the use.
* The tree-sitter grammar and `simplex-ts-mode` know macros: `define name
  [inline]` and its text (`macro_definition`), and `\name{args}`
  (`macro_use`). They are highlighted, the macros of the buffer are in the
  imenu index, and a definition is not reflowed. The grammar cannot tell
  uses of macros of blocks and of inline macros without arguments from
  commands and symbols, since the names are defined by the document; the
  Emacs mode reads the definitions of the buffer and highlights the uses that
  come after them (text already shown is highlighted again when it is
  redisplayed, not at once when a definition is typed).
* Macros: the command `define name` with the text of the macro on the
  indented lines after it, used like a command: `name arg1 | arg2`. The
  name of a command of simplex cannot be a macro. `%1` to `%9` in the text are
  replaced by the arguments. They only replace text (nothing is run), work
  on whole blocks (not inside a line of text), and can use each other up to
  16 deep. A wrong number of arguments or an unknown name is a warning at
  the line of the use.
* Inline macros: `define name inline` with one line of text, used inside
  any line of text as `\name{arg1|arg2}`, like a symbol (`\alpha`). The name
  has letters only and cannot be the name of a symbol; a block macro cannot
  have the name of a command. A backslash and a name that is not a defined
  macro is a symbol, as before.
* `--watch` reacts to changes reported by the operating system (inotify on
  Linux, through the C library, with no new package): a saved file is built
  after 200 ms without further changes, instead of up to the polling
  interval later. On macOS and the BSDs kqueue is used the same way (a little
  C in `cbits/kqueue.c`: the folder and each file in it are watched). Where
  no events are available the directory is polled
  every `--watch=MS` milliseconds as before. Only the watched directory
  itself is observed, as with polling.
* `simplex --init TEMPLATE [FILE]` writes a starting document: `minimal`,
  `article`, `report` or `letter`, each with comments that explain the
  directives it uses and no warnings under `--strict`. FILE defaults to
  `TEMPLATE.simplex` (`.simplex` is added when there is no extension),
  missing directories are created, and an existing file is kept unless
  `--force` is given.
* `--strict`: warnings are errors. A document that has warnings is not built
  (the warnings are shown, the build stops with exit status 1). Together with
  `--dry-run` it only checks the document. Off by default.

* More warnings, each with `file:line`: an unclosed marker is now reported at
  the line where it is (for a paragraph, heading or definition), also in
  arrow paragraphs, remarks, table cells and captions; an empty heading; a
  directive that needs a value and has none (`@tocdepth`, `@margin-left`, ...;
  `@lhead`, `@date` and the like may be empty on purpose); an unknown
  directive, with a suggestion (`@titel`); an unknown option, colour or a
  second alignment in a table cell (`>Lpurple`); a column specification
  (`>@`) with fewer columns than a row has cells.

* Native HTML output (`--type=html`): headings, lists, tables, listings,
  images, figures, links, a table of contents and section numbers, footnotes
  as end notes, references that show the number of their section or figure,
  and math through MathJax (or a local copy with `@katex` and `@mathjax`).
  `@filedepth` splits it into several linked files. A `@letter` is laid out
  as a letter, a document with a title gets the date of the build as LaTeX
  gives it, a missing image file is reported, and `@embedimages` puts the
  images into the page. Text gets the TeX ligatures (`--`, `---`, ``` `` ```,
  `''`, apostrophes), and math is written for MathJax without `\ensuremath`.
  The page follows the dark or light setting of the reader, and wide tables
  scroll on a narrow screen instead of widening the page. On paper there is
  no navigation, a link shows its address, long code lines wrap, and a heading
  stays with the text after it.

* Warnings for inline markers that are not closed (`*`, `**`, `_`, `//`, `$`,
  `\#`, `\^`, `\[`, `\{`): the rest of the text is affected, as before, but
  it is now said. The manual had two such spans; fixed.

* More warnings on stderr, with `file:line`: a directive given twice, a
  length command with a value that is not a length, arguments that a command
  does not use, a `columns` or `figure` that is never closed (and an
  `endcolumns`, `endfigure` or `caption` with nothing to match), and an
  unknown `.name` block (with a suggestion when the name is close to a known
  one).
* Warnings on stderr, with file and line, for unknown blocks and commands
  (`main.simplex:5: warning: unknown command: foo`).
* A test suite (`cabal test`): golden tests for the pure pipeline and unit
  tests. `UPDATE_GOLDEN=1` regenerates the expected output. A second suite,
  `fuzz`, feeds generated documents to the pipeline and checks that it never
  crashes or hangs (`FUZZ_CASES` and `FUZZ_SEED` choose the run). It also
  covers the include loader on random file trees, the ASCII table converter,
  and the diagram renderers with missing, failing or silent tools.
* CI workflow, and a lightweight `nix develop .#ci` shell. The workflow also
  runs the `simplex-ts-mode` tests (`nix develop .#emacs`) and three
  consistency checks.
* `doc/grammar.ebnf`: the language in EBNF.
* `tests/tools/check-docs.py` compares the reference entries of the manual
  with the blocks, directives, lengths and commands in the code, in both
  directions. `tests/tools/check-grammar.py` checks the control symbols of the
  EBNF against the translator, `grammar.js` and the manual.
  `tests/tools/escape-compile.py` (not in CI, needs TeX) compiles generated
  documents of plain text with `pdflatex` to check the escaping.

### Fixed

* Translating the same document twice gives the same TeX. The temporary file
  names of diagram blocks were random and appeared in the `\includegraphics`
  line; they now come from a hash of the tool and the block text.
* An inline verbatim span (`\#text#`) that runs over a line break made
  `pdflatex` stop with "\verb ended by end of line". The line break is a
  space now.
* The manual describes every block, directive and command: it was missing
  `.bash .c .cpp .dot .html .neato .perl .ruby .sql .tex .xml`, `@subject`
  and `label` (and `@letter` had no colon).

* `#include` cycles no longer hang. A file that includes itself, directly or
  through other files, and includes nested more than 64 deep are reported
  (red text in the document and a warning) and not followed.
* `columns x`, and the numeric options `--watch`, `--density` and `--quality`,
  no longer crash on input that is not a number. `columns` ignores a bad
  argument and warns; a bad option value gives a message and exit status 2.
  Huge table cell spans fall back to 1.
* Problems shown in the document (missing include or `#code` file, include
  cycle, failed diagram tool) now also give a `file:line` warning on stderr.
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
