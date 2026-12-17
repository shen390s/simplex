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

- [ ] Replace `read` by a safe parse. Two places crash today, and the fuzz test
      found 67 crashing documents out of 3000, all `Prelude.read: no parse`:
      `columns` in `Config.hs` (for example `columns \L`) and the cell span
      parsing in `Parser.hs`. Fallback: ignore the bad value and warn.
- [ ] `#include` cycles hang. A file that includes itself loops until killed.
      Detect cycles (or limit the depth), warn, and skip the include.
- [ ] Commit the fuzz suite (`tests/Fuzz.hs`, the `fuzz` test-suite) once the
      two items above are fixed, and run it in CI. It is written but not yet
      committed because it fails today. Fix whatever it finds next; it stops
      at the first problem per document, so more may appear.
- [ ] `--watch` and other options use `read` on user input (`--density`,
      `--quality`, `--watch`). Validate them and report a clear message.

## 2. Verify the DSL (consistency and completeness)

The language is defined in three places that can disagree: the Haskell lexer
and parser, the manual, and the tree-sitter grammar.

- [ ] Review the points R1 to R17 in `doc/DSL-current-behavior.md` and decide
      each one (keep, change, document). Done: R1 (line endings), R3 (nesting),
      R4 (shortcuts in text, math and links), R5 (list depth, literal error
      text). Still open: R2, R6 to R14, R17. R15 and R16 are the two bugs in
      the robustness section above.
- [ ] Warn when a declaration group is still open at the end of the document
      (an unclosed `columns` or `figure`), as TeX does (R13).
- [ ] Totality: the fuzz test above (no crash, no hang).
- [ ] Escaping completeness: plain text containing `# $ % & ~ _ ^ \ { }` and
      other punctuation always yields LaTeX that compiles. Batch-compile
      generated documents with the real `pdflatex` (an exploration script, not CI).
- [ ] Documentation against implementation: every block, command, symbol and
      directive in the code is in the manual, and the other way round. Turn
      the command and block tables into the single source for both.
- [ ] Grammar agreement: run the tree-sitter corpus and the examples through
      both the tree-sitter grammar and the Haskell parser and compare the
      block structure. Status: every `.simplex` file in the repository parses
      without error nodes, the corpus has 26 tests, and the Emacs mode has
      batch tests (`emacs/run-tests.sh`). What is still not compared: the
      block structure of the two parsers on the same input (only "no error
      nodes" is checked). Known, deliberate differences are listed in
      `tree-sitter-simplex/README.md` ("Limitations"): list items are flat, the
      ASCII symbol shortcuts are not parsed, a lone CR is not supported.
- [ ] Run `emacs/run-tests.sh` in CI (needs Emacs with tree-sitter in the CI
      shell).
- [ ] Write one short grammar (EBNF) of the language in `doc/`, and check the
      manual and `grammar.js` against it.
- [ ] Determinism: the same input gives the same output (temporary diagram
      file names are random but must not reach the output).

## 3. Lexer and parser

Keep the leniency described above; each step is checked against the golden tests.

- [ ] Parse the inline syntax into a small tree (text, emphasis, bold, math,
      link, reference, footnote, symbol) and render the tree, instead of the
      string rewriting rules in `EscapeTeX.hs`. An unclosed marker must still
      run to the end of the paragraph. This also allows warnings with
      positions ("unclosed `*`") and is the prerequisite for a second backend.
- [ ] Replace the character-level lexer (7 states, the `c < 4` column rule in
      three places, the appended `"\n\n"`) with a line-based one: classify
      each line, then group lines into blocks. Block start lines become exact.
- [ ] Put the position in the token type instead of the token-count lookup
      used in `parseLocated`.
- [ ] Make the parser table-driven: control symbol to block kind, as done for
      listing languages. List nesting should count repeated markers instead of
      keeping a stack of lists (`parseIt`).
- [ ] Collect diagnostics from the lexer and parser with positions
      (unterminated markers, a directive without a value, a malformed table
      row, an unknown control symbol). They are warnings, never fatal.

## 4. Features (from the Typst / Pollen / Punct review)

- [ ] `--strict`: turn warnings into errors. Off by default.
- [ ] Run the TeX engine only as often as needed (look for "Rerun" in the log
      or compare the `.aux` file) instead of a fixed two or three times.
- [ ] Cache diagram renders by a hash of the block content, so `--watch` does
      not re-render unchanged diagrams.
- [ ] Watch files with inotify (or a similar event API) instead of polling.
- [ ] `simplex --init <template>`: create a starting document.
- [ ] User-defined commands as templates in the document (substitution of
      numbered parameters, optional per-backend text). No scripting language.
      A separate user-level config file may map names to external commands;
      a document must not be able to run arbitrary commands on its own.
- [ ] Citations and a bibliography (`.bib`, a bibtex/biber build step). The
      syntax must not clash with `\[` (hyperlink) and `\@...@` (inline
      verbatim).
- [ ] Style templates: `@template <name>` loads a preamble and defaults, so
      raw `@preamble` is rarely needed.

## 5. Strategic (decide first)

- [ ] Separate the document tree from the LaTeX backend, so a second backend
      is possible. The LaTeX output must stay identical (golden tests).
- [ ] Experimental Typst backend for a core subset. Raw TeX math and
      `.latex` / `@preamble` blocks stay LaTeX-only. Depends on the item above
      and on the inline parser.
- [ ] A native HTML backend instead of `lwarp`, which proved fragile.

## 6. Build, CI and distribution

- [ ] Verify the CI workflow on GitHub. It has only been run locally.
- [ ] Test the diagram renderers against real graphviz, gnuplot, mermaid and
      PlantUML. They are only tested with fake scripts.
- [ ] Wrapped Nix package: the default `.#simplex` has not been built here
      (it pulls in all of texlive). Add the Java tools (ditaa, plantuml) and
      mermaid-cli as optional runtime tools.
- [ ] Decide the dependency version policy (the upper bounds are the tested
      versions plus one major).
- [ ] Squash and release: update the version, `README.md` "What's new" and the
      cabal description from `CHANGELOG.md`.

## Done

See `CHANGELOG.md` ("Unreleased") for what has been done so far: tests and
CI, crash fixes, line numbers in warnings, directive validation, table-driven
renderers and listings, the `Simplex.Build` module, the HTML fixes, and the
removal of four dependencies.
