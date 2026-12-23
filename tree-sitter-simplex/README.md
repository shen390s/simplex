# tree-sitter-simplex

A [tree-sitter](https://tree-sitter.github.io/) grammar for the **Simplex**
(Simple LaTeX) document format used by this repository.

The grammar was derived directly from the reference lexer and parser in
`../src/Simplex/Parser.hs`, together with the inline-markup rules in
`../src/Simplex/EscapeTeX.hs` and the command/declaration tables in
`../src/Simplex/Config.hs`.

## The Simplex model

Simplex is line-oriented and indentation-based. A line whose **first column**
holds a control marker introduces a construct; the text that belongs to it is
**indented** on the following lines and gathered up to the next blank line.

| Syntax | Meaning | Grammar node |
| --- | --- | --- |
| `@name` + block | global declaration / document property | `property` |
| `=`, `==`, `===` | section / subsection / subsubsection | `heading` |
| `!!`, `!!!` | chapter / part | `heading` |
| `=>` `<=` `<=>` `=!>` `<!=` `<!>` | arrow paragraphs | `paragraph_arrow` |
| `:=` | defining paragraph (`word: text`) | `define` |
| `:-` | remark paragraph | `remark` |
| `->` | advise item | `advise` |
| `*`, `**`, `***`, ... | itemize; the number of characters is the depth | `itemize` |
| `+`, `++`, ..., `-`, `--`, ... | enumerate; the number of characters is the depth | `enumerate` |
| `:` | description list | `description` |
| `::` | describe-items list | `describe_items` |
| `.name` + block | verbatim / special block (`.code`, `.math`, `.digraph`, ...) | `verbatim` |
| `.#` `.@` `.%` `.$` `.!` | verbatim shortcuts | `verbatim` |
| `#include`, `#image`, `#code file` | hashbang include directives | `include` |
| `>`, `>@`, `>X`, `>+`, `>-`, `>=`, `>^`, `>_` | table cells / rows / defs | `table` |
| `>$ ...`, `>#  ...` (a spec containing `$` or `#`) | a table cell with raw math or verbatim text | `table_cell` with `raw_cell_content` |
| `----` | horizontal rule | `horizontal_rule` |
| `.` or bare indented text | paragraph | `paragraph` |
| alphabetic column-0 line | command (`newpage`, `lipsum 2`, `image z.jpg`) | `command` |
| `define name [inline] [latex\|html]` and its indented text | macro definition | `macro_definition` (`macro_name`, `macro_kind`, `body`) |

### Inline markup

| Syntax | Node |
| --- | --- |
| `**bold**` | `bold` |
| `*italic*` | `italic` |
| `_underline_` | `underline` |
| `//SmallCaps//` | `smallcaps` |
| `$math$` | `math` |
| `\@verb@`, `\#verb#`, `\!verb!` | `inline_verb` |
| `\[url desc]`, `\{url desc}` | `link` |
| `\<label>`, `\(label)`, `\ref{label}`, `\eqref{label}` | `reference` (`ref_open` for the TeX forms, `ref_label`) |
| `\^note^`, `\^^url note^` | `footnote` |
| `\alpha`, `\Rightarrow`, ... | `symbol` |
| `\cite{key,key\|note}`, `\nocite{key}` | `citation` (`citation_open`, `cite_keys`, `cite_note`) |
| `\name{arg1\|arg2}` (a symbol and braces) | `macro_use` (`symbol`, `macro_arguments`) |
| `\$`, `\*`, `\\`, ... | `escape` |

Indentation and blank-line boundaries are handled by the external scanner in
`src/scanner.c`, which emits `BLOCK_TEXT`, `BLOCK_END`, and `NEWLINE` tokens.

### Behavior that follows the language

* An unclosed `*`, `**`, `_`, `//` or `$` runs to the end of the line, like an
  unclosed TeX group, so the closing marker is optional.
* `**bold *em* x**` and `*em **b** x*` nest. A marker followed by a space
  (`* `, `** `, `_ `, `// `, `$ `) is plain text.
* A cell can be empty (`>`, `>red`). Trailing spaces after a marker are ignored.
* Text that starts with a non-ASCII character at column 0 (Chinese text, an
  accented letter) is a paragraph, as in the Haskell lexer; only an ASCII
  letter starts a command.
* CR LF line endings give the same tree as LF.

### Limitations

These are deliberate. The Haskell parser (`src/Simplex/Parser.hs`) remains the
reference for what a document means.

* **List items are not nested in the tree.** The depth is the length of the
  marker (`item_marker`). Nesting needs the depth of the previous item, which a
  context-free grammar does not have; an editor can use the marker text.
* **ASCII symbol shortcuts are not parsed.** `->`, `(x)`, `[+]`, `...` and the
  like are replaced by the Haskell side, even inside ordinary text. Running
  text is one `text` token, and tree-sitter regular expressions have no
  look-ahead, so the text cannot be split before a shortcut. They show as plain
  text.
* **Uses of macros are not told from commands and symbols.** The names are
  defined by the document, and a grammar cannot know them: a use of a macro of
  blocks is a `command`, and an inline macro without arguments is a `symbol`.
  Only a symbol with braces (`\name{...}`) is a `macro_use`, so `\alpha{}` is
  one too. The arguments are not split at `|`. A definition whose text has
  empty lines (it ends with `enddefine`) is the first block as a
  `macro_definition`, and the rest as paragraphs, then an `enddefine`
  `command`: whether more blocks belong to a definition depends on a later
  line, which this grammar does not look at. `simplex-ts-mode` reads the
  definitions of the buffer and highlights the uses of those names.
* **A lone CR (old Mac line endings) is not supported.** Tree-sitter only
  starts a new row at LF, so the scanner cannot see the start of a line.
* **Inline markup is parsed only on the line of a marker.** Text in an indented
  block is one opaque `block` token.
* **Table cell specs are one token.** `>C|`, `>yellow,2` and `>2yellow|` are not
  split into alignment, colour, and spans.

* **A heading alias with its title on the next line is not supported.** `=`
  alone, then the title on an indented line, works; `.section` alone does not
  (it is read as a verbatim block). The alias token has to be followed by
  white space so that `.sectionx` stays a verbatim block.
* **Unknown control symbols** (`?   text`) are error nodes. The Haskell parser
  shows them as a red "Unknown Block".
* **Lists that mix kinds at deeper levels** (an item `++` under a `*` list
  after a blank line) are one nested list for the Haskell parser and two lists
  here. Lists of one kind agree.

## Tests

* `tree-sitter test` runs the corpus in `test/corpus`.
* `test/compare/run.sh` checks that this grammar and the Haskell parser find
  the same blocks (kind and line) in the repository's files and in generated
  documents, that the grammar reports no error nodes on them, and that junk
  input never crashes or hangs the parser. Run it in `nix develop .#ci`.
* `../emacs/run-tests.sh` compiles the grammar and runs the Emacs mode tests in
  batch mode (needs Emacs 29+ with tree-sitter).

## Building

This grammar ships as `grammar.js` plus a C external scanner. Generating the
parser requires the tree-sitter CLI (and a C compiler for the scanner):

```sh
npm install            # installs the tree-sitter CLI locally
npx tree-sitter generate
npx tree-sitter test
npx tree-sitter parse ../examples/fancy-page.simplex
```

Or with a globally installed CLI:

```sh
tree-sitter generate
tree-sitter test
```

> Note: the generated `src/parser.c` and `src/grammar.json` are not checked in;
> run `tree-sitter generate` to produce them.
