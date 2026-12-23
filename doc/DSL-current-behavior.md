# The Simplex language: current behavior

This describes what Simplex does today (v0.5.0, plus any unreleased changes on
`develop`), so that we can review what to keep and what to change.

How it was made: from reading `Parser.hs`, `EscapeTeX.hs`, `ToTeX.hs`,
`Config.hs` and the manual, and by running small inputs through the built
executable. Statements marked **[run]** were checked by running them. The rest
comes from the code and the manual. Things that look questionable are marked
**(R#)** and collected in "Points to review" at the end.

## 1. The model: a thin layer over TeX

Simplex does not build a document tree and typeset it. It translates the text
to LaTeX in one pass and lets TeX do the work, and it keeps TeX's way of
working:

* The whole body is wrapped in a TeX group: the output has the form
  `\begin{document} { ... } \end{document}` **[run]**.
* Many commands are **declarations**, not functions. They take effect from the
  point where they appear until the group ends, like `\bfseries` or `\centering`
  in TeX. `bold`, `italic`, `center`, `left`, `right`, the size commands
  (`small`, `large`, ...), the font commands and the `image-*` commands work
  this way. `reset` ends the current group and starts a new one (it emits
  `}{`), and also closes an open `columns`.
* Opening/closing pairs mirror TeX environments: `columns n` ... `endcolumns`,
  `figure` ... `endfigure`. Opening a `figure` while one is open closes the
  previous one.
* Settings persist: `image-width 5cm` applies to every following image until
  `image-defaults`.
* Unknown things are not fatal. They are printed in red in the document and
  reported on stderr; the build goes on.
* Raw TeX can be inserted (`.latex`, `@preamble`) and is passed through
  unchanged.

Processing order: read file -> lex -> load `#include` and hashbang files ->
parse into blocks -> run diagram tools for diagram blocks -> translate to
LaTeX -> run the TeX engine (see `Simplex.Build`).

## 2. Lines and blocks (the lexer)

The language is line oriented. The first character of a line decides what the
line is.

| First character of the line | Meaning |
|---|---|
| a letter (any Unicode letter) | a **command line**: `name arg arg ...` |
| a space or tab | **text** (indented) |
| nothing (blank line) | ends the current block |
| anything else | a **control symbol** (`=`, `.`, `*`, `>`, `@title`, `#include`, `%`, ...) |

**Control symbol lines.** The symbol runs up to the first space, tab or end of
line. The text after it is the block's text. Spaces right after the symbol
are skipped up to column 4, and any spaces beyond that are kept as part of the
text **[run]**. So `.   text` and `.      text` differ by three spaces, and a long
symbol such as `.section` (8 characters) keeps all its following spaces.
The title of a heading is trimmed when it is typeset, so `.section   S` gives
`\section*{S}` **(R9, fixed)**. A symbol glued to its text
(`=Title`) is just an unknown symbol **[run]**.

**Text lines.** Indented lines belong to the block above them. Consecutive
indented lines form one block, and the line breaks stay inside the block text
until it is typeset: in running text they become spaces, in code and verbatim
blocks they are kept **[run]**. Indented text with no control symbol before
it is a paragraph **[run]**. A blank line ends a block; several blank lines
count as one.

**Command lines.** The first word is the command, the following words
(separated by spaces or tabs, no quoting) are its arguments. A command line is
one line only. Extra arguments to a command that takes none are ignored
(`newpage now please` is `\newpage`) **[run]**. The ignored arguments are
reported with a warning: ``newpage' takes no arguments; ignoring: now please``
**(R12, fixed)**.

**A heading takes the text under it.** `=   Title` followed directly by an
indented line, with no blank line between, makes the second line part of the
heading **[run]**. The manual states this deliberately.

**Line endings.** CR LF, a lone CR and LF are all line ends; they are
converted to LF before lexing, also in files loaded with `#code` and similar
**[run]** **(R1, fixed)**.

**Non-ASCII at the start of a line.** Only an ASCII letter at column 0 starts
a command, and only ASCII punctuation starts a control symbol. A line that
starts with any other character (Chinese text, an accented letter, a quotation
mark) is text, even when it is not indented: it is a paragraph, or it goes on
the paragraph above **[run]** **(R2, fixed)**.

## 3. Block types

A *block* starts with a control symbol (or a command word) and ends at the
next block start or blank line.

| Symbol | Block | LaTeX result |
|---|---|---|
| (indented text only), `.` | paragraph | the text |
| `=`, `==`, `===` | section, subsection, subsubsection | `\section*{}` etc. (numbered `\section{}` if the document has a `tableofcontents` command; `@newpagesections` starts each section on a new page) |
| `!!`, `!!!` | chapter, part | `\chapter{}`, `\part{}` (always numbered, unlike sections) |
| `.section` `.subsection` `.subsubsection` `.chapter` `.part` | word aliases for the symbols above | same |
| `:=`, `:-` | paragraph / subparagraph with a defining word (text up to the first colon) | `\paragraph{Word}`, `\subparagraph{\underline{Word}}` **[run]** |
| `*`, `**`, `***`, ... | bullet list; more characters, deeper level | `itemize` |
| `+`, `++`, ... | numbered list; more characters, deeper level | `enumerate` |
| `-`, `--`, ... | same as `+`, `++` (numbered) | `enumerate` **[run]** |
| `:` | description list (`word: text`) | `description` with `\item[word]` |
| `::` | description list shown as bullets with bold words | `itemize` with `\item[\textbf{word}]` **[run]** |
| `->` | advice item | custom `advise` environment |
| `=>` | implication paragraph | `\paragraph{$\Rightarrow$} text` |
| `----` (exactly four dashes, no text) | horizontal rule | a centred rule line **[run]**. Inside a list, `----` is an ordinary depth-4 item |
| `>`... | table cell (see section 7) | `tabular` |
| `.name` | verbatim/code/diagram block (section 4) | depends on `name` |
| `#name file` | like `.name`, with the content read from a file | |
| `@name` | document directive (section 6) | |
| `%` | comment paragraph | nothing |
| anything else | unknown block | red "Unknown Block: ..." and a warning |

Lists: a list is a run of consecutive list items. The marker is one or more
of the same character, and the number of characters is the depth: `*`, `**`,
`***`, ... (bullets), `+`, `++`, ... and `-`, `--`, ... (numbered). An item
may go at most one level deeper than the item before it; a bigger jump is
treated as one level deeper, so no empty list is produced. A list may start
with a deeper marker, which is then treated as the first level. A different
kind of item at the first level ends the list and starts a new one; at a
deeper level it starts a sibling list of that kind. Another block between
items ends the list, and the next item starts a new list **[run]**
**(R5, fixed)**.

## 4. Verbatim, code, raw and generated blocks

`.name` collects the text of all following blocks (joined by a blank line)
until the next control symbol or command. A bare `.` ends such a block and
starts a paragraph.

| `.name` | Result |
|---|---|
| `verbatim`, `!`, `ascii` | `verbatim` |
| `code`, `#`, `code$`, `@` | `lstlisting` (`@` and `.@` allow math escapes) |
| `python`, `java`, `php`, `haskell`, `c`, `cpp`, `sql`, `xml`, `html`, `perl`, `ruby`, `bash`, `tex` | `lstlisting` for that language |
| `latex` | raw LaTeX, unchanged **[run]** |
| `math`, `$` | `displaymath`; `equation`: `equation` (symbols are substituted, the rest is raw TeX) |
| `table` | an ASCII-art table, converted to a `tabular` |
| `comment`, `%` | the lines as TeX comments (`%...`) **[run]** |
| `digraph`, `graph`, `neato`, `dot` | Graphviz image |
| `gnuplot`, `mermaid`, `ditaa`, `plantuml` | image from the external tool |
| `error` | red error text (used for failures) |
| any other name | `verbatim`, with a warning that names a close known block when there is one (``unknown block `.pyhton' ...; did you mean `.python'?``) **[run]** **(R14, fixed)** |

`#name file` and `#include`:

* `#code file`, `#! file` and so on read the file and treat it like the block
  `.code` / `.!`. A missing file becomes a red "Exception: ..." text and a
  warning **[run]** **(R17, fixed)**.
* `#include file` splices the tokens of another Simplex file in place. `#image
  file` is `image file` with an optional quoted name. An include that leads
  back to a file that is being included, itself included, is not followed: it
  becomes a red "include cycle: a -> b -> a" text and a warning. Includes
  nested more than 64 deep are cut off the same way. Including the same file
  twice (not nested in itself) is fine **[run]** **(R15, fixed)**.
* `ignore` ... `endignore` drops everything between them; `noinclude` ...
  `endnoinclude` drops it inside included files only. These work on the
  token stream, before parsing.

## 5. Commands

A command line `name args`. Commands come from tables in `Config.hs`:

* **Plain TeX commands** (no arguments): `newpage vfill hfill noindent
  tableofcontents appendix normalsize normalfont` and the size and font
  declarations (`tiny ... Huge`, `rmfamily`, `bfseries`, `itshape`, ...). The
  output is `\name`.
* **Simplex commands**: `bold italic center left right` (declarations),
  `columns n`, `colbreak`, `endcolumns`, `figure`, `caption text`, `endfigure`,
  `figures` (list of figures), `endnotes`, `label name`, `lipsum [range]`,
  `image file`, `image-width/-height/-size/-angle/-scale/-page/-trim`,
  `image-defaults`, `pagestyle`, `thispagestyle`, `pagenumbering`,
  `float-barrier`, `pagebreak`, `reset`.
* **`columns n`** needs a positive whole number. Anything else is ignored and
  reported with a warning **[run]** **(R16, fixed)**.
* **Length commands**: `parindent`, `parskip`, `textwidth`, ... give
  `\setlength{\name}{value}`. The value is the whole rest of the line, so
  `parskip 1pt plus 2pt` is one rubber length. It is passed to TeX as it is.
  A value that has no backslash and is not a TeX length (`parskip banana`) is
  reported with a warning, but still passed on; a value with a macro
  (`0.9\textwidth`) is not checked. The same setting through a `@` directive
  is checked and dropped when invalid **[run]** **(R6, fixed)**.
* **Groups**: `columns` ... `endcolumns` and `figure` ... `endfigure` (and
  `reset` for columns) are paired like TeX environments. A group that is still
  open at the end of the document (it is closed for you), an `endcolumns` or
  `endfigure` that closes nothing, and a `caption` outside a figure are
  reported with a warning **[run]** **(R13, fixed)**.
* An unknown command word is red "Unknown Command: ..." plus a warning
  **[run]**. Any text at column 0 that starts with an ASCII letter is a
  command, so a paragraph that starts with a Latin word must be indented or
  start with `.`.

## 6. Directives (`@name`)

`@name value` or `@name` followed by an indented block gives the document a
property. They are global: they work anywhere in the file, and a later
directive replaces an earlier one with the same name **[run]**. A directive
given again is reported with a warning at the repetition (``@title was already
given at f:1; the last one is used``), which matters most for `@preamble`:
the earlier text is lost **(R11, fixed)**. A directive without a value is a
flag (`@landscape`, `@cjk`).

| Used for | Directives |
|---|---|
| title page | `title`, `authors`, `date`, `abstract` |
| document class and options | `article` `book` `report` `slides` `scrartcl` (flag), `fontsize` (`11pt`), `draft`, `landscape`, `language` (babel), `cjk` |
| page layout | `margins` (top right bottom left), `margin-left`, `margin-right`, `margin-top`, `margin-bottom`, the length names (`parindent`, ...) |
| headers and footers | `pagestyle`, `chead`, `lhead`, `rhead`, `cfoot`, `lfoot`, `rfoot` |
| other | `tocdepth`, `endnotes`, `doublespacing`, `newpagesections`, `preamble` (raw LaTeX in the preamble) |
| letters | `letter`, `recipient`, `opening`, `closing`, `address`, `signature`, `subject` |
| HTML only | `filedepth`, `sidetocdepth`, `nofilesectionnames`, `css` |

Values of `fontsize`, `tocdepth`, `filedepth`, `sidetocdepth`, `pagestyle`,
`language` and `css` are checked. A bad value is dropped with a warning.

## 7. Tables

Every `>` line is a table cell, so a table is a run of `>` blocks. `>+` starts
a new row, `>-` a new row with a line, `>=` with a double line. `>@ spec` gives
the column spec (as in `tabular`), `>X spec` makes it a `tabularx`, `>^` and
`>_` make it a figure with the caption above or below. A table ends at any other
block; `.` ends it explicitly. Cell prefixes: `L R C` alignment, a colour name,
`!` header, `$` math, `#` verbatim, `N` column span, `,N` row span, `N,M` both
**[run]**. A cell may start or end with `|` to add a left or right border. The
column spec is derived when none is given **[run]**. `.table` converts an ASCII-art table.

## 8. Inline syntax (inside the text of a block)

Text is rewritten left to right by `escapeTeX`, which looks at the next
characters and applies the first matching rule. There is no tree and no
nesting logic.

| Written | Result |
|---|---|
| `*text*` | `\emph{text}` |
| `**text**` | `\textbf{text}` |
| `_text_` | `\underline{text}` |
| `//text//` | `\textsc{text}` |
| `$math$` | `$math$` (symbols inside are substituted, the rest is raw TeX) |
| `\[url]`, `\[url text]` | `\url`, `\href` |
| `\{url}`, `\{url text}` | link that also prints the URL |
| `\<label>`, `\(label)`, `\ref{label}`, `\eqref{label}` | `\ref`, `\pageref`, `\ref`, `\eqref` (the TeX forms are the same references; in HTML a label of a formula links to the formula) |
| `\^note^` | `\footnote{note}` |
| `\#text#`, `\!text!`, `\@text@` | `\verb` with that delimiter |
| `\name` | a known symbol (`\alpha`, `\LaTeX`, 400+ names) as `\ensuremath{\name}`; unknown names print a backslash and the name **[run]** |
| `\ ` (backslash, space) | a literal backslash |
| `* `, `** `, `_ `, `// `, `$ ` | the character itself (escaped where TeX needs it, so `$ ` gives `\$`); the space after it is dropped |
| `% & # { } ~ ^ \| < >` | escaped to print themselves |
| a newline inside text | a space |

Rules to know:

* **Escapes.** A marker followed by a space is the marker itself (the space
  is dropped). A backslash before an inline marker also prints it: `\*`, `\_`,
  `\$`, `\/` give `*`, `_`, `$`, `/`, and `\\` gives one backslash. An escaped
  marker starts no span, so `\*a\*` is a literal `*a*` and `\//x` is `//x`.
  Other backslash sequences are symbols and links, as below **[run]**
  **(R7, fixed)**.
* **Unclosed markers run to the end of the block**, like an unclosed TeX
  group: `*open` becomes `\emph{open ...}` to the block end, with no warning
  **[run]**.
* **Nesting.** Bold closes at the next `**`, small caps at the next `//`,
  and emphasis at the next single `*`, skipping over a complete `**...**`
  inside it. So `**bold *em* more**`, `*em **b** x*`, `*em _u_ x*` and
  `//a/b//` all work **[run]** **(R3, fixed)**. Not supported: a span that
  ends exactly where another one ends, such as `**bold *em***`, and a `//`
  inside small caps (it ends the span).
* **Special symbols are replaced in text and in math**, without a backslash:
  `->`, `<-`, `=>`, `<=`, `>=`, `!=`, `===`, `...`, `|=`, `~>`, `(x)`, `(+)`,
  `(-)`, `(.)`, `(/)`, `(*)`, `[x]`, `[+]`, `[-]`, `[.]`, the Unicode
  `<=`/`>=` and Greek letters. The manual documents this. The bracket shortcuts (`(x)`, `[+]`, ...) are not replaced when they
  directly follow a letter, a digit, a closing bracket or a `\symbol`, so
  `f(x)`, `a[x]`, `g(x)(y)` and `\alpha(x)` stay as written. They are still
  replaced when standing alone, as in `a (x) b`. Link targets
  (`\[url]`, `\{url}`, `\^^url^`) are never rewritten **[run]** **(R4, fixed)**.
* **Latin letters** (`é`, `ä`, `ø`, `æ`, ...) and Chinese pass through to the
  TeX engine unchanged in text: the preamble sets up UTF-8 and T1 fonts for
  pdflatex, and XeLaTeX and LuaLaTeX read Unicode. They are converted to TeX
  accents only inside math (`$ä$`), where a raw accent would not work **[run]**
  **(R10, fixed)**. Greek letters are converted everywhere, because pdflatex
  has no text Greek.
* Inside `.code`, `.verbatim` and the other verbatim blocks nothing is
  rewritten **[run]**.

## 9. Diagnostics today

| Situation | What happens |
|---|---|
| unknown command | red text in the document, warning with `file:line` |
| unknown block symbol | same; the symbol and the command name are shown exactly as written, not through the inline rules **(R5, fixed)** |
| bad `@` directive value | dropped, warning (no line number) |
| missing `#include` / `#code` file, include cycle, failed diagram tool | red text in the document, warning with `file:line` **(R17, fixed)** |
| unclosed inline marker | no message |
| misspelled `.name` verbatim block | becomes `verbatim`, warning with a suggestion **(R14, fixed)** |
| a length command with a value that is not a length | passed to TeX, warning **(R6, fixed)** |
| a directive given twice | the last one is used, warning at the repetition **(R11, fixed)** |
| extra arguments to a command | ignored, warning **(R12, fixed)** |
| `columns` or `figure` not closed, `endcolumns` or `endfigure` without an open group, `caption` outside a figure | warning **(R13, fixed)** |
| `columns` without a positive whole number | the command is ignored, warning **(R16, fixed)** |
| a number that is not a number in `--watch`, `--density`, `--quality` | message and exit status 2 **(R16, fixed)** |
| huge or odd table cell spans | the span is 1 **(R16, fixed)** |

## 10. Points to review

Each point says what happens, why it may matter, and options. For all of
them, remember the principle: keep TeX's way of working (groups,
declarations, forgiving output) and never crash.

* **R1. Windows line endings. Fixed.** CR LF and CR are now line ends, like
  TeX treats them. Before, `\r` stayed in the text and every blank line became an
  unknown block.
* **R2. Non-ASCII letter at column 0 started a command. Fixed.** Only ASCII
  starts a command or a control symbol; any other first character starts text
  (see section 2). The tree-sitter scanner follows the same rule.
* **R3. Same-character nesting and `/` inside small caps. Fixed.** See the
  nesting rules in section 8. An unclosed marker still runs to the end of the
  block. Limits: `**bold *em***` (spans ending together) and `//` inside small
  caps.
* **R4. Special symbols in running text, math and URLs. Fixed for the common
  cases.** Bracket shortcuts after a word or closing bracket and everything
  in link targets are left alone. Still replaced: a standalone `(x)` in
  prose, and the arrow and relation shortcuts (`->`, `<=`, `!=`, ...)
  everywhere in text and math, as documented. Option for later: make the
  shortcut set switchable (`@symbols`).
* **R5. More than two list levels. Fixed.** Lists nest to any depth (see
  section 3), and unknown block symbols and command names are printed as
  written. The same literal escaping now also applies to the text of tool
  errors.
* **R6. Length commands were not checked. Fixed.** Values that look wrong
  are reported but still passed to TeX, as TeX would take them; values with a
  macro are left alone. The whole rest of the line is the value now, so
  rubber lengths (`1pt plus 2pt`) work; before, only the first word was used.
* **R7. Backslash was not an escape. Fixed.** `\*`, `\_`, `\$`, `\/` and `\\`
  print the character. No document in the repository used those sequences. The
  grammar already treated them as escapes.
* **R8. A heading swallows the indented text below it. Kept.** It is
  documented, it is what makes the syntax work, and the grammar and the tests
  follow it.
* **R9. Spaces after a control symbol were kept beyond column 4. Fixed for
  headings.** The title of a heading is trimmed. Other blocks keep their text
  as written, because the leading spaces of the first line of a code block
  are significant.
* **R10. Mixed Unicode handling. Fixed.** See section 8: Latin letters are
  left to the engine in text and converted in math.
* **R11. Directives are global, anywhere, last one wins. Documented, and a
  repeated directive is reported.**
* **R12. Extra arguments to commands were ignored silently. Fixed.** They are
  reported. Each command knows how many arguments it uses (some take any
  number).
* **R13. Declarations and groups.** `bold` stays in effect until `reset`,
  `columns` until `endcolumns` or `reset`. This is TeX's way of working and
  stays. **Fixed:** a group still open at the end of the document, a closing
  command with nothing to close, and a `caption` outside a figure are reported.
* **R14. Misspelled `.name` blocks silently became `verbatim`. Fixed.** They
  still become verbatim blocks (nothing is lost), with a warning and a
  suggestion.
* **R15. `#include` cycles hang. Fixed.** The chain of files being included
  is tracked; an include of a file in the chain, or one nested more than 64
  deep, becomes an error block and a warning.
* **R16. `read` crashes. Fixed.** Numbers go through `readNat`, which accepts
  plain digits only (at most 9). `columns` ignores a bad argument and warns,
  table spans fall back to 1, and the numeric command line options report an
  error.
* **R17. Missing-file includes were not warned about. Fixed.** Every problem
  block (missing include or `#code` file, include cycle, failed diagram tool)
  now also gives a `file:line` warning on stderr.
