; Highlights for the Simplex (Simple LaTeX) document format.

; --- Global declarations -----------------------------------------------------
(property_name) @keyword.directive

; --- Headings ----------------------------------------------------------------
(heading (heading_marker) @punctuation.special)
(heading title: (inline_text) @markup.heading)

; --- Structural markers ------------------------------------------------------
(arrow_marker) @punctuation.special
(item_marker) @markup.list
(table_marker) @punctuation.special
(table_rule_marker) @punctuation.special
(rule_marker) @punctuation.special

(define term: (term) @markup.strong)
(remark term: (term) @markup.strong)

; --- Verbatim / special blocks ----------------------------------------------
(verbatim_marker) @keyword
(verbatim body: (block) @markup.raw.block)
; a `%` comment paragraph is not typeset
(comment) @comment
; cells with a `$` or `#` spec hold raw math or verbatim text
(raw_cell_content (raw_text) @markup.raw)
(include_directive) @keyword.import

; --- Commands ----------------------------------------------------------------
(command name: (_) @function.builtin)
(command_args) @variable.parameter
(inline_args) @variable.parameter

; --- Inline markup -----------------------------------------------------------
(bold) @markup.strong
(italic) @markup.italic
(underline) @markup.underline
(smallcaps) @markup.italic
(math (math_content) @markup.math)
(inline_verb (verb_content) @markup.raw)

(link (link_content) @markup.link.url)
(reference (ref_label) @markup.link.label)
(footnote) @comment.note

(symbol) @constant.builtin
(escape) @string.escape

; --- Macros ------------------------------------------------------------------
; `define name [inline]` and the text of the macro.  A use of a macro of blocks
; is an ordinary `command` and a use without arguments looks like a symbol:
; the grammar does not know the names that a document defines.
"define" @keyword.directive
((command name: (_) @keyword.directive)
 (#eq? @keyword.directive "enddefine"))
(macro_name) @function.macro
(macro_kind) @keyword
(macro_definition body: (block) @markup.raw.block)
(macro_use (symbol) @function.macro)
(macro_text) @variable.parameter

; --- Citations ---------------------------------------------------------------
; \cite{keys|note} and \nocite{keys}, and the command that lists the entries
(citation_open) @function.builtin
(ref_open) @function.builtin
(cite_keys) @constant
(cite_note) @string
((command name: (_) @keyword.directive)
 (#eq? @keyword.directive "bibliography"))

; --- Delimiters --------------------------------------------------------------
[
  "**"
  "*"
  "_"
  "//"
  "$"
  "@"
  "#"
  "!"
] @punctuation.delimiter

[
  "\\@"
  "\\#"
  "\\!"
  "\\["
  "\\{"
  "\\<"
  "\\("
  "\\^"
  "\\^^"
] @punctuation.bracket
