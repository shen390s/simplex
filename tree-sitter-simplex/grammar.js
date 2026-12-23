/**
 * @file Tree-sitter grammar for the Simplex (Simple LaTeX) document format.
 *
 * Simplex is line-oriented and indentation-based. This grammar mirrors the
 * lexer/parser in src/Simplex/Parser.hs:
 *
 *   - A line whose first column holds a non-alphabetic character starts a
 *     CONTROL token (e.g. `.`, `=`, `==`, `!!`, `*`, `+`, `-`, `:`, `>@`,
 *     `@title`, `#include`). Control commands live in column 0; the text that
 *     belongs to them is indented on the following lines (a BLOCK).
 *   - A line whose first column is alphabetic is a COMMAND (e.g. `newpage`,
 *     `lipsum 2`, `image zebra.jpg`).
 *   - A BLOCK is the indented text gathered up to the next blank line.
 *   - `@name` + block  -> a global declaration / document property.
 *   - `.name`          -> a special/verbatim block (`.code`, `.math`, ...).
 *   - `>` prefixed     -> table rows and cells.
 *   - `*`, `**`, `***`, ... / `+`, `++`, ... / `-`, `--`, ... are list items;
 *     the number of characters is the nesting depth (items are not nested in
 *     the tree, the marker text carries the depth).
 *   - CR LF line endings are accepted (a carriage return is white space).
 *
 * Indentation and blank-line boundaries are resolved by the external scanner
 * in src/scanner.c, which produces the tokens declared in `externals`.
 */

module.exports = grammar({
  name: 'simplex',

  externals: $ => [
    $._block_text,   // an indented text block (one or more indented lines)
    $._block_end,    // blank line / dedent terminating a block
    $._newline,      // significant end of a control/command line
    $._error_sentinel,
  ],

  extras: $ => [/[ \t\r]/],

  word: $ => $._command_name,

  conflicts: $ => [],

  // The lexer prefers longer anonymous tokens, so `**` beats `*`, `::` beats
  // `:`, `:=`/`:-` beat `:`, `->` beats `-`/`--`, `//` etc. Block-owning rules
  // are right-associative so a trailing block attaches to its introducer.

  rules: {
    document: $ => repeat(
      choice(
        $.property,
        $._block,
        $._blank_line,
      ),
    ),

    _blank_line: $ => $._block_end,

    // ---------------------------------------------------------------------
    // Global declarations: `@name` followed by an indented block.
    // e.g.  @title / @authors / @preamble / @margins 3cm 4cm ...
    // ---------------------------------------------------------------------
    property: $ => prec.right(seq(
      field('name', $.property_name),
      optional(field('args', $.inline_args)),
      $._newline,
      optional(field('value', $.block)),
    )),

    property_name: $ => /@[A-Za-z][A-Za-z0-9_-]*/,

    // Arguments that trail a declaration/control marker on the same line,
    // e.g. `@pagestyle fancy`, `@margins 3cm 4.5cm 3cm 4.5cm`, `= Heading`.
    inline_args: $ => /[^\r\n]+/,

    // ---------------------------------------------------------------------
    // Blocks introduced by a control marker or a bare command.
    // ---------------------------------------------------------------------
    _block: $ => choice(
      $.heading,
      $.paragraph_arrow,
      $.define,
      $.remark,
      $.advise,
      $.itemize,
      $.enumerate,
      $.description,
      $.describe_items,
      $.verbatim,
      $.table,
      $.horizontal_rule,
      $.comment,
      $.include,
      $.macro_definition,
      $.command,
      $.paragraph,
    ),

    // Headings: = / == / === (sections) and !! / !!! (chapter / part), and the
    // word aliases .section .subsection .subsubsection .chapter .part.  The
    // aliases have a higher precedence than the verbatim marker `.name`.
    heading: $ => prec.right(seq(
      field('marker', alias(
        choice(
          '=', '==', '===', '!!', '!!!',
          // The alias must be followed by white space (which is part of the
          // token), or `.sectionx` would be read as `.section` and an `x`.
          token(prec(1, /\.(part|chapter|section|subsection|subsubsection)[ \t]/)),
        ),
        $.heading_marker,
      )),
      choice(
        seq(
          field('title', $.inline_text),
          $._newline,
          optional(choice($.block, $._block_end)),
        ),
        seq($._newline, $.block),
      ),
    )),

    // A comment paragraph: `%` and its text, which is not typeset.
    comment: $ => prec.right(seq(
      alias('%', $.comment_marker),
      optional(field('text', $.comment_text)),
      $._newline,
      optional(field('body', $.block)),
    )),
    comment_text: $ => /[^\r\n]+/,

    // Special arrow paragraphs: => <= <=> =!> <!= <!>
    paragraph_arrow: $ => prec.right(seq(
      field('marker', alias(
        choice('=>', '<=', '<=>', '=!>', '<!=', '<!>'),
        $.arrow_marker,
      )),
      field('text', $.inline_text),
      $._newline,
      optional($.block),
    )),

    // `:=` define paragraph (word: text) and `:-` remark paragraph.
    define: $ => prec.right(seq(
      ':=',
      choice(
        seq(
          field('term', $.term),
          optional(seq(':', field('text', $.inline_text))),
          $._newline,
          optional($.block),
        ),
        seq($._newline, $.block),
      ),
    )),

    remark: $ => prec.right(seq(
      ':-',
      choice(
        seq(
          field('term', $.term),
          optional(seq(':', field('text', $.inline_text))),
          $._newline,
          optional($.block),
        ),
        seq($._newline, $.block),
      ),
    )),

    term: $ => /(\\:|[^:\r\n])+/,

    // Advise items: one or more `->` lines.
    advise: $ => prec.right(repeat1($.advise_item)),
    advise_item: $ => prec.right(seq(
      '->',
      field('text', $.block_or_line),
      optional($._block_end),
    )),

    // Itemize: `*`, `**`, `***`, ... The number of stars is the nesting depth.
    itemize: $ => prec.right(repeat1($.item_bullet)),
    item_bullet: $ => prec.right(seq(
      field('marker', alias(token(/\*+/), $.item_marker)),
      field('text', $.block_or_line),
      optional($._block_end),
    )),

    // Enumerate: `+`, `++`, ... and `-`, `--`, ... (`-` is numbered, like `+`).
    // The four-dash rule `----` is a separate token with a higher precedence.
    enumerate: $ => prec.right(repeat1($.item_number)),
    item_number: $ => prec.right(seq(
      field('marker', alias(token(choice(/\++/, /-+/)), $.item_marker)),
      field('text', $.block_or_line),
      optional($._block_end),
    )),

    // Description lists: `:` (single) and `::` (describe items).
    description: $ => prec.right(repeat1($.description_item)),
    description_item: $ => prec.right(seq(
      ':',
      field('text', $.block_or_line),
      optional($._block_end),
    )),

    describe_items: $ => prec.right(repeat1($.describe_item)),
    describe_item: $ => prec.right(seq(
      '::',
      field('text', $.block_or_line),
      optional($._block_end),
    )),

    // ---------------------------------------------------------------------
    // Verbatim / special blocks: `.name` + indented block.
    // Also `.#`, `.@`, `.%`, `.$`, `.!` shortcuts and the bare `.` paragraph.
    // The hashbang form `#name file` loads a file and is treated the same.
    // ---------------------------------------------------------------------
    verbatim: $ => prec.right(seq(
      field('kind', $.verbatim_marker),
      optional(field('args', $.inline_args)),
      $._newline,
      optional($._block_end),
      repeat(field('body', $.block)),
    )),

    verbatim_marker: $ => token(choice(
      seq('.', /[A-Za-z][A-Za-z0-9$]*/),   // .code, .math, .digraph, .code$ ...
      '.#',
      '.@',
      '.%',
      '.$',
      '.!',
    )),

    // Hashbang include-like directives: #include, #image, #code file ...
    include: $ => prec.right(seq(
      field('directive', $.include_directive),
      optional(field('target', $.inline_args)),
      $._newline,
      optional($.block),
    )),
    include_directive: $ => /#[A-Za-z][A-Za-z0-9$]*/,

    // ---------------------------------------------------------------------
    // Tables. All lines start with `>`.
    // ---------------------------------------------------------------------
    table: $ => prec.right(repeat1($._table_line)),

    _table_line: $ => choice(
      $.table_def,        // >@ / >X
      $.table_caption,    // >^ / >_
      $.table_rule,       // >+ / >- / >=
      $.table_cell,       // > / >! / >$ / >#  and cell specifiers
    ),

    table_def: $ => prec.right(seq(
      field('marker', alias(choice('>@', '>X'), $.table_marker)),
      field('format', $.inline_text),
      $._newline,
      optional($._block_end),
    )),

    table_caption: $ => prec.right(seq(
      field('marker', alias(choice('>^', '>_'), $.table_marker)),
      field('text', $.inline_text),
      $._newline,
      optional($._block_end),
    )),

    table_rule: $ => prec.right(seq(
      field('marker', alias(choice('>+', '>-', '>='), $.table_rule_marker)),
      $._newline,
      optional($._block_end),
    )),

    // A cell: `>` optionally followed by a spec such as `!`, `$`, `#`, `L`,
    // `R`, `C`, digits, colours (`red`), spans (`2,3`), and border bars `|`.
    //
    // A cell may be empty (`>`, `>red`, `>C|`).  A spec that contains `$` or
    // `#` makes the content raw text (math or verbatim), as in the Haskell
    // cell types, so it is not read as inline markup: `>$ \sum_{i=1}^n`,
    // `>#  *`.
    table_cell: $ => prec.right(seq(
      '>',
      choice(
        seq(
          field('spec', alias($.raw_cell_spec, $.cell_spec)),
          choice(field('content', $.raw_cell_content), seq($._newline, optional($.block))),
        ),
        seq(
          optional(field('spec', $.cell_spec)),
          choice(field('content', $.block_or_line), seq($._newline, optional($.block))),
        ),
      ),
      optional($._block_end),
    )),

    raw_cell_content: $ => prec.right(choice(
      seq($.raw_text, $._newline, optional($.block)),
      $.block,
    )),
    raw_text: $ => /[^\r\n]+/,

    // e.g. |2L|, ,4, red, 2yellow|, $, #, !, C
    // Higher precedence than the inline `$`/`#`/`!` delimiters so that a spec
    // immediately after `>` (e.g. `>$`, `>!`, `>#`) is taken as the cell spec
    // rather than opening inline math/verbatim, which otherwise produces a
    // parse error for `>$` cells.
    cell_spec: $ => token.immediate(prec(3, /[^\s\r\n][^\s\r\n]*/)),

    // A spec containing `$` or `#`: the cell content is raw text.
    raw_cell_spec: $ => token.immediate(prec(4, /[^\s\r\n]*[$#][^\s\r\n]*/)),

    // ---------------------------------------------------------------------
    // Plain paragraph: `.` marker or bare indented text.
    // ---------------------------------------------------------------------
    paragraph: $ => prec.right(choice(
      seq('.', optional($.inline_text), $._newline, optional(field('text', $.block))),
      $.block,
    )),

    horizontal_rule: $ => seq(alias($._rule_line, $.rule_marker)),

    // `----` and the end of its line, as one token: longer than the list
    // marker `----` of `---- text`, so only a line of four dashes is a rule.
    _rule_line: $ => token(prec(1, /----[ \t\r]*\n/)),

    // ---------------------------------------------------------------------
    // Bare commands (column-0 alphabetic line): `newpage`, `lipsum 2`, ...
    // ---------------------------------------------------------------------
    command: $ => seq(
      field('name', alias($._command_name, $.command_name)),
      optional(field('args', $.command_args)),
      $._newline,
    ),

    _command_name: $ => /[A-Za-z][A-Za-z0-9_-]*/,
    command_args: $ => /[^\r\n]+/,

    // A macro definition: the command `define`, the name of the macro, the
    // word `inline` for a macro that is used inside a line of text, the word
    // `latex` or `html` for a text that is for one backend, and the
    // text of the macro as the indented block after it.  A macro of blocks is
    // used like any command (a `command` node: the grammar does not know the
    // names that a document defines); an inline macro is used like a symbol
    // (see `macro_use`).
    macro_definition: $ => prec.right(seq(
      'define',
      optional(field('name', alias($._command_name, $.macro_name))),
      repeat(field('kind', alias(choice('inline', 'latex', 'html'), $.macro_kind))),
      $._newline,
      optional(field('body', $.block)),
    )),

    // ---------------------------------------------------------------------
    // Block text (indented, possibly multi-line) vs. a single inline line.
    // ---------------------------------------------------------------------
    block_or_line: $ => prec.right(choice(
      seq(field('inline', $.inline_text), $._newline, optional($.block)),
      $.block,
    )),

    // An indented text block. The external scanner consumes the indented
    // lines as a single opaque token; inline markup inside a block is not
    // sub-parsed (only same-line `inline_text` after a marker is).
    block: $ => prec.right(seq(
      $._block_text,
      optional($._block_end),
    )),

    // ---------------------------------------------------------------------
    // Inline markup used inside text and blocks.
    // ---------------------------------------------------------------------
    inline_text: $ => repeat1($.inline),

    inline: $ => choice(
      $.bold,          // **...**
      $.italic,        // *...*
      $.underline,     // _..._
      $.smallcaps,     // //...//
      $.math,          // $...$
      $.inline_verb,   // \@...@  \#...#  \!...!
      $.escape,        // \x
      $.link,          // \[url desc]  \{url desc}
      $.reference,     // \<label>  \(label)
      $.footnote,      // \^...^  \^^...^
      $.citation,      // \cite{keys|note}, \nocite{keys}
      $.macro_use,     // \name{arg|arg}: a symbol with arguments
      $.symbol,        // \alpha etc.
      $.text,
      $._literal,      // a marker followed by a space is just that character
      $._stray,        // a lone special char that starts no construct
    ),

    // An unclosed marker runs to the end of the text, like an unclosed TeX
    // group, so the closing marker is optional.
    bold: $ => prec.right(seq('**',
      repeat1(choice(alias($._italic_in_bold, $.italic), alias(/[^*\r\n]+/, $.text_content))),
      optional(alias($._bold_end, '**')))),
    italic: $ => prec.right(seq('*',
      repeat1(choice(alias($._bold_in_italic, $.bold), alias(/[^*\r\n]+/, $.text_content))),
      optional(alias($._italic_end, '*')))),

    // A span inside the other kind.  The opening marker is a token of its own
    // with the same precedence as the closing markers, so that the longest
    // match wins: inside `*...*` a `**` opens bold, a lone `*` closes the
    // emphasis; inside `**...**` a lone `*` opens emphasis and `**` closes.
    _italic_in_bold: $ => prec.right(seq(alias($._italic_open_nested, '*'),
      repeat1(choice(alias($._bold_in_italic, $.bold), alias(/[^*\r\n]+/, $.text_content))),
      optional(alias($._italic_end, '*')))),
    _bold_in_italic: $ => prec.right(seq(alias($._bold_open_nested, '**'),
      repeat1(choice(alias($._italic_in_bold, $.italic), alias(/[^*\r\n]+/, $.text_content))),
      optional(alias($._bold_end, '**')))),
    underline: $ => prec.right(seq('_', alias(/[^_\r\n]+/, $.text_content), optional(alias($._underline_end, '_')))),
    smallcaps: $ => prec.right(seq('//', alias(/([^\/\r\n]|\/[^\/\r\n])+/, $.text_content), optional(alias($._smallcaps_end, '//')))),
    math: $ => prec.right(seq('$', alias(/[^$\r\n]*/, $.math_content), optional(alias($._math_end, '$')))),

    // The closing markers.  They have a higher precedence than the "marker
    // followed by a space" tokens below, so `**bold** and` closes the span
    // and does not read `** ` as literal text.
    _bold_end:      $ => token(prec(3, '**')),
    _italic_end:    $ => token(prec(3, '*')),
    _underline_end: $ => token(prec(3, '_')),
    _smallcaps_end: $ => token(prec(3, '//')),
    _math_end:      $ => token(prec(3, '$')),
    _italic_open_nested: $ => token(prec(3, '*')),
    _bold_open_nested:   $ => token(prec(3, '**')),

    inline_verb: $ => choice(
      seq('\\@', alias(/[^@\r\n]*/, $.verb_content), '@'),
      seq('\\#', alias(/[^#\r\n]*/, $.verb_content), '#'),
      seq('\\!', alias(/[^!\r\n]*/, $.verb_content), '!'),
    ),

    // Footnotes: \^text^  and  \^^url text^
    footnote: $ => choice(
      seq('\\^^', alias(/[^^\r\n]*/, $.footnote_content), '^'),
      seq('\\^', alias(/[^^\r\n]*/, $.footnote_content), '^'),
    ),

    // Hyperlinks: \[url desc]  and  \{url desc}
    link: $ => choice(
      seq('\\[', alias(/[^\]\r\n]*/, $.link_content), ']'),
      seq('\\{', alias(/[^}\r\n]*/, $.link_content), '}'),
    ),

    // References: \<label>  (\ref) and  \(label)  (\pageref), and the
    // forms of TeX, \ref{label} and \eqref{label}
    reference: $ => choice(
      seq('\\<', alias(/[^>\r\n]*/, $.ref_label), '>'),
      seq('\\(', alias(/[^)\r\n]*/, $.ref_label), ')'),
      seq(alias(choice('\\ref{', '\\eqref{'), $.ref_open), alias(/[^}\r\n]*/, $.ref_label), '}'),
    ),

    // A citation: the keys of entries of the bibliography (separated by
    // commas) and a note after a bar; or the entries that are only listed.
    // The opening token is longer than the symbol `\cite`, so it wins.
    citation: $ => seq(
      field('open', alias(choice('\\cite{', '\\nocite{'), $.citation_open)),
      optional(field('keys', alias(/[^}|\r\n]+/, $.cite_keys))),
      optional(seq('|', field('note', alias(/[^}\r\n]*/, $.cite_note)))),
      '}',
    ),

    // The use of an inline macro that has arguments: a symbol and braces
    // right after it.  A use without arguments looks like a symbol, and the
    // grammar cannot tell the two apart (the document defines the names).
    macro_use: $ => seq($.symbol, $.macro_arguments),
    macro_arguments: $ => seq(
      token.immediate(prec(3, '{')),
      repeat($._macro_item),
      '}',
    ),
    _macro_item: $ => choice(
      alias(/[^{}\\\r\n]+/, $.macro_text),
      $.macro_group,
      $.macro_use,
      $.symbol,
      $.escape,
      $.link,
      $.inline_verb,
    ),
    macro_group: $ => seq('{', repeat($._macro_item), '}'),

    // A LaTeX-style symbol command like \alpha, \Rightarrow, \sum.
    symbol: $ => token(seq('\\', /[A-Za-z]+/)),

    // A backslash escape of a special character. Excludes the characters that
    // open inline constructs (@ # ! [ { < ( ^) so those rules win, and excludes
    // letters (which form `symbol`). Matches e.g. \$ \* \_ \\ \. \, and \ space.
    escape: $ => token(prec(1, seq('\\', /[^A-Za-z@#!\[{<(^\r\n]/))),

    // A run of ordinary characters that carry no inline meaning. Stops before
    // any character that could begin another inline construct so those rules
    // get a chance to match.
    text: $ => token(prec(-1, /[^*_\/$\\\r\n]+/)),

    // `* `, `** `, `_ `, `// ` and `$ `: a marker followed by a space has no
    // special meaning (the space is dropped when typeset).  Longer than the
    // plain marker tokens, so it wins over them.
    _literal: $ => alias(token(prec(2, choice('** ', '* ', '_ ', '// ', '$ '))), $.text),

    // A single special character that did not begin a valid inline construct
    // (e.g. a stray `*` or `/`). Lowest priority so real constructs win.
    _stray: $ => alias(token(prec(-2, /[*_\/$\\]/)), $.text),
  },
});
