# Examples

Documents for the features of simplex. Build each one as shown at its top.

| File | Shows |
|---|---|
| `macros.simplex` | macros of blocks and of lines, per backend, `enddefine` |
| `citations.simplex`, `refs.bib` | `\cite`, `@bibliography`, `@bibstyle`, the list of references |
| `styles.simplex` | `@template`, `@htmlstyle`, `simplex --list-styles` |
| `diagrams.simplex` | Graphviz, gnuplot and PlantUML blocks (the tools must be installed) |
| `web.simplex` | HTML output split into files, with its own style rules |
| `mathml.simplex` | `@mathml`: formulas as MathML in HTML output |
| `typst.simplex` | one document for pdflatex, retex (`--retex=`) and Typst (`--type=typst-pdf`) |
| `user-commands.simplex`, `user-commands.conf` | commands of the user: programs that render a block |
| `ascii-table.simplex`, `fancy-page.simplex`, `symbols.simplex` | tables, page styles, the symbols |

`simplex --init TEMPLATE` writes a document to start from (`minimal`, `article`,
`report`, `letter`, `paper`, `book`, `macros`, `diagrams`, `web`).
