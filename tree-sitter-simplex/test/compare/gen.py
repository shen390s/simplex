#!/usr/bin/env python3
"""Generate well-formed Simplex documents, one file per seed.

usage: gen.py OUTDIR COUNT [SEED]

The documents use every kind of block the language has, with random content.
They are meant for `compare.py`: both parsers must find the same blocks.
"""
import random
import sys

WORDS = ["alpha", "beta", "gamma", "delta", "text", "more", "some", "words", "and", "of"]
INLINE = ["*em*", "**bold**", "_under_", "//caps//", "$x^2$", "\\alpha", "\\[http://a.b/c link]",
          "\\{http://a.b/}", "\\<sec:a>", "\\(sec:a)", "\\^a note^", "\\@verb@", "\\#v#", "->", "...",
          "f(x)", "2 * 3", "100%", "a&b", "~", "{x}"]


def words(r, lo=1, hi=8):
    out = []
    for _ in range(r.randint(lo, hi)):
        out.append(r.choice(INLINE) if r.random() < 0.15 else r.choice(WORDS))
    return " ".join(out)


def padded(marker, text):
    """A control symbol and its text, with the text at column 4 or later."""
    return marker + " " * max(1, 4 - len(marker)) + text


def heading(r):
    if r.random() < 0.3:
        marker = r.choice([".part", ".chapter", ".section", ".subsection", ".subsubsection"])
        form = r.choice([0, 0, 1])          # the alias needs its title on its own line
    else:
        marker = r.choice(["=", "==", "===", "!!", "!!!"])
        form = r.randint(0, 2)
    if form == 0:
        return padded(marker, words(r, 1, 4)) + "\n\n"
    if form == 1:      # the heading takes the indented line below it
        return padded(marker, words(r, 1, 4)) + "\n    " + words(r, 1, 4) + "\n\n"
    return marker + "\n    " + words(r, 1, 4) + "\n\n"     # the title on the next line


def paragraph(r):
    form = r.randint(0, 3)
    lines = [words(r) for _ in range(r.randint(1, 3))]
    if form == 3:      # text that starts with a non-ASCII character, not indented
        first = r.choice(["\u4e2d\u6587", "\u00e9t\u00e9", "\u201cquoted\u201d", "\u00fcber"])
        return first + " " + lines[0] + "\n\n"
    if form == 0:
        return padded(".", lines[0]) + "\n" + "".join("    " + l + "\n" for l in lines[1:]) + "\n"
    if form == 1:
        return "".join("    " + l + "\n" for l in lines) + "\n"
    return "." + "\n" + "".join("    " + l + "\n" for l in lines) + "\n"


def lst(r):
    char = r.choice("*+-")
    depth, out = 0, []
    for _ in range(r.randint(1, 6)):
        # a list starts at the first level; later items go at most one level deeper
        depth = r.randint(1, depth + 1)
        out.append(padded(char * depth, words(r, 1, 4)) + "\n")
    return "".join(out) + "\n"


def description(r):
    marker = r.choice([":", "::"])
    return "".join(padded(marker, "%s: %s" % (r.choice(WORDS), words(r, 1, 5))) + "\n"
                   for _ in range(r.randint(1, 3))) + "\n"


def advise(r):
    return "".join(padded("->", words(r, 1, 5)) + "\n" for _ in range(r.randint(1, 2))) + "\n"


def define(r):
    text = "%s: %s" % (r.choice(WORDS), words(r, 1, 5))
    if r.random() < 0.3:
        return r.choice([":=", ":-"]) + "\n    " + text + "\n\n"
    return padded(r.choice([":=", ":-"]), text) + "\n\n"


def verbatim(r):
    name = r.choice([".code", ".python", ".haskell", ".verbatim", ".math", ".latex", ".comment",
                     ".#", ".@", ".$", ".!", ".%", ".digraph", ".table"])
    body = "\n".join("".join("    " + r.choice(["x = 1", "f(x) -> y", "  nested", "a_b *c*"]) + "\n"
                             for _ in range(r.randint(1, 3)))
                     for _ in range(r.randint(1, 3)))
    return name + "\n" + body + "\n"


def command(r):
    c = r.choice(["newpage", "lipsum 2", "image a.png", "columns 2", "endcolumns", "colbreak",
                  "tableofcontents", "figure", "caption Some caption", "endfigure",
                  "image-width 5cm", "bold", "reset", "label sec:a", "parindent 0pt"])
    return c + ("\n" if r.random() < 0.3 else "\n\n")


def table(r):
    out = []
    if r.random() < 0.5:
        out.append(padded(">@", r.choice(["l|c", "lcr", "rm{10cm}"])) + "\n")
    for _ in range(r.randint(1, 3)):
        for _ in range(r.randint(1, 4)):
            spec = r.choice(["", "", "L", "R", "C", "!", "$", "#", "2", ",2", "red", "C|", "|2|",
                             "yellow,2"])
            raw = ("$" in spec) or ("#" in spec)
            text = r.choice(["x^2", "*", "a_b", ">_"]) if raw else words(r, 0, 3)
            out.append(padded(">" + spec, text).rstrip() + "\n")
        out.append(r.choice([">+", ">-", ">="]) + "\n")
    return "".join(out) + "\n"


def rule(r):
    return "----\n\n"


def comment(r):
    return padded("%", words(r, 1, 4)) + "\n\n"


def arrow(r):
    return padded(r.choice(["=>", "<=", "<=>", "=!>", "<!=", "<!>"]), words(r, 1, 4)) + "\n\n"


def directive(r):
    form = r.randint(0, 2)
    if form == 0:
        return "@title " + words(r, 1, 4) + "\n\n"
    if form == 1:
        return "@authors\n    " + words(r, 1, 3) + "\n\n"
    return "@cjk\n\n"


def include(r):
    return r.choice(["#include other.simplex", "#code file.txt", "#image pic.png"]) + "\n\n"


KINDS = [heading, paragraph, paragraph, paragraph, lst, lst, description, advise, define,
         verbatim, command, command, table, rule, comment, arrow, directive, include]


def document(r):
    return "".join(r.choice(KINDS)(r) for _ in range(r.randint(1, 12)))


def main():
    out, count = sys.argv[1], int(sys.argv[2])
    seed = int(sys.argv[3]) if len(sys.argv) > 3 else 1
    import os
    os.makedirs(out, exist_ok=True)
    for i in range(count):
        with open(os.path.join(out, "gen%04d.simplex" % i), "w", encoding="utf-8") as f:
            f.write(document(random.Random(seed * 100003 + i)))


if __name__ == "__main__":
    main()
