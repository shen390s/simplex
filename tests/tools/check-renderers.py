#!/usr/bin/env python3
"""Runs simplex on diagram blocks with the real tools, and checks the images.

The test suite only uses fake scripts for graphviz, gnuplot and the others, so
it cannot tell when a tool changes the way it is called.  This check renders
one block of each kind with the real program, as HTML (no TeX is needed), and
looks at the image that comes out: a JPEG for graphviz and gnuplot, a PNG for
the others.

    tests/tools/check-renderers.py --simplex PATH [--require NAME ...]

A tool that is not found is skipped, unless it is named with --require, which
makes it an error.  The names are: dot, gnuplot, plantuml, ditaa, mermaid, typst, retex
(for typst the check makes a PDF with --type=typst-pdf, from a document with a
table, math, a citation and the bibliography).

Where the tools are:

  dot, gnuplot   on PATH
  plantuml       SIMPLEX_JAVA (or `java' on PATH) and SIMPLEX_PLANTUML (the jar)
  ditaa          SIMPLEX_JAVA (or `java' on PATH) and SIMPLEX_DITAA (the jar)
  mermaid        `mmdc' on PATH (or SIMPLEX_MMDC)
  typst          `typst' on PATH (or SIMPLEX_TYPST)
  retex          `retex' on PATH (or SIMPLEX_RETEX), and a TeX Live (or its network)

Exit status 1 when a tool that was tried fails, or a required one is missing.
"""

import argparse
import os
import shutil
import subprocess
import sys
import tempfile

JPEG = b"\xff\xd8\xff"
PNG = b"\x89PNG\r\n\x1a\n"

# name: (block, text of the block, magic number of the image)
CASES = {
    "dot":      ("digraph", "a -> b -> c", JPEG),
    "gnuplot":  ("gnuplot", "plot sin(x)", JPEG),
    "plantuml": ("plantuml", "Alice -> Bob: Hello\nBob --> Alice: Hi", PNG),
    "ditaa":    ("ditaa", "+-----+\n| box |\n+-----+", PNG),
    "mermaid":  ("mermaid", "graph TD; A-->B; A-->C;", PNG),
}


def options_for(name):
    """The options that tell simplex where the tool is, or None when it is not there."""
    java = os.environ.get("SIMPLEX_JAVA") or shutil.which("java")
    if name == "dot":
        return [] if shutil.which("dot") else None
    if name == "gnuplot":
        return [] if shutil.which("gnuplot") else None
    if name == "plantuml":
        jar = os.environ.get("SIMPLEX_PLANTUML")
        return ["--java=" + java, "--plantuml=" + jar] if java and jar and os.path.exists(jar) else None
    if name == "ditaa":
        jar = os.environ.get("SIMPLEX_DITAA")
        return ["--java=" + java, "--ditaa=" + jar] if java and jar and os.path.exists(jar) else None
    if name == "mermaid":
        mmdc = os.environ.get("SIMPLEX_MMDC") or shutil.which("mmdc")
        return ["--mmdc=" + mmdc] if mmdc else None
    return None


def check(simplex, name, extra):
    block, text, magic = CASES[name]
    with tempfile.TemporaryDirectory(prefix="simplex-renderers-") as d:
        source = os.path.join(d, "t.simplex")
        with open(source, "w", encoding="utf-8") as f:
            f.write("=   %s\n\n.%s\n%s\n" % (name, block, "\n".join("    " + l for l in text.split("\n"))))
        r = subprocess.run([simplex, "--strict", "-f", "-t", "html"] + extra + ["t.simplex"],
                           cwd=d, capture_output=True, text=True, timeout=300)
        if r.returncode != 0:
            return "simplex failed (status %d): %s" % (r.returncode, (r.stdout + r.stderr).strip()[-400:])
        cache = os.path.join(d, ".simplex-cache")
        images = [f for f in os.listdir(cache)] if os.path.isdir(cache) else []
        images = [f for f in images if f.startswith("simplex-" + block + "-")]
        if len(images) != 1:
            return "expected one image of the block, found %r" % images
        with open(os.path.join(cache, images[0]), "rb") as f:
            head = f.read(len(magic))
        if head != magic:
            return "%s is not a %s image" % (images[0], "JPEG" if magic == JPEG else "PNG")
        page = open(os.path.join(d, "t.html"), encoding="utf-8").read()
        if "<img" not in page or images[0] not in page:
            return "the page does not show the image"
    return None


TYPST_DOC = """@title
    Typst check

@authors
    An Author

@bibliography refs

tableofcontents

=   Introduction
label sec:intro

    Some *emphasis*, **bold** and a link \\[http://example.org Example], a note\\^The note.^ and
    math $a^2 + b^2 = c^2$, see \\<sec:intro> and \\cite{a}.

*   an item
**  an item inside it

>@  lcr
>^  A table
>!  Item
>!  Amount
>!R Price
>-
>   Apples
>   3
>R  1.20
>-

.python
    print("hello")

.math
    \\frac{a}{b} = \\sum_{i=1}^n x_i

bibliography
"""

BIB = "@book{a, author = {Doe, J.}, title = {A Book}, publisher = {P}, year = 2000}\n"


def check_typst(simplex, typst):
    return check_document(simplex, ["-t", "typst-pdf", "--typst=" + typst], "t.typ")


def check_retex(simplex, retex):
    return check_document(simplex, ["-t", "pdf", "--retex=" + retex], "t.tex")


def check_document(simplex, extra, junk):
    with tempfile.TemporaryDirectory(prefix="simplex-renderers-") as d:
        with open(os.path.join(d, "t.simplex"), "w", encoding="utf-8") as f:
            f.write(TYPST_DOC)
        with open(os.path.join(d, "refs.bib"), "w", encoding="utf-8") as f:
            f.write(BIB)
        r = subprocess.run([simplex, "--strict", "-f"] + extra + ["t.simplex"],
                           cwd=d, capture_output=True, text=True, timeout=300)
        if r.returncode != 0:
            return "simplex failed (status %d): %s" % (r.returncode, (r.stdout + r.stderr).strip()[-600:])
        pdf = os.path.join(d, "t.pdf")
        if not os.path.exists(pdf):
            return "no t.pdf"
        with open(pdf, "rb") as f:
            if f.read(5) != b"%PDF-":
                return "t.pdf is not a PDF"
        if os.path.exists(os.path.join(d, junk)):
            return "%s was not cleaned up" % junk
    return None


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--simplex", default="simplex", help="the simplex program to test")
    ap.add_argument("--require", nargs="*", default=[], choices=sorted(CASES) + ["typst", "retex"],
                    help="tools that must be there")
    args = ap.parse_args()

    failed = 0
    for name in CASES:
        extra = options_for(name)
        if extra is None:
            if name in args.require:
                print("  FAIL %-9s required, but not found" % name)
                failed += 1
            else:
                print("  skip %-9s not found" % name)
            continue
        problem = check(args.simplex, name, extra)
        if problem:
            print("  FAIL %-9s %s" % (name, problem))
            failed += 1
        else:
            print("  PASS %-9s" % name)
    typst = os.environ.get("SIMPLEX_TYPST") or shutil.which("typst")
    if typst is None:
        if "typst" in args.require:
            print("  FAIL %-9s required, but not found" % "typst")
            failed += 1
        else:
            print("  skip %-9s not found" % "typst")
    else:
        problem = check_typst(args.simplex, typst)
        if problem:
            print("  FAIL %-9s %s" % ("typst", problem))
            failed += 1
        else:
            print("  PASS %-9s" % "typst")
    retex = os.environ.get("SIMPLEX_RETEX") or shutil.which("retex")
    if retex is None:
        if "retex" in args.require:
            print("  FAIL %-9s required, but not found" % "retex")
            failed += 1
        else:
            print("  skip %-9s not found" % "retex")
    else:
        problem = check_retex(args.simplex, retex)
        if problem:
            print("  FAIL %-9s %s" % ("retex", problem))
            failed += 1
        else:
            print("  PASS %-9s" % "retex")
    print("%d failure(s)" % failed)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
