#!/usr/bin/env python3
"""Do the EBNF grammar, the parser, the tree-sitter grammar and the manual agree?

Takes the control symbols written in `doc/grammar.ebnf` and checks, for each:

* the Haskell translator knows it (no "unknown block" warning for it);
* `tree-sitter-simplex/grammar.js` has it;
* the manual mentions it.

And the other way round: the control symbols the parser and the translator
match on must all be in the EBNF.  Exit status 1 when anything differs.

    tests/tools/check-grammar.py [--simplex PATH]
"""
import argparse
import os
import re
import subprocess
import sys
import tempfile

EBNF = "doc/grammar.ebnf"
GRAMMAR_JS = "tree-sitter-simplex/grammar.js"
MANUAL = "doc/Simplex.simplex"
RULES = ("heading-symbol", "symbol", "table-symbol")

# Symbols that the tree-sitter grammar writes as a pattern, not as a string.
IN_GRAMMAR_AS_PATTERN = {
    ".section": r"section", ".subsection": r"subsection", ".subsubsection": r"subsubsection",
    ".chapter": r"chapter", ".part": r"part",
    "----": r"/----[",                             # the rule line is one token
}


def read(path):
    with open(path, encoding="utf-8") as f:
        return f.read()


def rules(text):
    """The rules of an EBNF file as {name: body}, comments removed."""
    text = re.sub(r"\(\*.*?\*\)", "", text, flags=re.S)
    out = {}
    for m in re.finditer(r"^([a-z-]+)\s*=(.*?);\s*$", text, re.S | re.M):
        out[m.group(1)] = m.group(2)
    return out


def terminals(body):
    return re.findall(r'"((?:[^"\\]|\\.)*)"', body)


def translate(simplex, text):
    with tempfile.TemporaryDirectory(prefix="check-grammar-") as d:
        path = os.path.join(d, "t.simplex")
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)
        r = subprocess.run([simplex, "-d", "-p", path], capture_output=True, timeout=60, cwd=d)
        return r.stdout.decode("utf-8", "replace"), r.stderr.decode("utf-8", "replace")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--simplex", default=os.environ.get("SIMPLEX", "simplex"))
    args = ap.parse_args()

    rs = rules(read(EBNF))
    grammar_js = read(GRAMMAR_JS)
    manual = read(MANUAL)
    parser = read("src/Simplex/Parser.hs")
    totex = read("src/Simplex/ToTeX.hs")

    listed = set()
    for name in RULES:
        listed |= set(terminals(rs[name]))
    # list symbols: the base characters
    listed |= {"*", "**", "+", "++", "-", "--"}
    bad = 0

    def complain(msg):
        nonlocal bad
        bad += 1
        print("  " + msg)

    print("symbols in the EBNF: %d" % len(listed))
    for sym in sorted(listed):
        out, err = translate(args.simplex, "%s   text\n\n    more\n" % sym)
        if re.search(r"unknown (block|command)|Unknown", err + out):
            complain("%-12s the translator does not know it" % sym)
        if sym in IN_GRAMMAR_AS_PATTERN:
            if IN_GRAMMAR_AS_PATTERN[sym] not in grammar_js:
                complain("%-12s not in grammar.js" % sym)
        elif sym in ("*", "**", "+", "++", "-", "--"):
            pass                                    # a pattern: /\*+/, /\++/, /-+/
        elif ("'%s'" % sym) not in grammar_js and ("'%s'" % sym.replace("\\", "\\\\")) not in grammar_js:
            complain("%-12s not in grammar.js" % sym)
        if sym not in manual:
            complain("%-12s not mentioned in the manual" % sym)

    # the other direction: symbols matched in the parser and the translator
    seen = set(re.findall(r'^\s*"([^" a-zA-Z0-9]{1,4})"\s*->', parser, re.M))
    seen |= set(re.findall(r'BAny "([^"]+)"', totex))
    seen |= set(re.findall(r'TControl "([^" a-zA-Z0-9]+)"', parser))
    for sym in sorted(seen - listed):
        if sym in ("", "#", "@"):
            continue
        complain("%-12s matched by the parser or translator, not in the EBNF" % sym)

    print("%d difference(s)" % bad)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
