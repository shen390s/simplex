#!/usr/bin/env python3
"""Does the manual describe exactly what the code implements?

Compares the reference part of `doc/Simplex.simplex` (the entries written as
`::  name:`) with the names found in the Haskell sources, in both
directions, for four kinds of names: blocks (`.name`), directives (`@name`),
lengths and commands.  Exit status 1 when anything differs.

Run it from the repository root:  tests/tools/check-docs.py

Names that exist on purpose in only one place are listed in EXPECTED below,
each with the reason.
"""
import re
import sys

MANUAL = "doc/Simplex.simplex"
SRC = {n: open("src/Simplex/%s.hs" % n, encoding="utf-8").read()
       for n in ("Config", "Parser", "Specials", "Styles")}
# the warnings and checks are in ToTeX, the LaTeX writer in Backend/LaTeX
SRC["ToTeX"] = (open("src/Simplex/ToTeX.hs", encoding="utf-8").read()
                + open("src/Simplex/Backend/LaTeX.hs", encoding="utf-8").read()
                + open("src/Simplex/Backend/HTML.hs", encoding="utf-8").read())
SRC["simplex"] = open("src/simplex.hs", encoding="utf-8").read()

# (kind, name): why only one side has it
EXPECTED = {
    ("block", "error"): "internal block that reports a failed include or tool",
    ("directive", "crossref"): "a field of a BibTeX entry, not a directive",
}


def strings(text):
    return re.findall(r'"((?:[^"\\]|\\.)*)"', text)


def section(src, start, end=None):
    """The text from the line starting with `start` up to `end`."""
    i = src.index("\n" + start) + 1       # a definition, not an export list entry
    j = src.index(end, i) if end else len(src)
    return src[i:j]


# --- what the code implements ------------------------------------------------

def code_blocks():
    names = set()
    lb = section(SRC["ToTeX"], "listingBlocks =", "-- | The preamble and the start")
    names |= set(re.findall(r'\(\s*"([^"]+)"\s*,', lb))
    vn = section(SRC["ToTeX"], "verbatimNames =", "\n\n")
    for s in re.findall(r'\[("verbatim".*?)\]', vn, re.S):
        names |= set(strings(s))
    # `.chapter` and the other heading names are aliases of control symbols
    ca = section(SRC["Parser"], "convertAlias ::", "\n\n")
    names |= set(n[1:] for n in strings(ca) if n.startswith("."))
    names |= set(re.findall(r'graphviz\s+"([^"]+)"', SRC["Specials"]))
    names |= set(re.findall(r'rBlock\s*=\s*"([^"]+)"', SRC["Specials"]))
    return names


def code_directives():
    names = set()
    for f in ("ToTeX", "Config", "simplex"):
        names |= set(re.findall(r'lookup "([a-z-]+)"', SRC[f]))
    names |= set(re.findall(r'^\s*[,\[]?\s*\("([a-z-]+)",\s*number', SRC["ToTeX"], re.M))
    names |= set(re.findall(r'^\s*[,\[]?\s*\("([a-z-]+)",\s*\\v', SRC["ToTeX"], re.M))
    names |= set(re.findall(r'^\s*[,\[]?\s*\("([a-z-]+)",\s*\\v', SRC["ToTeX"], re.M))
    # margins and the document classes
    names |= set(re.findall(r'\("(margin[a-z-]*)",', SRC["ToTeX"]))
    dc = section(SRC["Config"], "documentClasses", "\n\n")
    names |= set(strings(dc))
    # the directives that are replaced before the document is read
    names |= set(re.findall(r'TControl "@([a-z-]+)"', SRC["Styles"]))
    return names


def code_lengths():
    kl = section(SRC["Config"], "knownLengths", "knownSymbols")
    return set(re.findall(r'\("([a-z]+)",\s*\(', kl))


def code_commands():
    names = set()
    kc = section(SRC["Config"], "knownCommands", "specialCommands")
    names |= set(strings(kc))
    sc = section(SRC["Config"], "specialCommands", "\n   ]")
    names |= set(re.findall(r'^\s*[=\[ ,]*"([A-Za-z-]+)"\s*~>', sc, re.M))
    # handled by the parser or the translator, not by the tables
    for n in ("ignore", "endignore", "noinclude", "endnoinclude", "float-barrier", "define", "enddefine"):
        if '"%s"' % n in SRC["Parser"] + SRC["ToTeX"] + SRC["Config"]:
            names.add(n)
    return names


# --- what the manual says ----------------------------------------------------

def manual_entries():
    """The `::  name:` entries of the manual, sorted into the four kinds."""
    kinds = {"block": set(), "directive": set(), "length": set(), "command": set()}
    lengths = code_lengths()
    text = open(MANUAL, encoding="utf-8").read()
    for m in re.finditer(r'^::\s+(\S+?)\s*:', text, re.M):
        name = m.group(1)
        if name.startswith("."):
            kinds["block"].add(name[1:])
        elif name.startswith("@"):
            kinds["directive"].add(name[1:])
        elif name.startswith("#"):
            continue                            # #include, #image
        elif name in lengths:
            kinds["length"].add(name)
        else:
            kinds["command"].add(name)
    # the three entries in the example list at the top are not reference
    for n in ("coffee", "demo", "psychopsilocybin"):
        kinds["command"].discard(n)
    return kinds


def main():
    code = {
        "block": code_blocks(),
        "directive": code_directives(),
        "length": code_lengths(),
        "command": code_commands(),
    }
    doc = manual_entries()
    bad = 0
    for kind in ("block", "directive", "length", "command"):
        only_code = sorted(n for n in code[kind] - doc[kind]
                           if (kind, n) not in EXPECTED)
        only_doc = sorted(n for n in doc[kind] - code[kind]
                          if (kind, n) not in EXPECTED)
        print("%-10s code %3d  manual %3d" % (kind, len(code[kind]), len(doc[kind])))
        for n in only_code:
            print("  in the code, not in the manual: %s" % n)
        for n in only_doc:
            print("  in the manual, not in the code: %s" % n)
        bad += len(only_code) + len(only_doc)
    # the directives the translator knows (it warns about all others) are the
    # documented ones
    listed = set(strings(section(SRC["Config"], "directiveFlags", "\n\n")))
    listed |= set(strings(section(SRC["Config"], "directiveValues", "\n\n")))
    listed |= set(strings(section(SRC["Config"], "documentClasses", "\n\n")))
    required = set(strings(section(SRC["Config"], "directiveRequired", "\n\n")))
    for n in sorted(listed ^ doc["directive"]):
        print("  directive lists in Config.hs and the manual disagree about: %s" % n)
        bad += 1
    for n in sorted(required - listed):
        print("  directiveRequired has a name that is not a directive: %s" % n)
        bad += 1
    print("%d difference(s)" % bad)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
