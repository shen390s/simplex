#!/usr/bin/env python3
"""Throw junk at the grammar: it must never crash or hang.

usage: robust.py COUNT [SEED]

Documents are random lines made of the control symbols and punctuation of the
language, like the fuzz test of the Haskell side.  Most of them are not valid
Simplex.  The parser has to return a tree for every one of them, within a time
limit, without a signal or a non-zero exit status.
"""
import random
import subprocess
import sys
import tempfile
import os

CONTROLS = ["=", "==", "===", "!!", ".", ":=", ":-", "*", "**", "***", "+", "++", "-", "--", "---",
            "----", ":", "::", "->", ">", ">#", ">+", ">-", ">=", ">@", ">X", ">^", ">_", ">L2", ">$",
            ".code", ".python", ".math", ".latex", ".comment", ".section", ".part", ".#", ".%", ".$",
            "#include", "#code", "@title", "@cjk", "@preamble", "?", "~", "|", "%", "=>", "<=>"]
COMMANDS = ["newpage", "lipsum", "image", "label", "columns", "figure", "foo", "reset"]
FRAGMENTS = ["word", "x", "1", "*", "**", "_", "__", "$", "$$", "\\", "\\\\", "//", "///", "#", "@",
             "<", ">", "\\<", "\\(", "\\[", "\\{", "[", "]", "{", "}", "(", ")", "%", "&", "~", "^",
             "|", "`", "'", '"', "--", "...", "!", "\t", "  ", "=>", "->", "::", ":=", "\\alpha",
             "$x^2$", "\\@a@", "\\^n^", "\\[u t]", "\\<l>", "ä", "中"]


def line(r):
    kind = r.randint(0, 9)
    frags = " ".join(r.choice(FRAGMENTS) for _ in range(r.randint(0, 6)))
    if kind == 0:
        return ""
    if kind == 1:
        return r.choice(COMMANDS) + " " + frags
    if kind == 2:
        return r.choice(CONTROLS)
    if kind == 3:
        return "    " + frags
    return r.choice(CONTROLS) + r.choice([" ", "  ", "   ", "\t", ""]) + frags


def document(r):
    eol = r.choice(["\n", "\n", "\r\n"])
    text = eol.join(line(r) for _ in range(r.randint(1, 14)))
    return text + ("" if r.random() < 0.3 else eol)


def main():
    count = int(sys.argv[1])
    seed = int(sys.argv[2]) if len(sys.argv) > 2 else 1
    bad = []
    with tempfile.TemporaryDirectory() as tmp:
        for i in range(count):
            text = document(random.Random(seed * 7919 + i))
            path = os.path.join(tmp, "junk.simplex")
            with open(path, "w", encoding="utf-8", newline="") as f:
                f.write(text)
            try:
                p = subprocess.run(["tree-sitter", "parse", "--quiet", "--timeout", "3000000", path],
                                   capture_output=True, text=True, timeout=20)
                if p.returncode < 0 or "timed out" in (p.stdout + p.stderr).lower():
                    bad.append((i, "signal/timeout %s" % p.returncode, text))
            except subprocess.TimeoutExpired:
                bad.append((i, "hang (killed after 20 s)", text))
    print("robustness: %d junk documents, seed %d, %d problem(s)" % (count, seed, len(bad)))
    for i, why, text in bad[:5]:
        print("--- case %d: %s\n%r" % (i, why, text))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
