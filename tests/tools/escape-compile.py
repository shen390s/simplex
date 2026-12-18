#!/usr/bin/env python3
"""Escaping completeness check: does plain text always give LaTeX that compiles?

An exploration script, not part of CI (it needs a full TeX installation).
It builds Simplex documents from random plain-text paragraphs made of the
characters that LaTeX treats specially, translates them with `simplex -p`,
compiles the result with `pdflatex`, and reports every paragraph that makes
the compilation fail.  A failing document is bisected down to one paragraph.

    tests/tools/escape-compile.py [--simplex PATH] [--pdflatex PATH]
                                  [--docs N] [--paras N] [--seed N]

Only plain paragraphs are generated: every line is indented, so no line is
read as a control symbol or a command.
"""
import argparse
import os
import random
import subprocess
import sys
import tempfile

# Characters that LaTeX treats specially, and other punctuation.
# A bare `$` opens raw TeX math and `\#`, `\!`, `\@`, `\[`, `\{`, `\<`, `\(`, `\^`
# open inline markup (verbatim, links, notes), so they are not plain text; see
# --markup for those.  `\$`, `\_`, `\*` and `\\` are the documented escapes.
SPECIAL = list("#%&~_^{}") + ["\\\\", "\\$", "\\_", "\\*", "\\ ", "\\/"]
MARKUP = ["\\#", "\\!", "\\@", "\\[", "\\{", "\\<", "\\(", "\\^", "$", "*", "**", "//"]
PUNCT = list("<>|\"'`[]()!?.,;:+=@/-") + ["--", "---", "...", "''", "``", "<<", ">>"]
UNICODE = ["ä", "ö", "ü", "ß", "é", "è", "ñ", "ç", "å", "ø", "§", "€", "£", "°",
           "±", "×", "÷", "©", "®", "™", "«", "»", "„", "“", "”", "‘", "’", "–", "—",
           "…", "µ", "¿", "¡"]
# Not in the default pool: pdflatex has no glyphs for these in running text
# (CJK needs the `@cjk` directive).  Use --exotic to see what happens.
EXOTIC = ["α", "β", "→", "≤", "≠", "∞", "中", "文"]
WORDS = ["word", "text", "x", "a1", "Lorem", "ipsum"]


def paragraph(rng, markup=False, exotic=False):
    """One paragraph: several indented lines."""
    lines = []
    for _ in range(rng.randint(1, 3)):
        parts = [rng.choice(WORDS)]
        for _ in range(rng.randint(1, 8)):
            pools = [SPECIAL, SPECIAL, PUNCT, UNICODE, WORDS]
            if markup:
                pools.append(MARKUP)
            if exotic:
                pools.append(EXOTIC)
            pool = rng.choice(pools)
            parts.append(rng.choice(pool))
            if rng.random() < 0.6:
                parts.append(" ")
        lines.append("    " + "".join(parts).rstrip())
    return "\n".join(lines)


def translate(simplex, text, workdir):
    path = os.path.join(workdir, "doc.simplex")
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)
    r = subprocess.run([simplex, "-d", "-p", path], capture_output=True, timeout=60)
    if r.returncode != 0:
        return None, r.stderr.decode("utf-8", "replace")
    return r.stdout.decode("utf-8", "replace"), ""


def compiles(pdflatex, tex, workdir):
    path = os.path.join(workdir, "doc.tex")
    with open(path, "w", encoding="utf-8") as f:
        f.write(tex)
    try:
        r = subprocess.run(
            [pdflatex, "-interaction=nonstopmode", "-halt-on-error",
             "-output-directory", workdir, path],
            capture_output=True, timeout=120, stdin=subprocess.DEVNULL, cwd=workdir)
    except subprocess.TimeoutExpired:
        return False, "timeout"
    out = r.stdout.decode("utf-8", "replace")
    if r.returncode == 0:
        return True, ""
    errs = [l for l in out.splitlines() if l.startswith("!")]
    return False, "; ".join(errs[:2]) or "pdflatex failed"


def check(simplex, pdflatex, paras, workdir):
    text = "\n\n".join(paras) + "\n"
    tex, err = translate(simplex, text, workdir)
    if tex is None:
        return False, "simplex failed: " + err.strip()
    return compiles(pdflatex, tex, workdir)


def bisect(simplex, pdflatex, paras, workdir):
    """Reduce a failing list of paragraphs to a single failing one."""
    while len(paras) > 1:
        half = len(paras) // 2
        for part in (paras[:half], paras[half:]):
            ok, _ = check(simplex, pdflatex, part, workdir)
            if not ok:
                paras = part
                break
        else:
            return paras      # only fails in combination
    return paras


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--simplex", default=os.environ.get("SIMPLEX", "simplex"))
    ap.add_argument("--pdflatex", default=os.environ.get("PDFLATEX", "pdflatex"))
    ap.add_argument("--docs", type=int, default=20)
    ap.add_argument("--paras", type=int, default=40)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--markup", action="store_true",
                    help="also use inline markers, often unclosed")
    ap.add_argument("--exotic", action="store_true",
                    help="also use math symbols, Greek and CJK")
    args = ap.parse_args()

    rng = random.Random(args.seed)
    failures = []
    with tempfile.TemporaryDirectory(prefix="escape-compile-") as workdir:
        for i in range(args.docs):
            paras = [paragraph(rng, args.markup, args.exotic) for _ in range(args.paras)]
            ok, why = check(args.simplex, args.pdflatex, paras, workdir)
            if ok:
                continue
            small = bisect(args.simplex, args.pdflatex, paras, workdir)
            ok2, why2 = check(args.simplex, args.pdflatex, small, workdir)
            failures.append((small, why2 or why))
            print("FAIL doc %d: %s" % (i, why2 or why))
            for p in small:
                print("    | " + p.replace("\n", "\n    | "))
    print("%d of %d documents failed (seed %d)" % (len(failures), args.docs, args.seed))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
