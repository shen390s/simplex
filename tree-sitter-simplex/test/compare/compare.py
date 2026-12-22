#!/usr/bin/env python3
"""Compare the block structure the tree-sitter grammar finds with the one the
Haskell parser finds, on the same files.

usage: compare.py DUMP_BLOCKS_BINARY FILE...

For every file the two parsers give a list of (line, kind) top-level blocks.
The lists must have the same kinds in the same order.  Lines must also agree,
except for plain paragraphs: the Haskell lexer gives a paragraph without a
control symbol the line that ends it, not the line it starts on.

Exit status 0 if every file agrees, 1 otherwise.
"""
import collections
import subprocess
import sys

# tree-sitter node type -> kind name used by DumpBlocks.hs
TS_KINDS = {
    "paragraph": "paragraph",
    "heading": "heading",
    "define": "define",
    "remark": "remark",
    "verbatim": "verbatim",
    "include": "include",
    "advise": "advise",
    "itemize": "itemize",
    "enumerate": "enumerate",
    "description": "description",
    "describe_items": "describe_items",
    "horizontal_rule": "rule",
    "table": "table",
    "command": "command",
    "paragraph_arrow": "arrow",
    "comment": "comment",
    "ERROR": "ERROR",
}
SKIPPED = {"property"}   # directives are not blocks for the Haskell parser


def haskell_blocks(binary, files):
    out = subprocess.run([binary] + files, capture_output=True, text=True, check=True).stdout
    result = collections.defaultdict(list)
    for line in out.splitlines():
        where, kind = line.rsplit(" ", 1)
        path, lineno = where.rsplit(":", 1)
        result[path].append((int(lineno), kind))
    return result


def tree_sitter_blocks(files):
    """Top-level children of `document` for each file, with their start line,
    and the number of error nodes anywhere in the tree."""
    result, errors = {}, {}
    for path in files:
        proc = subprocess.run(["tree-sitter", "parse", "--timeout", "5000000", path],
                              capture_output=True, text=True)
        blocks = []
        for line in proc.stdout.splitlines():
            if line.startswith("  (") and not line.startswith("   "):
                node = line.strip()[1:].split(" ", 1)[0]
                row = int(line.split("[", 1)[1].split(",", 1)[0])
                if node in SKIPPED:
                    continue
                blocks.append((row + 1, TS_KINDS.get(node, node)))
        result[path] = blocks
        errors[path] = sum(1 for l in proc.stdout.splitlines()
                           if "(ERROR" in l or "(MISSING" in l)
    return result, errors


def differences(hs, ts):
    """List of readable differences between two block lists."""
    problems = []
    for i in range(max(len(hs), len(ts))):
        h = hs[i] if i < len(hs) else None
        t = ts[i] if i < len(ts) else None
        if h is None or t is None or h[1] != t[1]:
            problems.append(("kind", i, h, t))
            break   # later blocks are shifted; the first difference is the useful one
        if h[0] != t[0] and h[1] != "paragraph":
            problems.append(("line", i, h, t))
    return problems


def has_macros(path):
    """Whether a file defines macros.  The Haskell parser, as DumpBlocks runs
    it, sees a definition as a command and its text as paragraphs, while the
    grammar has a macro_definition node; so only the error nodes are checked."""
    with open(path, encoding="utf-8") as f:
        return any(line.startswith("define ") for line in f)


def main():
    binary, files = sys.argv[1], sys.argv[2:]
    hs_all = haskell_blocks(binary, files)
    ts_all, errors = tree_sitter_blocks(files)
    bad_files = set()
    pairs = collections.Counter()
    for path in files:
        problems = [] if has_macros(path) else differences(hs_all.get(path, []), ts_all.get(path, []))
        if errors[path]:
            bad_files.add(path)
            print("ERRORS %s: %d error node(s) in the tree-sitter parse" % (path, errors[path]))
        if problems:
            bad_files.add(path)
            for what, i, h, t in problems:
                pairs[(h[1] if h else "-", t[1] if t else "-")] += 1
                print("DIFF %s block %d (%s): haskell=%s tree-sitter=%s" % (path, i, what, h, t))
    bad = len(bad_files)
    print("compared %d files: %d agree, %d differ (kinds or error nodes)"
          % (len(files), len(files) - bad, bad))
    if pairs:
        print("kind pairs (haskell -> tree-sitter):")
        for (h, t), n in pairs.most_common():
            print("  %-16s -> %-16s %d" % (h, t, n))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
