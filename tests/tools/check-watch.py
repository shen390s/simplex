#!/usr/bin/env python3
"""Checks that `simplex --watch' rebuilds a document when the operating system
reports a change (inotify on Linux, kqueue on macOS and the BSDs).

    tests/tools/check-watch.py --simplex PATH

The program is started with a polling interval of a minute, so that only
events can make it rebuild within the time that the check waits.  The
document is changed three times: written in place, replaced by a rename (as
many editors save), and a second one is added to the folder.  Do not run it
where the operating system has no events (Windows): it would fail.

Exit status 1 when a rebuild did not happen in time.
"""

import argparse
import os
import subprocess
import sys
import tempfile
import time

WAIT = 25  # seconds to wait for a rebuild


def doc(word):
    return "@title\n    Watch\n\n=   Heading\n\n    The word is %s.\n" % word


def read(path):
    try:
        with open(path, encoding="utf-8") as f:
            return f.read()
    except OSError:
        return ""


def until(path, word):
    """Waits until the page has the word, tells whether it did."""
    end = time.time() + WAIT
    while time.time() < end:
        if word in read(path):
            return True
        time.sleep(0.2)
    return False


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--simplex", default="simplex", help="the simplex program to test")
    args = ap.parse_args()
    simplex = os.path.abspath(args.simplex) if os.path.exists(args.simplex) else args.simplex

    failed = 0
    with tempfile.TemporaryDirectory(prefix="simplex-watch-") as d:
        src = os.path.join(d, "t.simplex")
        with open(src, "w", encoding="utf-8") as f:
            f.write(doc("first"))
        proc = subprocess.Popen([simplex, "--watch=60000", "-t", "html"], cwd=d,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        try:
            page = os.path.join(d, "t.html")
            steps = []

            # files that are older than the start are not built, so the first change builds
            time.sleep(1.5)
            with open(src, "w", encoding="utf-8") as f:
                f.write(doc("second"))
            steps.append(("written in place", until(page, "second")))

            time.sleep(1.2)
            tmp = os.path.join(d, "t.simplex.tmp")
            with open(tmp, "w", encoding="utf-8") as f:
                f.write(doc("third"))
            os.replace(tmp, src)
            steps.append(("replaced by a rename", until(page, "third")))

            time.sleep(1.2)
            other = os.path.join(d, "u.simplex")
            with open(other, "w", encoding="utf-8") as f:
                f.write(doc("fourth"))
            steps.append(("a new file", until(os.path.join(d, "u.html"), "fourth")))

            for name, ok in steps:
                print("  %s %-22s" % ("PASS" if ok else "FAIL", name))
                if not ok:
                    failed += 1
        finally:
            proc.terminate()
            try:
                out, _ = proc.communicate(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
                out, _ = proc.communicate()
            if failed:
                print("output of simplex:\n" + (out or "").strip())
    print("%d failure(s)" % failed)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
