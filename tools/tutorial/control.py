"""The floor of docs-tutorial: each change below must turn the gate red, and
red for its own reason - the line the gate prints, not its exit code alone.

The control works on a copy of the document and of the harness directory;
one change is to the environment: an empty $EXILE_RUNTIME, where the driver
then looks for its runtime alone, so a gate that did not build through
`exilc --target host` would stay green. It
first runs the gate on the unchanged copy, which must be green: a red baseline
would make every red below say nothing. A change that no longer finds the text
it changes is red in a line of its own, so the control cannot pass by changing
nothing.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
CHECK = os.path.join(HERE, "check.py")


def markers(doc):
    """(start, end, head, answer) of each marker, line indices of `<!--` and `-->`."""
    L = doc.split("\n")
    out = []
    i = 0
    while i < len(L):
        if L[i].startswith("<!-- exile"):
            head = L[i][len("<!-- exile "):]
            if head.rstrip().endswith("-->"):
                out.append((i, i, head.rstrip()[:-3].strip(), []))
            else:
                j = i + 1
                while L[j].strip() != "-->":
                    j += 1
                out.append((i, j, head.strip(), L[i + 1:j]))
                i = j
        i += 1
    return L, out


def block_after(L, end):
    """Line range of the fenced block right under a marker ending at `end`."""
    s = end + 1
    e = s + 1
    while not L[e].startswith("```"):
        e += 1
    return s + 1, e


def first(ms, kind, pred=lambda m: True):
    for m in ms:
        if m[2].split()[0] == kind and pred(m):
            return m
    return None


def p_answer_changed(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: m[3] and "output=next" not in m[2])
    L[m[1] - 1] = L[m[1] - 1] + "X"
    return "\n".join(L)


def p_run_refused(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: "files" not in m[2])
    s, e = block_after(L, m[1])
    for k in range(s, e):
        if re.match(r"^fn main\(\) \{", L[k]):
            L.insert(k + 1, "    let wide_n: int = 1; let narrow_n: u8 = wide_n; println(narrow_n as int);")
            return "\n".join(L)
    return doc


def p_refuse_compiles(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "refuse")
    s, e = block_after(L, m[1])
    L[s:e] = ['fn main() { println("ok"); }']
    return "\n".join(L)


def p_marker_removed(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run")
    del L[m[0]:m[1] + 1]
    return "\n".join(L)


def p_answer_emptied(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: m[3] and "output=next" not in m[2])
    del L[m[0] + 1:m[1]]
    return "\n".join(L)


def p_harness_removed(doc, hd):
    os.remove(os.path.join(hd, sorted(f for f in os.listdir(hd) if f.endswith(".exl"))[0]))
    return doc


def p_exit_code(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: "files" not in m[2] and "exit=" not in m[2])
    s, e = block_after(L, m[1])
    L[s:e] = ["fn main() {"] + ["    println(%s);" % a if re.match(r"^-?\d+$", a) else '    println("%s");' % a
                                for a in m[3]] + ["    return 3;", "}"]
    return "\n".join(L)


def p_warning(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: "warns" not in m[2] and "files" not in m[2])
    s, e = block_after(L, m[1])
    for k in range(s, e):
        if re.match(r"^fn main\(\) \{", L[k]):
            L.insert(k + 1, "    let unused_x = 1;")
            return "\n".join(L)
    return doc


def p_part_output(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "part", lambda m: any('println("' in l for l in L[block_after(L, m[1])[0]:block_after(L, m[1])[1]]))
    s, e = block_after(L, m[1])
    for k in range(s, e):
        if 'println("' in L[k]:
            L[k] = L[k].replace('println("', 'println("X', 1)
            return "\n".join(L)
    return doc


def p_emits_byte(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "emits", lambda m: "lines" not in m[2])
    s, e = block_after(L, m[1])
    for k in range(s, e):
        if L[k].strip():
            L[k] = L[k][:-1] + chr(ord(L[k][-1]) ^ 1)
            return "\n".join(L)
    return doc


def p_c_line_missing(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "c", lambda m: m[3])
    L.insert(m[1], "extern volatile struct ex_arr2_u8 GONE;")
    return "\n".join(L)


def p_unknown_option(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run")
    L[m[0]] = L[m[0]].replace("<!-- exile run", "<!-- exile run colour=red", 1)
    return "\n".join(L)


def p_comment_end(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: m[3] and "output=next" not in m[2])
    L[m[1] - 1] = L[m[1] - 1] + " --> shown"
    return "\n".join(L)


def p_orphan_harness(doc, hd):
    open(os.path.join(hd, "zz_orphan.exl"), "w").write("//@parts\n// answer: runs\n// answer: 1\n")
    return doc


def p_orphan_c(doc, hd):
    open(os.path.join(hd, "zz_orphan.c"), "w").write("int zz_orphan(void) { return 1; }\n")
    return doc


def p_bare_block(doc, hd):
    return doc.replace("\n## 4.", '\n```\nfn main() { println("unchecked"); }\n```\n\n## 4.', 1)


def p_other_language(doc, hd):
    return doc.replace("\n## 4.", '\n```rs\nfn main() { println("unchecked"); }\n```\n\n## 4.', 1)


def p_bare_output(doc, hd):
    L, ms = markers(doc)
    m = first(ms, "run", lambda m: "output=next" in m[2])
    s, e = block_after(L, m[1])
    k = e + 1
    while not L[k].startswith("```"):
        k += 1
    L[k] = "```"
    return "\n".join(L)


def p_broken_anchor(doc, hd):
    m = re.search(r"\]\(#([^)]+)\)", doc)
    return doc[:m.start(1)] + "no-such-heading" + doc[m.end(1):]


def p_no_rust(doc, hd):
    return "# A document\n\nNo program in it.\n"


def p_empty_doc(doc, hd):
    return ""


CASES = [
    ("a", "an answer line changed", p_answer_changed, "OUTPUT differs from the answer"),
    ("b", "a run program the compiler refuses", p_run_refused, "declared as u8 but initializer has type i32"),
    ("c", "a refuse program that compiles", p_refuse_compiles, "accepts a program shown as refused"),
    ("d", "a marker removed", p_marker_removed, "a ```rust block with no marker"),
    ("e", "an answer emptied", p_answer_emptied, "EMPTY answer"),
    ("f", "a harness removed", p_harness_removed, "the part would go unchecked"),
    ("g", "a program that exits 3", p_exit_code, "the program exits 3"),
    ("h", "a warning nobody declared", p_warning, "the marker declares no warning"),
    ("i", "stale artefacts and a mute compiler", None, "the compiler emitted no C"),
    ("j", "a part that changes its program's output", p_part_output, "OUTPUT differs from the answer"),
    ("k", "an emits block one byte off", p_emits_byte, "not the whole file the compiler emits"),
    ("l", "a c block whose C lacks a required line", p_c_line_missing, "the C lacks a line the answer requires"),
    ("m", "an unknown marker option", p_unknown_option, "an unknown option `colour=red`"),
    ("n", "an answer line holding -->", p_comment_end, "an answer line holds `-->`"),
    ("o", "a harness with no part", p_orphan_harness, "has no part in"),
    ("p", "a C file in the harness nothing links", p_orphan_c, "linked by no block and no harness"),
    ("q", "a document with no program", p_no_rust, "the extraction found nothing to check"),
    ("r", "an empty document", p_empty_doc, "MISSING/EMPTY"),
    ("s", "a block with no language holding a program", p_bare_block, "a block whose language is ``"),
    ("t", "a ```rs block holding a program", p_other_language, "a block whose language is `rs`"),
    ("u", "an output block under output=next with no language", p_bare_output, "a block whose language is ``"),
    ("v", "a link to an anchor no heading has", p_broken_anchor, "a link to `#no-such-heading`"),
    ("w", "a driver that finds no runtime ($EXILE_RUNTIME empty)", "ENV", "`exilc --target host` could not build it"),
]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--doc", required=True)
    ap.add_argument("--exilc", required=True)
    ap.add_argument("--harness", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--cc", default="cc")
    ap.add_argument("--cflags", default="")
    a = ap.parse_args()
    g = "docs-tutorial-control"
    for f in (a.doc, a.exilc):
        if not os.path.isfile(f) or os.path.getsize(f) == 0:
            print("%s: MISSING/EMPTY %s" % (g, f))
            return 1
    shutil.rmtree(a.out, ignore_errors=True)
    os.makedirs(a.out)
    original = open(a.doc).read()
    real_h = os.path.normpath(a.harness)

    def setup(name):
        d = os.path.join(a.out, name)
        hd = os.path.join(d, "harness")
        shutil.copytree(a.harness, hd)
        # links into the harness directory point at the copy
        for f in os.listdir(hd):
            if f.endswith(".exl"):
                p = os.path.join(hd, f)
                t = open(p).read().replace("// link: " + real_h + "/", "// link: " + hd + "/")
                open(p, "w").write(t)
        return d, hd, original.replace("link=" + real_h + "/", "link=" + hd + "/")

    def gate(d, hd, doc_text, exilc=None, out=None, env=None):
        dp = os.path.join(d, os.path.basename(a.doc))
        open(dp, "w").write(doc_text)
        p = subprocess.run([sys.executable, "-I", CHECK, "--doc", dp, "--exilc", exilc or a.exilc,
                            "--harness", hd, "--out", out or os.path.join(d, "work"),
                            "--cc", a.cc, "--cflags", a.cflags],
                           capture_output=True, text=True, env=env)
        return p.returncode, p.stdout + p.stderr

    d, hd, base = setup("baseline")
    rc, out = gate(d, hd, base)
    if rc != 0:
        print("%s: the unchanged copy is not green - every red below would prove nothing:" % g)
        print("\n".join(out.strip().split("\n")[-4:]))
        return 1

    fail = 0
    reds = []
    for key, what, change, reason in CASES:
        d, hd, base = setup("p_" + key)
        if change == "ENV":
            # the driver looks for its runtime in $EXILE_RUNTIME alone when it is set
            empty = os.path.join(d, "no-runtime")
            os.makedirs(empty)
            env = dict(os.environ)
            env["EXILE_RUNTIME"] = empty
            rc, out = gate(d, hd, base, env=env)
        elif change is None:
            # a green run leaves its artefacts; a mute compiler on the same work directory
            work = os.path.join(d, "work")
            rc, out = gate(d, hd, base, out=work)
            if rc != 0:
                print("%s: (%s) the green run before the mute compiler is red" % (g, key))
                fail = 1
                continue
            mute = os.path.join(d, "exilc_mute")
            open(mute, "w").write("#!/bin/sh\nexit 0\n")
            os.chmod(mute, 0o755)
            rc, out = gate(d, hd, base, exilc=mute, out=work)
        else:
            try:
                text = change(base, hd)
            except (TypeError, ValueError, IndexError, AttributeError):
                text = base
            if text == base and key not in ("f", "o", "p"):
                print("%s: (%s) %s - the change found nothing to change" % (g, key, what))
                fail = 1
                continue
            rc, out = gate(d, hd, text)
        if rc == 0:
            print("%s: (%s) %s - the gate stays GREEN" % (g, key, what))
            fail = 1
        elif reason not in out:
            print("%s: (%s) %s - red, but not for its reason (%r):" % (g, key, what, reason))
            print("  " + out.strip().split("\n")[0][:300])
            fail = 1
        else:
            line = next(l for l in out.split("\n") if reason in l)
            reds.append("(%s) %s: %s" % (key, what, line.split(" - ", 1)[-1][:160]))
    if fail:
        return 1
    print("%s: clean (%d changes, each red for its own reason)" % (g, len(reds)))
    for r in reds:
        print("  " + r)
    return 0


if __name__ == "__main__":
    sys.exit(main())
