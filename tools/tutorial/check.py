"""Compile and run every exile block of a Markdown document.

Every ```rust block of the document stands under a marker, an HTML comment
the rendered page does not show:

    <!-- exile run
    7
    hi
    -->
    ```rust
    fn main() { ... }
    ```

The first line is `exile KIND [NAME] [OPTION ...]`; the lines after it, up to
a line that is `-->` alone, are the answer, written by hand from what the
program does. The kinds:

  run      a whole program: its C held clean at -O2 as C89, then built by
           `exilc --target host` as the reader builds it (the driver links
           the runtime the program calls) and run; its output is the
           answer and its exit code 0.
           output=next  the answer is the fenced block right below the program
                        (the one the reader sees); the comment holds none
           exit=N       the program exits with N
           link=PATH    a C file linked with the program (repeatable)
           files        the block holds several files, each opened by a line
                        `// NAME.exl`; the program is the one with `fn main`
           warns        the answer's lines that read `L:C: warning: ...` are
                        the compiler's expected warnings; any other warning
                        is red
  refuse   a whole program shown because the compiler refuses it: no C, and
           the first error line is the answer (`L:C: error: ...`, or
           `error: ...` as the page shows it). output=next and files as above.
  part     a piece of program NAME: every part of NAME, in the order of the
           document, goes into the harness HARNESS/NAME.exl at its line
           `//@parts`. The harness holds what the page does not show and the
           answer, in the form of tests/README.md:
               // answer: runs            // answer: refuses
               // answer: <output line>   // answer: <error line>
           or `// answer: compiles` and lines its C holds, for a program
           that runs on no host (an `emits NAME` block may stand for them);
           `// link: PATH` for a C file to link, `// beside: PATH` for a
           file or directory the program loads (a module it `use`s), and
           `// amiga` for C that only AmigaOS headers build (not given to cc).
           Every other file in HARNESS is a C file some block links.
  c        a program that runs on no host (a store to a chipset register, a
           call into AmigaOS): compiled to C and the C built clean, not run.
           The answer is lines the C holds, in order; an `emits NAME lines`
           block may stand for it.
           amiga        the C is not built: it includes AmigaOS headers
  emits    above a ```c block: the C of the run, c or part program NAME.
           lines        the block's lines are lines of that C, in order;
                        without it the block is the whole file, byte for byte

Every fenced block opens with one of ```rust, ```c, ```sh, ```text; a
block with no language or another one is red, since code in it would go
unchecked. The gate is red on a ```rust block with no marker, a marker with no block,
an unknown kind or option, an empty answer, an answer line holding `-->`, a
harness with no part or a part with no harness, and on every program that
does not do what its answer says, and on a link to `#anchor` that no heading
of the document has. The work directory is removed first.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys

KINDS = {
    "run": {"output", "exit", "link", "files", "warns"},
    "refuse": {"output", "files"},
    "part": set(),
    "c": {"amiga"},
    "emits": {"lines"},
}
NEEDS_NAME = {"part", "emits"}
FENCE = re.compile(r"^```(.*)$")
LANGS = ("rust", "c", "sh", "text")
FILE_HEAD = re.compile(r"^// ([A-Za-z_][A-Za-z0-9_]*\.exl)\s*$")
WARNING = re.compile(r"^([A-Za-z_][A-Za-z0-9_]*\.exl:)?\d+:\d+: warning: ")
DIAG = re.compile(r"^(\d+:\d+: )?(error|warning): ")


class Doc:
    def __init__(self, path):
        self.path = path
        self.errors = []
        self.blocks = []   # dicts: kind, name, opts, answer, code, line, section, ...
        self.count_rust = 0

    def red(self, line, section, what):
        self.errors.append("%s:%d [%s] %s" % (self.path, line, section, what))


def parse(path):
    doc = Doc(path)
    lines = open(path, encoding="utf-8").read().split("\n")
    section = "top"
    i = 0
    pending = None          # the marker waiting for its block
    while i < len(lines):
        ln = lines[i]
        if ln.startswith("## "):
            section = ln[3:].split(" ")[0].rstrip(".") or ln[3:]
        if ln.startswith("<!-- exile"):
            if pending is not None:
                doc.red(pending["line"], section, "a marker with no block under it")
            start = i
            head = ln[len("<!-- exile"):]
            answer = []
            closed_inline = head.rstrip().endswith("-->")
            if closed_inline:
                head = head.rstrip()[:-3]
            else:
                i += 1
                while i < len(lines) and "-->" not in lines[i]:
                    answer.append(lines[i])
                    i += 1
                if i == len(lines):
                    doc.red(start + 1, section, "a marker that never closes")
                    break
                if lines[i].strip() != "-->":
                    doc.red(i + 1, section,
                            "an answer line holds `-->`, which ends the HTML comment there; "
                            "the rest of the line would show on the page")
            pending = make_marker(doc, head, answer, start + 1, section)
            i += 1
            if pending is not None and (i >= len(lines) or not FENCE.match(lines[i])):
                doc.red(pending["line"], section, "a marker with no block under it")
                pending = None
            continue
        m = FENCE.match(ln)
        if m:
            tag = m.group(1).strip()
            if tag not in LANGS:
                doc.red(i + 1, section,
                        "a block whose language is `%s` - every block is one of %s, and code in any "
                        "other would go unchecked" % (tag, ", ".join(LANGS)))
            j = i + 1
            while j < len(lines) and not lines[j].startswith("```"):
                j += 1
            code = lines[i + 1:j]
            if tag == "rust":
                doc.count_rust += 1
            if pending is not None:
                want = "c" if pending["kind"] == "emits" else "rust"
                if tag != want:
                    doc.red(pending["line"], section,
                            "a `%s` marker stands over a ```%s block, not ```%s" % (pending["kind"], tag, want))
                else:
                    pending["code"] = code
                    pending["code_line"] = i + 2
                    doc.blocks.append(pending)
                    if pending["opts"].get("output") == "next":
                        k = j + 1
                        while k < len(lines) and lines[k].strip() == "":
                            k += 1
                        n = FENCE.match(lines[k]) if k < len(lines) else None
                        if not n or n.group(1) == "rust":
                            doc.red(pending["line"], section,
                                    "output=next, and no output block stands right under the program")
                        else:
                            if n.group(1).strip() not in LANGS:
                                doc.red(k + 1, section,
                                        "a block whose language is `%s` - every block is one of %s, and code in "
                                        "any other would go unchecked" % (n.group(1).strip(), ", ".join(LANGS)))
                            e = k + 1
                            while e < len(lines) and not lines[e].startswith("```"):
                                e += 1
                            shown = lines[k + 1:e]
                            if any(not WARNING.match(a) for a in pending["answer"]):
                                doc.red(pending["line"], section,
                                        "output=next, and the comment repeats an answer (only warnings may stand there)")
                            pending["warn_lines"] = [a for a in pending["answer"] if WARNING.match(a)]
                            pending["answer"] = shown
                            j = e
                pending = None
            elif tag == "rust":
                doc.red(i + 1, section, "a ```rust block with no marker - nothing would check it")
            i = j + 1
            continue
        i += 1
    check_anchors(doc, lines)
    return doc


def slug(heading):
    """The anchor GitHub gives a heading: lower case, punctuation dropped, spaces as `-`."""
    h = re.sub(r"[^\w\- ]", "", heading.strip().lower())
    return h.replace(" ", "-")


def check_anchors(doc, lines):
    """Every link to `#anchor` in the document names a heading of it."""
    anchors = {}
    prose = []
    inside = False
    section = "top"
    for n, l in enumerate(lines, 1):
        if l.startswith("```"):
            inside = not inside
            continue
        if inside:
            continue
        if l.startswith("## "):
            section = l[3:].split(" ")[0].rstrip(".") or l[3:]
        m = re.match(r"^#{1,6} (.*)$", l)
        if m:
            base = slug(m.group(1))
            k = anchors.get(base, 0)
            anchors[base] = k + 1
            if k:
                anchors["%s-%d" % (base, k)] = 1
        prose.append((n, section, l))
    for n, section, l in prose:
        for target in re.findall(r"\]\(#([^)\s]+)\)", l):
            if target not in anchors:
                doc.red(n, section, "a link to `#%s`, and no heading of the document has that anchor" % target)


def make_marker(doc, head, answer, line, section):
    words = head.split()
    if not words:
        doc.red(line, section, "a marker with no kind")
        return None
    kind = words[0]
    if kind not in KINDS:
        doc.red(line, section, "an unknown kind `%s`" % kind)
        return None
    name = None
    opts = {"link": []}
    for w in words[1:]:
        if "=" in w or w in ("files", "warns", "amiga", "lines"):
            k, _, v = w.partition("=")
            if k not in KINDS[kind]:
                doc.red(line, section, "an unknown option `%s` for `%s`" % (w, kind))
                return None
            if k == "link":
                opts["link"].append(v)
            elif k == "output" and v != "next":
                doc.red(line, section, "an unknown option `%s` for `%s`" % (w, kind))
                return None
            elif k == "exit" and not v.isdigit():
                doc.red(line, section, "exit= takes a number, not `%s`" % v)
                return None
            else:
                opts[k] = v if v else True
        elif name is None and re.match(r"^[a-z][a-z0-9_]*$", w):
            name = w
        else:
            doc.red(line, section, "an unknown option `%s` for `%s`" % (w, kind))
            return None
    if kind in NEEDS_NAME and name is None:
        doc.red(line, section, "a `%s` marker needs a name" % kind)
        return None
    if kind == "part" and answer:
        doc.red(line, section, "a part's answer belongs to its harness, not to the marker")
    return {"kind": kind, "name": name, "opts": opts, "answer": answer,
            "line": line, "section": section, "warn_lines": []}


class Runner:
    def __init__(self, a):
        self.a = a
        self.cflags = a.cflags.split()

    def run(self, cmd, timeout=60, cwd=None):
        try:
            p = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout,
                               cwd=cwd, stdin=subprocess.DEVNULL, errors="replace")
            return p.returncode, p.stdout, p.stderr
        except subprocess.TimeoutExpired:
            return None, "", "timed out after %d s" % timeout

    def compile(self, src, cout):
        """exilc --target c; returns (rc, diagnostics with the paths taken off)."""
        if os.path.exists(cout):
            os.remove(cout)
        rc, out, err = self.run([self.a.exilc, "--target", "c", "--c-out", cout, src])
        d = os.path.dirname(src) + "/"
        main = os.path.basename(src) + ":"
        diags = []
        for l in err.split("\n"):
            l = l.replace(d, "")
            if l.startswith(main):
                l = l[len(main):]
            l = l.replace(" " + main, " ")
            if l.strip():
                diags.append(l)
        return rc, diags

    def clean(self, cout):
        """The emitted C clean at -O2 as C89."""
        obj = cout[:-2] + ".o"
        rc, _, err = self.run([self.a.cc, "-O2", "-ansi", "-pedantic", "-Wall"] + self.cflags +
                              ["-Werror", "-I", "src", "-c", "-o", obj, cout])
        if rc != 0:
            return "the emitted C is not clean C89 at -O2: " + first(err)
        return None

    def host_build(self, src, d, links, cout):
        """The binary as the reader builds it: `exilc --target host`, which links
        the runtime the program calls; its C is the C already held clean."""
        binary = os.path.join(d, "prog")
        hc = os.path.join(d, "host.c")
        cmd = [self.a.exilc, "--target", "host", "--c-out", hc, "-o", binary]
        for l in links:
            cmd += ["--link", l]
        rc, out, err = self.run(cmd + [src])
        if rc != 0 or not os.path.exists(binary):
            return "`exilc --target host` could not build it: " + first(err + "\n" + out), None
        if not os.path.exists(hc) or open(hc).read() != open(cout).read():
            return "the C `--target host` built is not the C `--target c` wrote", None
        return None, binary


def first(text):
    for l in text.split("\n"):
        if "error" in l or "undefined reference" in l:
            return l.strip()[:200]
    for l in text.split("\n"):
        if l.strip():
            return l.strip()[:200]
    return "(nothing on stderr)"


def lines_in_order(want, have):
    have = [h.strip() for h in have]
    k = 0
    for w in want:
        w = w.strip()
        if not w:
            continue
        while k < len(have) and have[k] != w:
            k += 1
        if k == len(have):
            return w
        k += 1
    return None


def write_program(b, d):
    """The block's source in its own directory; returns the main file."""
    os.makedirs(d)
    if b["opts"].get("files"):
        files = {}
        cur = None
        for l in b["code"]:
            m = FILE_HEAD.match(l)
            if m:
                cur = m.group(1)
                files[cur] = []
            elif cur is None:
                if l.strip():
                    return None, "`files`, and the block does not open with a `// NAME.exl` line"
            else:
                files[cur].append(l)
        main = None
        for f, body in files.items():
            text = "\n".join(body).strip("\n") + "\n"
            open(os.path.join(d, f), "w").write(text)
            if re.search(r"^\s*fn main\(", text, re.M):
                main = f
        if main is None:
            return None, "`files`, and no file holds `fn main`"
        return os.path.join(d, main), None
    src = os.path.join(d, "prog.exl")
    text = "\n".join(b["code"]) + "\n"
    if not text.strip():
        return None, "EMPTY extracted program"
    open(src, "w").write(text)
    return src, None


def check_diags(b, diags, rc, declared):
    warns = [l for l in diags if WARNING.match(l)]
    others = [l for l in diags if not WARNING.match(l)]
    if rc != 0:
        return "the compiler REFUSED it: " + (next((l for l in diags if "error:" in l), first("\n".join(diags))))
    if others:
        return "the compiler printed more than warnings: " + others[0][:200]
    if warns != declared:
        if not declared:
            return "the compiler warns, and the marker declares no warning: " + warns[0][:200]
        return "the compiler's warnings are not the declared ones: %s" % (warns[:2],)
    return None


def run_program(r, b, d, src, links, answer, exit_code, declared):
    cout = os.path.join(d, "prog.c")
    rc, diags = r.compile(src, cout)
    why = check_diags(b, diags, rc, declared)
    if why:
        return why, None
    if not os.path.exists(cout) or os.path.getsize(cout) == 0:
        return "the compiler emitted no C", None
    why = r.clean(cout)
    if why:
        return why, None
    why, binary = r.host_build(src, d, links, cout)
    if why:
        return why, None
    rc, out, err = r.run([binary], timeout=10)
    if rc is None:
        return "the program did not finish in 10 s", None
    if rc < 0:
        return "the program was killed by signal %d" % -rc, None
    want = "\n".join(answer) + "\n"
    if out != want:
        return "OUTPUT differs from the answer:\n" + diff(want, out), None
    if rc != exit_code:
        return "the program exits %s, the answer says %d" % (rc, exit_code), None
    return None, cout


def refuse_program(r, src, d, answer):
    cout = os.path.join(d, "prog.c")
    rc, diags = r.compile(src, cout)
    if rc == 0:
        return "the compiler accepts a program shown as refused"
    if os.path.exists(cout) and os.path.getsize(cout) > 0:
        return "the compiler wrote C for a program shown as refused"
    errs = [l for l in diags if re.match(r"^(\d+:\d+: )?error: ", l)]
    if not errs:
        return "the compiler failed with no error line: " + first("\n".join(diags))
    got = errs[0]
    want = answer[0] if answer else ""
    if want.startswith("error: "):
        got = re.sub(r"^\d+:\d+: ", "", got)
    if got != want:
        return "the refusal is not the answer's:\n  want: %s\n  got:  %s" % (want, got)
    return None


def c_program(r, b, d, src, answer, amiga):
    cout = os.path.join(d, "prog.c")
    rc, diags = r.compile(src, cout)
    why = check_diags(b, diags, rc, [])
    if why:
        return why, None
    if not os.path.exists(cout) or os.path.getsize(cout) == 0:
        return "the compiler emitted no C", None
    if not amiga:
        why = r.clean(cout)
        if why:
            return why, None
    miss = lines_in_order(answer, open(cout).read().split("\n"))
    if miss:
        return "the C lacks a line the answer requires: " + miss, None
    return None, cout


def diff(want, got):
    w, g = want.split("\n"), got.split("\n")
    for k in range(max(len(w), len(g))):
        a = w[k] if k < len(w) else "<end>"
        c = g[k] if k < len(g) else "<end>"
        if a != c:
            return "  line %d: want %r, got %r" % (k + 1, a, c)
    return "  (trailing difference)"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--doc", required=True)
    ap.add_argument("--exilc", required=True)
    ap.add_argument("--harness", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--cc", default="cc")
    ap.add_argument("--cflags", default="")
    ap.add_argument("--gate", default="docs-tutorial")
    a = ap.parse_args()
    g = a.gate

    if not os.path.isfile(a.doc) or os.path.getsize(a.doc) == 0:
        print("%s: MISSING/EMPTY %s" % (g, a.doc))
        return 1
    if not os.path.isfile(a.exilc):
        print("%s: MISSING compiler %s" % (g, a.exilc))
        return 1
    shutil.rmtree(a.out, ignore_errors=True)
    os.makedirs(a.out)

    doc = parse(a.doc)
    if doc.count_rust == 0:
        print("%s: no ```rust block in %s - the extraction found nothing to check" % (g, a.doc))
        return 1
    errors = doc.errors
    r = Runner(a)

    def red(b, what):
        errors.append("%s:%d [%s] %s%s - %s" % (a.doc, b["line"], b["section"], b["kind"],
                                                 (" " + b["name"]) if b.get("name") else "", what))

    names = {}
    for b in doc.blocks:
        if b["kind"] in ("run", "refuse", "c") and b["name"]:
            if b["name"] in names:
                red(b, "the name is used twice (line %d)" % names[b["name"]])
            names[b["name"]] = b["line"]

    # Empty answers, before anything runs.
    emitted_for = {b["name"] for b in doc.blocks if b["kind"] == "emits"}
    for b in doc.blocks:
        if b["kind"] in ("run", "refuse") and not any(l.strip() for l in b["answer"]):
            red(b, "EMPTY answer - the expected side would hold nothing")
        if b["kind"] == "c" and not any(l.strip() for l in b["answer"]) and b["name"] not in emitted_for:
            red(b, "EMPTY answer - no line of C is required and no `emits` block names it")
        if b["kind"] == "emits" and not any(l.strip() for l in b["code"]):
            red(b, "EMPTY ```c block")
        for l in b["opts"]["link"]:
            if not os.path.isfile(l):
                red(b, "link=%s: no such file" % l)

    counts = {k: 0 for k in KINDS}
    c_of = {}
    for n, b in enumerate(doc.blocks):
        k = b["kind"]
        counts[k] += 1
        if k in ("part", "emits"):
            continue
        d = os.path.join(a.out, "b%04d" % b["line"])
        src, why = write_program(b, d)
        if why:
            red(b, why)
            continue
        if k == "run":
            declared = list(b["warn_lines"]) if b["opts"].get("output") == "next" else \
                [l for l in b["answer"] if WARNING.match(l)]
            if not b["opts"].get("warns") and declared:
                red(b, "warning lines in the answer, and no `warns` option")
                continue
            answer = b["answer"] if b["opts"].get("output") == "next" else \
                [l for l in b["answer"] if not WARNING.match(l)]
            why, cout = run_program(r, b, d, src, b["opts"]["link"], answer,
                                    int(b["opts"].get("exit", 0)), declared)
            if why:
                red(b, why)
            elif b["name"]:
                c_of[b["name"]] = cout
        elif k == "refuse":
            why = refuse_program(r, src, d, [l for l in b["answer"] if l.strip()])
            if why:
                red(b, why)
        elif k == "c":
            why, cout = c_program(r, b, d, src, b["answer"], b["opts"].get("amiga"))
            if why:
                red(b, why)
            elif b["name"]:
                c_of[b["name"]] = cout

    # Parts: one program per name, in the document's order, inside its harness.
    parts = {}
    for b in doc.blocks:
        if b["kind"] == "part":
            parts.setdefault(b["name"], []).append(b)
    harnesses = set()
    others = set()
    if os.path.isdir(a.harness):
        harnesses = {f[:-4] for f in os.listdir(a.harness) if f.endswith(".exl")}
        others = {os.path.join(a.harness, f) for f in os.listdir(a.harness) if not f.endswith(".exl")}
    for h in sorted(harnesses - set(parts)):
        errors.append("%s: %s/%s.exl has no part in %s - nothing would walk it" % (g, a.harness, h, a.doc))
    used = {os.path.normpath(l) for b in doc.blocks for l in b["opts"]["link"]}
    for h in harnesses:
        for l in open(os.path.join(a.harness, h + ".exl")).read().split("\n"):
            for pre in ("// link: ", "// beside: "):
                if l.startswith(pre):
                    used.add(os.path.normpath(l[len(pre):].strip()))
    for f in sorted(others):
        if os.path.normpath(f) not in used:
            errors.append("%s: %s is linked by no block and no harness - nothing would use it" % (g, f))
    for name, bs in parts.items():
        b = bs[0]
        hp = os.path.join(a.harness, name + ".exl")
        if name not in harnesses:
            red(b, "no harness %s - the part would go unchecked" % hp)
            continue
        hl = open(hp).read().split("\n")
        if sum(1 for l in hl if l.strip() == "//@parts") != 1:
            red(b, "%s holds no single `//@parts` line" % hp)
            continue
        ans = [l for l in hl if l.startswith("// answer:")]
        ans = [l[len("// answer: "):] if l.startswith("// answer: ") else "" for l in ans]
        links = [l[len("// link: "):].strip() for l in hl if l.startswith("// link: ")]
        beside = [l[len("// beside: "):].strip() for l in hl if l.startswith("// beside: ")]
        amiga = any(l.strip() == "// amiga" for l in hl)
        if not ans or ans[0] not in ("runs", "refuses", "compiles") or \
                (len(ans) < 2 and not (ans[0] == "compiles" and name in emitted_for)):
            red(b, "%s: EMPTY answer - `// answer: runs`, `refuses` or `compiles` and at least one line" % hp)
            continue
        missing = [x for x in links + beside if not os.path.exists(x)]
        if missing:
            red(b, "%s names %s, and there is no such file" % (hp, missing[0]))
            continue
        body = []
        for l in hl:
            if l.strip() == "//@parts":
                for p in bs:
                    body.extend(p["code"])
            else:
                body.append(l)
        d = os.path.join(a.out, "part_" + name)
        os.makedirs(d)
        for x in beside:
            t = os.path.join(d, os.path.basename(x.rstrip("/")))
            (shutil.copytree if os.path.isdir(x) else shutil.copy)(x, t)
        src = os.path.join(d, name + ".exl")
        open(src, "w").write("\n".join(body).rstrip("\n") + "\n")
        if ans[0] == "runs":
            why, cout = run_program(r, b, d, src, links, ans[1:], 0, [])
        elif ans[0] == "compiles":
            why, cout = c_program(r, b, d, src, ans[1:], amiga)
        else:
            why, cout = refuse_program(r, src, d, ans[1:]), None
        if not why and cout:
            c_of[name] = cout
        if why:
            red(b, "(%d parts in %s) %s" % (len(bs), hp, why))

    for b in doc.blocks:
        if b["kind"] != "emits":
            continue
        if b["name"] not in c_of:
            if b["name"] not in names and b["name"] not in parts:
                red(b, "names no run or c program `%s`" % b["name"])
            else:
                red(b, "its program `%s` gave no C to compare" % b["name"])
            continue
        c = open(c_of[b["name"]]).read()
        if b["opts"].get("lines"):
            miss = lines_in_order(b["code"], c.split("\n"))
            if miss:
                red(b, "a line the page shows is not in the C: " + miss)
        elif c != "\n".join(b["code"]) + "\n":
            red(b, "the page's C is not the whole file the compiler emits:\n" +
                diff("\n".join(b["code"]) + "\n", c))

    if errors:
        for e in errors:
            print("%s: %s" % (g, e))
        print("%s: RED - %d finding(s)" % (g, len(errors)))
        return 1
    print("%s: clean (%s: %d ```rust blocks - run %d, refuse %d, part %d in %d programs, c %d; emits %d)"
          % (g, a.doc, doc.count_rust, counts["run"], counts["refuse"], counts["part"], len(parts),
             counts["c"], counts["emits"]))
    return 0


if __name__ == "__main__":
    sys.exit(main())
