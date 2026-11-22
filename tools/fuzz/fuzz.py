#!/usr/bin/env python3
"""Differential fuzzer over the oracle/port pair.

The whole value of this tool is that it authors no expectations (I-F1): a
finding is a disagreement between two independent implementations of one
semantics, or a crash, or an emission that will not compile. Everything below
serves that and nothing else.

It grew in stages. The SPINE at small N came first: one generator strategy, the
three observables, a triage stub, and a signature-preserving shrinker. Then the
comparator gained its filter and its buckets. Then the GENERATOR:
cross-file construct implantation, statement
ranges that a wrap cannot cut in half, and an operator mix steered by the
measured death-per-stage distribution rather than by a constant on the command
line (3.2 — "the distribution must MEASURE and STEER, not be discovered later as
an excuse").
"""

import argparse
import difflib
import os
import random
import re
import resource
import subprocess
import sys
import textwrap
import time

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
ORACLE = os.path.join(ROOT, "_build/default/bin/main.exe")
PORT = os.path.join(ROOT, os.environ.get("EXILC_BIN", "_build/out/host/exilc"))

# Shapes where the two sides differ BY DESIGN. Recombination
# manufactures these in bulk (a defer from one file, a loop from another), so
# without an explicit filter real findings drown in deliberate divergence. The
# filter is COUNTED, never silent (I-F4).
# Shapes where the two sides differ BY DESIGN.
#
# The first version matched these with regexes over the SOURCE, and both of its
# patterns were wrong in opposite directions: the capability pattern anchored at
# line start, so `sys::sys_seal_*` calls slipped past it (false negative → noise),
# and the parenthesis pattern matched any `|`, including enum-variant separators
# and closure heads (false positive → eaten budget). A pattern guesses; Z4 asks
# for a mechanism.
#
# So a registered divergence is now recognised from what was OBSERVED — the two
# diagnostics and the two emissions — never from the shape of the input.

DIAG_POS = re.compile(r"INPUT:(\d+):(\d+):")


def diag_pos(diag):
    m = DIAG_POS.search(diag)
    return (m.group(1), m.group(2)) if m else None


def msg_only(diag):
    """The message with its position normalised away — what a signature should
    key on, so shrinking a line above the defect does not look like a different
    defect."""
    return DIAG_POS.sub("INPUT:", diag)


CAP_RESERVED = re.compile(r"'(seal|ward|rune|sigil|own)' is a reserved word")
CAP_SEAM = re.compile(r"unknown function 'sys::sys_seal_(enter|exit)'")
PARENS = re.compile(r"[()]")
# Register #12 — the two barriers the frozen reference puts in front of a
# `return` inside a `match` arm: its typecheck in value position, its codegen as
# a statement. The codegen one names `defer` because `emit_simple_stmt` was
# written for defer bodies and the TMatch lowering routes arm bodies through it.
ARM_RETURN = re.compile(
    r"'return' inside a defer body is not supported"
    r"|block expression `\{ \.\.\. \}` must end with a trailing value expression")

# Register #83 - a `defer` in a match arm: the port runs it at the arm's end, the
# reference refuses it in its emitter with the defer-body message. The port gives
# the same words for a `defer` that really is in a defer body (its typecheck),
# so - as for #12 - "the port accepted" is what tells the two apart.
ARM_DEFER = re.compile(r"'defer' inside a defer body is not supported")
# ...and where that defer reads a live owner, the port refuses it the way it
# refuses the same defer in an `if` block (register #130), at the same position.
DEFER_READS = re.compile(r"defer body reads '[^']+', but '[^']+' is auto-dropped before deferred code runs")

# Register #116 - a user's trait named like one of the prelude's is the user's in
# the port and reaches nothing the prelude declares. The reference lets it
# replace the prelude's and refuses: in its own prelude, or in the user's code,
# where a prelude type's method or a prelude iterator has gone. Recognised from
# both sides at once - the source declares such a trait, the port accepted, and
# the reference's first error is one of those three losses.
PRELUDE_TRAIT_DECL = re.compile(r"^\s*(?:pub\s+)?trait\s+(Clone|Debug|Display|Eq|Fn|Hash|Iterator)\b", re.M)
PRELUDE_LOST = re.compile(r"^<prelude>:\d+:\d+: error:"
                          r"|no method '\w+' on type '\w+'"
                          r"|`for \w+ in \.\.\.` needs a `\.\.`")
# ...and register #136: a user alias the reference lets into its prelude. The
# loss is a refusal in its prelude, or one in the user's code that names the
# alias as the prelude's type parameter or as a type the prelude applies.
USER_ALIAS_DECL = re.compile(r"^\s*(?:pub\s+)?type\s+([A-Z]\w*)\b", re.M)
ALIAS_NAMED = re.compile(r"could not infer type parameter '(\w+)'|type alias '(\w+)' expects")


def alias_reached_prelude(src, oracle_diag):
    names = set(USER_ALIAS_DECL.findall(src))
    if not names:
        return False
    if oracle_diag.startswith("<prelude>:"):
        return True
    m = ALIAS_NAMED.search(oracle_diag)
    return bool(m) and (m.group(1) or m.group(2)) in names

# Register #126 - a `with` body is a block the port lowers as it lowers an arm: a
# `return` or a `defer` in one is the port's, and the reference refuses it with
# the words it uses for an arm. What tells the two apart is the block the
# reference's diagnostic stands in - the innermost arm or `with` body around it.
WITH_HEAD = re.compile(r"\s*with\s+\w+\s+in\b")
CHAR_LIT = re.compile(r"'(\\.|[^'\\])'")


def enclosing_block(src, line, col):
    """'with' or 'arm' for the innermost match arm or `with` body around the
    1-based position, or None. String and character literals and comments are
    skipped; any other block - an `if`, a loop - is transparent."""
    lines = src.split("\n")
    if line < 1 or line > len(lines):
        return None
    end = sum(len(l) + 1 for l in lines[:line - 1]) + col - 1
    stack, seg, i = [], 0, 0
    while i < min(end, len(src)):
        c = src[i]
        if c == '"':
            i += 1
            while i < len(src) and src[i] != '"':
                i += 2 if src[i] == "\\" else 1
        elif src.startswith("//", i):
            while i < len(src) and src[i] != "\n":
                i += 1
        elif c == "'" and CHAR_LIT.match(src, i):
            i = CHAR_LIT.match(src, i).end() - 1
        elif c == "{":
            head = src[seg:i]
            stack.append("with" if WITH_HEAD.match(head)
                         else "arm" if head.rstrip().endswith("=>") else None)
            seg = i + 1
        elif c == "}":
            if stack:
                stack.pop()
            seg = i + 1
        elif c == ";":
            seg = i + 1
        i += 1
    for kind in reversed(stack):
        if kind:
            return kind
    return None

# Register #13 - a translation unit with no entry point. The reference walks
# reachability from `main`, has no root, and declares the whole seam; the port
# declares what the emitted code references. Recognised from the EMISSIONS, and
# confined the way the register is: no entry point on either side, everything
# outside the seam-extern block identical, and the port's declarations a PROPER
# SUBSET of the reference's. A port that declared one the reference did not, or
# that dropped one in a program WITH an entry point, is a real finding and stays
# live - which is why neither is expressible through this test.
SEAM_EXTERN = re.compile(r"^\s*extern\b.*\bsys_\w+\s*\(")
C_ENTRY = re.compile(r"^\s*int main\s*\(", re.M)

# Register #81 - an aggregate a fn-pointer typedef's parameter names is declared
# ahead of the typedef by the port and not by the reference. Recognised the way
# #13 is: everything else identical, and the port's tag declarations a PROPER
# SUPERSET of the reference's.
TAG_DECL = re.compile(r"^struct \w+;$")


def _tag_decl_lines(c):
    return set(l for l in c.splitlines() if TAG_DECL.match(l))


def _without_tag_decls(c):
    return "\n".join(l for l in c.splitlines() if not TAG_DECL.match(l))


def _seam_extern_lines(c):
    return set(l.strip() for l in c.splitlines() if SEAM_EXTERN.match(l))


def _without_seam_externs(c):
    return "\n".join(l for l in c.splitlines() if not SEAM_EXTERN.match(l))


# Register #9 - `chip` is a word of the capability model the reference never
# learned: its parser stops on it, so its error stands on the word in the source
# and the reference cannot parse the program.
def reference_stops_at_chip(ev):
    pos = diag_pos(ev["oracle_diag"] or "")
    if not pos:
        return False
    lines = ev["src"].split("\n")
    n, col = int(pos[0]), int(pos[1])
    if not (0 < n <= len(lines) and re.match(r"chip\b", lines[n - 1][col - 1:])):
        return False
    p = subprocess.run([ORACLE, "--emit-ast", ev["oracle_path"]], capture_output=True, text=True)
    return p.returncode != 0


# Register #70 - the reference declares what its own C never uses: the port's C is
# the reference's with lines taken out, each the string header or a struct whose
# tag no other line names, and no string function is called.
DEAD_DECL = re.compile(r"^(#include <string\.h>|struct (ex_[A-Za-z0-9_]+) \{.*\};)$")
STRING_FNS = re.compile(r"strlen|memset|memcpy")


def reference_dead_declarations(co, cp):
    ol, pl = co.split("\n"), cp.split("\n")
    gone = []
    for op, i1, i2, _j1, _j2 in difflib.SequenceMatcher(None, ol, pl, autojunk=False).get_opcodes():
        if op == "delete":
            gone.extend(ol[i1:i2])
        elif op != "equal":
            return False
    if not gone or STRING_FNS.search(co):
        return False
    for line in gone:
        m = DEAD_DECL.match(line)
        if not m:
            return False
        if m.group(2) and sum(1 for l in ol if m.group(2) in l) != 1:
            return False
    return True


# Register #71 - the reference calls a prelude method it never emits, so its C
# cannot link. Recognised as #70 is, by the shape of the difference: the port's C
# is the reference's with functions added and nothing else - each a function the
# reference's C calls with no declaration and no definition, or one such a
# function calls that the reference's C does not define either.
IMPLICIT_DECL = re.compile(r"implicit declaration of function [^A-Za-z0-9_]*([A-Za-z0-9_]+)")
CALLED = re.compile(r"\b([A-Za-z_][A-Za-z0-9_]*)\s*\(")


def _defines(c, fn):
    return re.search(r"[ *]" + re.escape(fn) + r"\(.*\) \{$", c, re.M) is not None


def _function_lines(lines, fn):
    """The indices of fn's prototypes and of its definition, header to closing brace."""
    proto = re.compile(r"^\S.*[ *]" + re.escape(fn) + r"\(.*\);$")
    head = re.compile(r"^\S.*[ *]" + re.escape(fn) + r"\(.*\) \{$")
    out, i = set(), 0
    while i < len(lines):
        if proto.match(lines[i]):
            out.add(i)
        elif head.match(lines[i]):
            j = i
            while j < len(lines) and lines[j] != "}":
                j += 1
            out.update(range(i, j + 1))
            i = j
        i += 1
    return out


def reference_dropped_callee(co, cp):
    r = subprocess.run(["cc", "-ansi", "-Wimplicit-function-declaration", "-I", "src",
                        "-c", "-x", "c", "-", "-o", "/dev/null"],
                       input=co, capture_output=True, text=True, cwd=ROOT,
                       env=dict(os.environ, LC_ALL="C"))
    dropped = [fn for fn in set(IMPLICIT_DECL.findall(r.stderr)) if not _defines(co, fn) and _defines(cp, fn)]
    if not dropped:
        return False
    pl = cp.split("\n")
    added, todo = set(), list(dropped)
    while todo:
        fn = todo.pop()
        if fn in added:
            continue
        added.add(fn)
        span = _function_lines(pl, fn)
        for i in span:
            for callee in CALLED.findall(pl[i]):
                if callee not in added and _defines(cp, callee) and not _defines(co, callee):
                    todo.append(callee)
    keep = set(range(len(pl)))
    for fn in added:
        keep -= _function_lines(pl, fn)
    rest = [pl[i] for i in sorted(keep) if pl[i].strip()]
    return rest == [l for l in co.split("\n") if l.strip()]


# Register #235 - a cycle through an instance in an array: the reference walks
# the instance as its skeleton and arguments and names a shorter chain; the port
# names every instance on it. The same type, the reference's chain inside the
# port's, every node the port adds an instance - a generic of the program's, or
# the prelude's Option.
CYCLE = re.compile(r"recursive value type '([^']+)' \(cycle: ([^)]*)\)")


def _is_instance_node(name, src):
    base = name.split("::")[-1].split("_")[0]
    return base == "Option" or re.search(r"\b(struct|enum)\s+" + re.escape(base) + r"\s*<", src) is not None


def cycle_chain_through_instances(ev):
    mo, mp = CYCLE.search(ev["oracle_diag"] or ""), CYCLE.search(ev["port_diag"] or "")
    if not mo or not mp or mo.group(1) != mp.group(1):
        return False
    oc = [x.strip() for x in mo.group(2).split("->")]
    pc = [x.strip() for x in mp.group(2).split("->")]
    if len(pc) <= len(oc) or oc[0] != pc[0] or oc[-1] != pc[-1]:
        return False
    k = 0
    for node in pc:
        if k < len(oc) and node == oc[k]:
            k += 1
        elif not _is_instance_node(node, ev["src"]):
            return False
    return k == len(oc)


# Register #101 - the reference has no derive on a generic type: its line says so.
DERIVE_GENERIC = re.compile(r"@derive\(\w+\) on a generic (struct|enum) '[^']+' is not supported yet")
# Register #200 - the reference takes a head `X::Case` for the view `X` wherever
# one is declared, and names the module's enum against the view's.
VIEW_HEAD = re.compile(r"pattern matches '(?:\w+::)+(\w+)' but the value has type '(\w+)'")


def reference_view_head(ev):
    m = VIEW_HEAD.search(ev["oracle_diag"] or "")
    return (m is not None and m.group(1) == m.group(2)
            and re.search(r"^\s*(?:pub\s+)?view\s+" + re.escape(m.group(1)) + r"\s*\(", ev["src"], re.M) is not None)


# Refusals the user decided: the reference writes C and the port refuses, with a
# line no parity case gives where the reference writes C - #217/#218/#226 a
# declared type's name, #220/#233 a C keyword, #234 a method named `main`,
# #154-#156 a tuple holding an owner, #243 a polymorphic recursion, #171 a name
# of the compiler's and C's spellings.
DECIDED_REFUSALS = [
    (re.compile(r"' takes the name of the (prelude's \w+|instance) '"), "R217-declared-type-name"),
    (re.compile(r"' is a reserved C keyword"), "R220-c-keyword"),
    (re.compile(r"'main' must be at top level, not a method"), "R234-main-method"),
    (re.compile(r"a tuple cannot carry an owner - use a struct"), "R154-owner-tuple"),
    (re.compile(r"polymorphic recursion: '"), "R243-polymorphic-recursion"),
    (re.compile(r"' is a reserved name - one holding `__`"), "R171-reserved-name"),
]
# #242 a value cycle the reference misses: there the reference's C is not C at all,
# so a cycle the port finds in C that builds - warnings or not - is the port's own
# defect.
VALUE_CYCLE = re.compile(r"recursive value type '")
# #224's let-else head is refused in a match arm's words, so the line it names
# has to be a let-else.
LETELSE_HEAD = re.compile(r"pattern matches '[^']*' but the value has type|unknown enum '[^']*' in pattern")
LET_ELSE_LINE = re.compile(r"\blet\b.*\belse\b")


def decided_refusal(ev):
    """The decision a refusal of the port's own stands for, or None. Only where
    the reference wrote C: the same words where the reference refuses too are
    parity, and stay its business."""
    if ev["oracle_status"] != 0 or ev["port_status"] in (0, None):
        return None
    pd = ev["port_diag"] or ""
    for rx, name in DECIDED_REFUSALS:
        if rx.search(pd):
            return name
    if VALUE_CYCLE.search(pd) and ev["oracle_c"] is not None and not cc_valid(ev["oracle_c"]):
        return "R242-value-cycle"
    pos = diag_pos(pd)
    if pos and LETELSE_HEAD.search(pd):
        lines = ev["src"].split("\n")
        n = int(pos[0])
        if 0 < n <= len(lines) and LET_ELSE_LINE.search(lines[n - 1]):
            return "R224-let-else-head"
    return None


def registered_divergence(ev):
    """Name the registered divergence that explains this evidence, or None.

    Each test is a MECHANISM on observed behaviour:
      #9  the oracle refuses a word the port implements — its own diagnostic says so
      #7  both compiled, and the emissions differ ONLY in parentheses
      #81 both compiled, and the port's emission ONLY adds aggregate tag
          declarations
      #83 the port compiled a `defer` in a match arm the reference refuses, or
          refused it for reading a live owner (#130)
      #126 the same for a `return` or a `defer` whose innermost block is a
          `with` body
      #116 a user trait named like a prelude trait: the port accepted, the
          reference lost the prelude's trait, method or iterator; #136 the same
          for a user alias, the reference refusing in its prelude or naming the
          alias as one of the prelude's parameters
      #217... a refusal the user decided, from the port's own line where the
          reference wrote C (`decided_refusal`)
      #235 both refuse a cycle at one type, the reference's chain inside the
          port's and every node the port adds an instance; #101 both refuse,
          the reference because a derive on a generic is not supported; #200
          both refuse, the reference naming a module's enum against a view's
          bare name
      #70 both compiled, the port's C the reference's with declarations its
          C never uses taken out; the reference's C is no C at all (cc -ansi
          refuses it) and the port's is; #71 the reference's C calls a
          function it never declares or defines, and the port's defines it
      #5  reserved for defer x loop-jump, which is a semantic difference rather
          than a lexical one and is still recognised from the source
    """
    if (CAP_RESERVED.search(ev["oracle_diag"]) or CAP_SEAM.search(ev["oracle_diag"])
            or reference_stops_at_chip(ev)):
        return "kernel-era-superset"          # register #9
    decided = decided_refusal(ev)
    if decided:
        return decided                        # registers #154-#156, #217-#220, #224, #226, #233, #234, #242, #243
    # #12 — a jump out of a match arm (`return`; in value position also `break`
    # and `continue`): the port lowers it, the reference refuses it. The label
    # predates the widening and stays, since the filter cases name it. The
    # discriminator is BEHAVIOURAL, not the message: a `return`
    # that really is inside a `defer` is rejected by the PORT too (it carries the
    # same check), so "the port accepted" is what separates the arm case from the
    # defer case that shares the wording.
    if (ev["port_status"] == 0 and PRELUDE_TRAIT_DECL.search(ev["src"])
            and PRELUDE_LOST.search(ev["oracle_diag"] or "")):
        return "R116-prelude-boundary"        # register #116
    if ev["port_status"] == 0 and alias_reached_prelude(ev["src"], ev["oracle_diag"] or ""):
        return "R116-prelude-boundary"        # register #136
    pos = diag_pos(ev["oracle_diag"])
    if (pos is not None
            and enclosing_block(ev["src"], int(pos[0]), int(pos[1])) == "with"
            and (ARM_RETURN.search(ev["oracle_diag"]) or ARM_DEFER.search(ev["oracle_diag"]))
            and (ev["port_status"] == 0 or DEFER_READS.search(ev["port_diag"] or ""))):
        return "R126-with-block"              # register #126
    if ev["port_status"] == 0 and ARM_RETURN.search(ev["oracle_diag"]):
        return "R12-arm-return"               # register #12
    if ARM_DEFER.search(ev["oracle_diag"]) and (
            ev["port_status"] == 0 or DEFER_READS.search(ev["port_diag"] or "")):
        return "R83-arm-defer"                # registers #83, #130
    # #11 — both reject, at DIFFERENT positions: each side found a different
    # error first, because their passes run in a different order. Same position
    # with different text is a real message divergence and stays B1.
    if (ev["oracle_status"] not in (0, None) and ev["port_status"] not in (0, None)
            and ev["oracle_diag"] != ev["port_diag"]
            and diag_pos(ev["oracle_diag"]) != diag_pos(ev["port_diag"])):
        return "multi-error-pass-order"       # register #11
    if ev["oracle_status"] not in (0, None) and ev["port_status"] not in (0, None):
        if cycle_chain_through_instances(ev):
            return "R235-cycle-chain"         # register #235
        if DERIVE_GENERIC.search(ev["oracle_diag"] or ""):
            return "R101-derive-generic"      # register #101
        if reference_view_head(ev):
            return "R200-view-head"           # register #200
    co, cp = ev["oracle_c"], ev["port_c"]
    if co is not None and cp is not None and co != cp:
        if PARENS.sub("", co) == PARENS.sub("", cp):
            return "R7-mixed-bitwise-parens"  # register #7 — parens ALONE differ
        if (not C_ENTRY.search(co) and not C_ENTRY.search(cp)
                and _without_seam_externs(co) == _without_seam_externs(cp)
                and _seam_extern_lines(cp) < _seam_extern_lines(co)):
            return "R13-noentry-seam-externs"  # register #13
        if (_without_tag_decls(co) == _without_tag_decls(cp)
                and _tag_decl_lines(co) < _tag_decl_lines(cp)):
            return "R81-fnptr-param-tags"     # register #81
        if ev["oracle_status"] == 0 and ev["port_status"] == 0 and cc_valid(cp):
            if reference_dead_declarations(co, cp):
                return "R70-dead-declarations"    # register #70
            if not cc_valid(co):
                return "reference-c-not-c"
            if reference_dropped_callee(co, cp):
                return "R71-dropped-callee"       # register #71
    if re.search(r"\bdefer\b", ev["src"]) and re.search(r"\b(break|continue)\b", ev["src"]):
        return "R5-defer-loopjump"            # register #5
    return None


# The first single strategy: CONSTRUCT-WRAPPING. A run of
# statements in a recipient body is wrapped in one construct, which composes that
# code with a construct it was never written next to. That is the class this
# era's defects actually lived in (seal x defer, seal x match-arm x return);
# donor-block splicing across files came later.
# `seal` IS in the vocabulary, on the corrected reading of 3.3: a capability
# construct blocks F1 for that input and nothing else, so seal-wraps are hunted
# with F2/F3/F4 — which is where this era's own defects would have surfaced.
WRAPPERS = [
    ("seal", "seal {", "}"),
    ("defer", "defer {", "}"),
    ("block", "{", "}"),
    ("if", "if true {", "}"),
    ("while", "while false {", "}"),
]


def read(path):
    with open(path, "r", encoding="utf-8", errors="replace") as fh:
        return fh.read()


STRLIT = re.compile(r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'')
LINE_COMMENT = re.compile(r"//.*$")
CONTAINER = re.compile(
    r"^\s*(?:pub\s+)?(?:extern\s+)?(fn|impl|struct|enum|trait|mod|match|union|view)\b")


def _code(line):
    """The line with string literals and comments blanked, so delimiter counting
    is not fooled by a `{` inside a message."""
    return LINE_COMMENT.sub("", STRLIT.sub('""', line))


def stmt_boundaries(src):
    """Statement RANGES inside function bodies: (start, end, depth).

    The first version offered every line at brace depth > 0, so a wrap could cut a
    multi-line expression in half. That was the single largest cause of death on
    the shipped stream — `expected expression`, 154 of 600 inputs at seed 1,
    ahead of every other message. A range now begins only where a statement can
    begin (paren/bracket depth zero, previous line closed) and ends where that
    statement closes with its delimiters back where they started.
    """
    rows = []
    depth = inner = 0
    stack = []
    stacks = []
    for m in re.finditer(r"[^\n]*\n?", src):
        line = m.group(0)
        if not line:
            break
        code = _code(line)
        db = code.count("{") - code.count("}")
        di = (code.count("(") - code.count(")")
              + code.count("[") - code.count("]"))
        rows.append((m.start(), m.end(), depth, inner, code.strip(), db, di))
        stacks.append(list(stack))
        kind_m = CONTAINER.match(code)
        kind = kind_m.group(1) if kind_m else "block"
        for _ in range(max(0, code.count("{") - code.count("}"))):
            stack.append(kind)
        for _ in range(max(0, code.count("}") - code.count("{"))):
            if stack:
                stack.pop()
        depth += db
        inner += di

    starts = []
    prev_closed = True
    for r, st in zip(rows, stacks):
        text = r[4]
        # A statement position is inside a FUNCTION BODY. Brace depth alone also
        # matches an `enum` variant list, a `struct` field list, an `impl` body
        # and a `match` arm list — and wrapping one of those is what produced the
        # stream's loudest divergences: `expected '|' (next variant)`, `expected
        # 'fn' or 'type' inside 'impl' block`, and the item-dispatch diagnostic
        # (which no seed produces unmutated — measured: 0 of 250).
        inside_fn = "fn" in st and st[-1:] in (["fn"], ["block"])
        starts.append(bool(inside_fn and r[3] == 0 and prev_closed and text
                           and not text.startswith(
                               ("|", "=>", "else", "}", ")", "]", "@", "#"))))
        if text:
            prev_closed = text.endswith((";", "{", "}"))

    out = []
    for i, r in enumerate(rows):
        if not starts[i]:
            continue
        d, inn = r[2], r[3]
        cd, ci = d, inn
        for j in range(i, len(rows)):
            cd += rows[j][5]
            ci += rows[j][6]
            if cd == d and ci == inn and rows[j][4].endswith((";", "}")):
                out.append((r[0], rows[j][1], d))
                break
    return out


def _span(bounds, i, want):
    """Extend a start index over ADJACENT ranges at the same depth.

    Ranges nest, so consecutive entries are not necessarily siblings; taking
    `bounds[i+span-1][1]` blindly is how a span comes to end inside itself.
    """
    d, start, end, n = bounds[i][2], bounds[i][0], bounds[i][1], 1
    j = i + 1
    while n < want and j < len(bounds):
        if bounds[j][2] == d and bounds[j][0] == end:
            end = bounds[j][1]
            n += 1
            j += 1
        else:
            break
    return start, end, n


BOUND = re.compile(r"\blet\s+(?:mut\s+)?([a-z_][A-Za-z0-9_]*)")


def _rest_of_block(src, end, depth):
    """Text from `end` to the close of the block the span sits in."""
    out = []
    d = depth
    for line in src[end:].split("\n"):
        code = _code(line)
        out.append(code)
        d += code.count("{") - code.count("}")
        if d < depth:
            break
    return "\n".join(out)


def _escapes(src, start, end, depth):
    """Does the span bind a name that is USED after it in the same block?

    Wrapping such a span moves the binding into a nested scope, and since the
    block-scope fix the port correctly answers `undefined variable` — 53 of 600
    inputs at seed 1, the largest non-parse killer. The wrap is legal; it just
    stops testing anything past name resolution.
    """
    names = set(m.group(1) for m in BOUND.finditer(src[start:end]))
    if not names:
        return False
    rest = _rest_of_block(src, end, depth)
    return any(re.search(r"\b%s\b" % re.escape(n), rest) for n in names)


def wrap(src, rng, avoid_escape=True):
    """Apply one construct-wrap. Returns (text, note) or None."""
    bounds = stmt_boundaries(src)
    if not bounds:
        return None
    order = list(range(len(bounds)))
    rng.shuffle(order)
    fallback = None
    for i in order:
        start, end, n = _span(bounds, i, rng.randint(1, 3))
        name, open_tok, close_tok = WRAPPERS[rng.randrange(len(WRAPPERS))]
        body = src[start:end]
        indent = re.match(r"[ \t]*", body).group(0)
        new = f"{indent}{open_tok}\n{body}{indent}{close_tok}\n"
        out = src[:start] + new + src[end:]
        if out == src:
            continue
        got = (out, f"{name}@{start}+{n}")
        if avoid_escape and _escapes(src, start, end, bounds[i][2]):
            fallback = fallback or got
            continue
        return got
    return fallback



KEYWORDS = {
    "let", "mut", "if", "else", "while", "for", "return", "break", "continue",
    "match", "fn", "struct", "enum", "impl", "trait", "mod", "use", "pub",
    "extern", "const", "static", "defer", "seal", "ward", "rune", "sigil", "own",
    "as", "true", "false", "type", "view", "new", "in", "where", "try", "self",
}

IDENT = re.compile(r"\b([a-z_][A-Za-z0-9_]*)\b")


def harvest(seeds, limit_per_file=12):
    """Whole, well-formed simple statements, for grafting.

    The design named recombination; the first version shipped only construct-wraps,
    whose inputs died in the parser 40% of the time. A grafted statement is
    parsable BY CONSTRUCTION — it already parsed where it came from — so the
    distribution moves toward the stages that have not been exercised.
    """
    pool = []
    for path in seeds:
        src = read(path)
        depth = 0
        taken = 0
        for line in src.split("\n"):
            body = line.strip()
            opens, closes = line.count("{"), line.count("}")
            if (depth > 0 and body.endswith(";") and not body.startswith("//")
                    and opens == closes and taken < limit_per_file
                    and not body.startswith(("return", "break", "continue", "use ", "pub "))
                    and len(body) < 90):
                pool.append(body)
                taken += 1
            depth += opens - closes
    return pool


def bindings_before(src, offset):
    """Names bound above `offset` — params of the enclosing fn, and `let`s."""
    head = src[:offset]
    names = set()
    for m in re.finditer(r"\blet\s+(?:mut\s+)?([a-z_][A-Za-z0-9_]*)", head):
        names.add(m.group(1))
    fn = None
    for m in re.finditer(r"\bfn\s+[A-Za-z0-9_]*\s*\(([^)]*)\)", head):
        fn = m.group(1)
    if fn:
        for part in fn.split(","):
            m = re.match(r"\s*(?:mut\s+)?([a-z_][A-Za-z0-9_]*)\s*:", part)
            if m:
                names.add(m.group(1))
    return sorted(names)


CONSTRUCT_LOCAL = re.compile(
    r"\blet\s+(?:mut\s+)?([a-z_][A-Za-z0-9_]*)"
    r"|\bfor\s+([a-z_][A-Za-z0-9_]*)\s+in\b"
    r"|\bwith\s+([a-z_][A-Za-z0-9_]*)\s+in\b"
    r"|::[A-Za-z0-9_]+\s*[({]\s*([a-z_][A-Za-z0-9_]*)")


def construct_locals(text):
    """Names a whole construct binds for itself — `let`, loop and projection
    counters, and the first payload name of a pattern. Rewriting one of these
    breaks the construct, which a statement-level fixup never had to consider."""
    out = set()
    for m in CONSTRUCT_LOCAL.finditer(text):
        for g in m.groups():
            if g:
                out.add(g)
    return out


def fixup_bindings(stmt, avail, rng, local=None):
    """Rebind the graft's free names to names that exist HERE.

    Single biggest lever from parse-survival to typecheck-survival: a grafted
    statement parses anywhere, but `undefined variable` kills it immediately
    unless its names mean something at the destination.
    """
    if not avail:
        return stmt
    if local is None:
        local = set(m.group(1) for m in re.finditer(
            r"\blet\s+(?:mut\s+)?([a-z_][A-Za-z0-9_]*)", stmt))

    def sub(m):
        name = m.group(1)
        if name in KEYWORDS or name in local:
            return name
        start, end = m.span()
        after = stmt[end:end + 2]
        if after.startswith("(") or after.startswith("::"):
            return name          # a call or a path — leave it alone
        if stmt[max(0, start - 1):start] == ".":
            return name          # a field or method name
        return avail[rng.randrange(len(avail))]

    return IDENT.sub(sub, stmt)


def self_pool(src):
    """Statements harvested from the RECIPIENT itself.

    Measured lever: a cross-file graft parses but dies in typecheck, because the
    fixup can rebind names and cannot reconcile TYPES. A statement lifted from
    the same program already has both — so the composition is new while the
    types stay sound, which is the combination the witness needs.
    """
    out = []
    depth = 0
    for line in src.split("\n"):
        body = line.strip()
        opens, closes = line.count("{"), line.count("}")
        if (depth > 0 and body.endswith(";") and not body.startswith("//")
                and opens == closes and len(body) < 90
                and not body.startswith(("return", "break", "continue", "use ", "pub "))):
            out.append(body)
        depth += opens - closes
    return out


def graft(src, rng, pool):
    """Splice one donor statement into a statement position."""
    mine = self_pool(src)
    if mine and rng.random() < 0.8:
        pool = mine
    if not pool:
        return None
    bounds = [b for b in stmt_boundaries(src) if b[2] >= 1]
    if not bounds:
        return None
    i = rng.randrange(len(bounds))
    start = bounds[i][0]
    donor = pool[rng.randrange(len(pool))]
    # The graft's OWN `let` names are minted fresh. A donor that binds `v` lands
    # next to the recipient's `v` and is rejected by the shadowing rule this
    # session landed — measured as this operator's dominant death (82 of 349
    # single grafts opened with `variable ...`), and a rejection that says
    # nothing about the composition the graft was made to test.
    donor = re.sub(r"\blet(\s+(?:mut\s+)?)([a-z_][A-Za-z0-9_]*)",
                   lambda m: f"let{m.group(1)}g{rng.randrange(1 << 20):x}_{m.group(2)}",
                   donor)
    fixed = fixup_bindings(donor, bindings_before(src, start), rng)
    indent = re.match(r"[ \t]*", src[start:]).group(0)
    out = src[:start] + f"{indent}{fixed}\n" + src[start:]
    return (out, f"graft@{start}") if out != src else None


CONSTRUCT_HEAD = re.compile(r"^(match|while|for|if|defer|seal|loop|with)\b")


def free_names(text):
    """Lowercase identifiers a construct uses without binding — every one of them
    is something the destination has to supply."""
    local = construct_locals(text)
    out = set()
    for m in IDENT.finditer(text):
        name = m.group(1)
        end = m.end()
        if (name in KEYWORDS or name in local
                or text[end:end + 1] == "(" or text[end:end + 2] == "::"
                or text[max(0, m.start() - 1):m.start()] == "."):
            continue
        out.add(name)
    return out


def harvest_constructs(seeds, limit_per_file=8, max_lines=16):
    """Whole CONSTRUCTS lifted from corpus programs, for CROSS-FILE implantation.

    The design's sentence is specific: "it takes a construct from one corpus
    program and implants it inside another (a `seal` block from here, a `match`
    from there, nested)". The first version wrapped a recipient's OWN statements
    and the second grafted single statements — neither crosses a construct between
    two programs, which is the composition class this era's defects lived in.
    """
    out = []
    for path in seeds:
        src = read(path)
        lines = src.split("\n")
        depth = 0
        taken = 0
        for i, line in enumerate(lines):
            code = _code(line)
            body = code.strip()
            if (depth > 0 and taken < limit_per_file
                    and CONSTRUCT_HEAD.match(body) and body.endswith("{")):
                d = 0
                for j in range(i, min(i + max_lines, len(lines))):
                    c = _code(lines[j])
                    d += c.count("{") - c.count("}")
                    if d == 0:
                        text = "\n".join(lines[i:j + 1])
                        if len(text) < 600:
                            out.append((textwrap.dedent(text), path))
                            taken += 1
                        break
            depth += code.count("{") - code.count("}")
    return out


def implant(src, rng, constructs, base):
    """Splice a construct from a DIFFERENT corpus program into this one.

    The donor keeps the names it binds for itself; only its free names are
    rebound to what is visible at the destination. The result is a composition
    neither program contained — which is the point (3.1).
    """
    donors = [c for c in constructs if c[1] != base]
    if not donors:
        return None
    bounds = stmt_boundaries(src)
    if not bounds:
        return None
    # Prefer a SELF-CONTAINED donor: the fixup can rebind a free name but cannot
    # give it the right type, so every free name is a chance to die in typecheck
    # before the composition has been tested. Best of a few draws, which keeps
    # the choice random and still biased the way the measurement points.
    text, donor_path = min(
        (donors[rng.randrange(len(donors))] for _ in range(3)),
        key=lambda c: len(free_names(c[0])))
    # The destination must have something to rebind TO. `fixup_bindings` returns
    # the donor untouched when nothing is visible, and the donor's names then
    # mean nothing here — measured as this operator's dominant death by a wide
    # margin (103 of 351 single implants died on `undefined variable`). Take the
    # richest of a few candidate positions rather than the first one drawn.
    picks = [bounds[rng.randrange(len(bounds))][0] for _ in range(4)]
    start = max(picks, key=lambda s: len(bindings_before(src, s)))
    avail = bindings_before(src, start)
    if not avail:
        return None
    fixed = fixup_bindings(text, avail, rng, local=construct_locals(text))
    indent = re.match(r"[ \t]*", src[start:]).group(0)
    block = "\n".join(indent + ln if ln.strip() else ln
                      for ln in fixed.split("\n"))
    out = src[:start] + block + "\n" + src[start:]
    if out == src:
        return None
    return out, f"implant<{os.path.basename(donor_path)[:-4]}>@{start}"


class Mixer:
    """Operator weights steered by the measured death-per-stage split (3.2).

    "The distribution must be MEASURED and must steer the generator, not be
    discovered later as an excuse." Until now the mix was `--graft-rate`: a
    constant chosen by hand, which is a setting, not steering. Each operator now
    earns its share from the stage its inputs actually reach, and the weights are
    REPORTED at the end — a steering nobody can read is a silent cap (I-F4).
    """

    # The objective is REACHING CODEGEN, so the reward has to say that. A first
    # cut scored `typecheck` at 0.5 and the mixer converged on the two operators
    # with the LOWEST codegen survival (graft 4.0%, implant 2.0%) over the one
    # with the highest (wrap 9.4%) — because reliably dying one stage later beat
    # occasionally arriving. A reward that is not the objective steers away from
    # it, confidently.
    REWARD = {"parse": 0.0, "typecheck": 0.1, "codegen": 0.9, "ok": 1.0}

    def __init__(self, ops, alpha=0.12, floor=0.03, sharpen=2):
        self.w = {o: 0.5 for o in ops}
        self.used = {o: 0 for o in ops}
        self.stage = {o: {} for o in ops}
        self.novel = {o: 0 for o in ops}
        self.alpha, self.floor, self.sharpen = alpha, floor, sharpen

    def pick(self, rng):
        # Sharpened, because an input uses several operators and they all take
        # the same credit: the averages separate by a factor, not by a margin,
        # and proportional selection would keep the mix nearly uniform. The floor
        # keeps every operator alive — an operator selected out of the stream is
        # a silent cap (I-F4), and its share is reported either way.
        share = {o: max(self.floor, v) ** self.sharpen for o, v in self.w.items()}
        total = sum(share.values())
        r = rng.random() * total
        for o, v in share.items():
            r -= v
            if r <= 0:
                return o
        return next(iter(self.w))

    def credit(self, ops, stage, novel=False):
        # Stage depth is the DENSE signal — it moves on every input and makes
        # learning possible at all. A new signature is the SPARSE one, and it is
        # what the fuzzer is actually for. Depth alone measured badly: the
        # deepest-reaching mix found 19 distinct signatures where the shallower
        # shipped one found 35, because most findings live in the rejection tail
        # that survival trades away. An objective that is only half the purpose
        # optimises away the other half.
        r = self.REWARD.get(stage, 0.0) + (1.0 if novel else 0.0)
        for o in set(ops):
            self.w[o] = (1 - self.alpha) * self.w[o] + self.alpha * r
            self.used[o] += 1
            self.stage[o][stage] = self.stage[o].get(stage, 0) + 1
            if novel:
                self.novel[o] = self.novel.get(o, 0) + 1

    def report(self):
        rows = []
        for o in sorted(self.w, key=lambda k: -self.w[k]):
            split = " ".join(f"{k}={v}" for k, v in sorted(self.stage[o].items()))
            rows.append(f"  {o:<8} weight={self.w[o]:.3f} used={self.used[o]:<5} "
                        f"new-sigs={self.novel[o]:<3} {split}")
        return "\n".join(rows)


def pick_base(seeds, weights, rng):
    if not weights:
        return seeds[rng.randrange(len(seeds))]
    total = sum(weights)
    r = rng.random() * total
    for s, w in zip(seeds, weights):
        r -= w
        if r <= 0:
            return s
    return seeds[-1]


def generate(seeds, rng, wraps, pool=None, rate=0.25,
             constructs=None, mixer=None, weights=None):
    """Build one input. Returns (text, base, notes, ops) or None.

    `ops` is what the mixer credits: an operator is judged by the stage its
    inputs reach, so the generator has to say which ones it used.
    """
    base = pick_base(seeds, weights, rng)
    src = read(base)
    rel = os.path.relpath(base, ROOT)
    notes, ops = [], []
    for _ in range(wraps):
        if mixer is not None:
            op = mixer.pick(rng)
        elif pool and rng.random() < rate:
            op = "graft"
        else:
            op = "wrap"
        got = None
        if op == "graft" and pool:
            got = graft(src, rng, pool)
        elif op == "implant" and constructs:
            got = implant(src, rng, constructs, base)
        if got is None:
            op, got = "wrap", wrap(src, rng)
        if got is None:
            break
        src, note = got
        notes.append(note)
        ops.append(op)
    if not notes:
        return None
    return src, rel, notes, ops


def run(binary, path, cout, budget_s, rss_mb, _uncapped=False):
    """Run one compiler. Returns (status, first_stderr_line, c_text, kind).

    kind is '' normally, 'ice' for the crash class, 'timeout'/'rss' for the budget
    class — each
    detected by the MECHANISM 5.1 names, not by a label.
    """
    def limit():
        resource.setrlimit(resource.RLIMIT_AS, (rss_mb * 1024 * 1024,) * 2)
    cap = None if _uncapped else limit

    # Peak RSS is read from the CHILDREN accounting, not from a parent-side
    # MemoryError: the cap bounds the child's address space, so the child is the
    # one that fails, and `except MemoryError` here could never fire. It sat as
    # dead code because the class it belongs to had never been exercised.
    try:
        p = subprocess.run(
            [binary, "--target", "c", "--c-out", cout, path],
            capture_output=True, text=True, timeout=budget_s, preexec_fn=cap,
        )
    except subprocess.TimeoutExpired:
        return (None, "", None, "timeout", 0)
    # The cap DOES bite - a child over it dies on a signal - but so does an ICE,
    # and `ru_maxrss` is a running maximum over all children so it cannot
    # attribute a peak to this one. Signal alone would therefore report every
    # memory kill as an ICE. Separated by a one-variable experiment instead: on a
    # signal death, run the same input ONCE more with the cap lifted. Recovering
    # means the cap was the cause (F4); dying again means the compiler was (F2).
    # It costs an extra run only on the rare failure path.
    if p.returncode is not None and p.returncode < 0 and not _uncapped:
        again = run(binary, path, cout, budget_s, rss_mb, _uncapped=True)
        # The variable is the CAP, so the outcome that answers is "died on a
        # signal or not" - not "succeeded or not". Requiring success meant an
        # input the compiler legitimately REJECTS could never be attributed to
        # the cap, and a seed whose inputs all get rejected made F4's rss class
        # unreachable while the mechanism underneath worked perfectly. Measured:
        # RLIMIT_AS at 2MB kills a compile of `fn main() { println(1); }`.
        if again[0] is not None and again[0] >= 0:
            return (None, "", None, "rss", 0)
        return again

    err = p.stderr or ""
    lines = [ln for ln in err.splitlines() if ln.strip()]
    # The verdict is the first ERROR, never the first LINE. An earlier version compared
    # the first non-blank line and so compared a `warning: unused parameter`
    # against the other side's silence — a finding the port's own probe canon
    # already names as a trap. Warnings are counted, never compared.
    nwarn = sum(1 for ln in lines if "warning:" in ln)
    first = next((ln for ln in lines if "error:" in ln), "")
    if not first and p.returncode != 0:
        first = next((ln for ln in lines if "warning:" not in ln), "")
    kind = ""
    if p.returncode == 134 or "internal:" in err:
        kind = "ice"
    elif p.returncode < 0:
        kind = "ice"
    c = None
    if os.path.exists(cout):
        c = read(cout)
        os.unlink(cout)
    return (p.returncode, first, c, kind, nwarn)


def phase_ok(flag, path, budget_s):
    """Does the port complete this PHASE on this input?"""
    try:
        p = subprocess.run([PORT, flag, "-o", os.devnull, path],
                           capture_output=True, text=True, timeout=budget_s)
    except subprocess.TimeoutExpired:
        return False
    return p.returncode == 0


def death_stage(ev, path, budget_s):
    """Which stage this input died in — asked of the compiler, not of its wording.

    An earlier version split parse from typecheck by looking for `expected` in the
    diagnostic, and measured against the two corpora that is not a mechanism: a
    type mismatch reads `return: expected i32, got bool` (same word, other
    stage), while the item-dispatch diagnostic it used to print contained neither — so
    88 of 600 inputs at seed 1 were filed as typecheck deaths that never reached
    the typechecker. The phase flags answer the question the phase itself
    answers, and they add the stage 3.2 names but nothing yet counted: CODEGEN,
    where an input parses and typechecks and still emits nothing.
    """
    if ev["port_status"] == 0:
        return "ok"
    if ev["port_kind"] in ("timeout", "rss"):
        return "budget"
    if not phase_ok("--emit-ast", path, budget_s):
        return "parse"
    if not phase_ok("--emit-typed-ir", path, budget_s):
        return "typecheck"
    return "codegen"


def seed_weights(seeds, budget_s):
    """Down-weight bases the port cannot parse UNMUTATED.

    Steering applies to the base too: a seed whose item kinds the port announces
    it has not ported (register #10) spends the stream's budget re-announcing a
    known border. Demoted, never dropped — the class stays in the stream and the
    count is reported, because a silent exclusion is a silent cap (I-F4).
    """
    weights, demoted = [], 0
    for s in seeds:
        if phase_ok("--emit-ast", s, budget_s):
            weights.append(1.0)
        else:
            weights.append(0.1)
            demoted += 1
    return weights, demoted


def strip_pos(line, path):
    """Diagnostics carry the input path; the two runs use different temp files."""
    return line.replace(path, "INPUT")


def cc_errors(c):
    """Every error this emission gives under the project's own standard."""
    r = subprocess.run(
        ["cc", "-O2", "-ansi", "-pedantic", "-Wall", "-Werror", "-I", "src",
         "-c", "-x", "c", "-", "-o", "/dev/null"],
        input=c, capture_output=True, text=True, cwd=ROOT)
    if r.returncode == 0:
        return []
    keys = [ln.split(": error:")[-1].strip()[:90] for ln in r.stderr.splitlines() if ": error:" in ln]
    return keys or [""]


def cc_check(c):
    """The cc class: does this emission survive the project's own standard?"""
    errors = cc_errors(c)
    return errors[0] if errors else None


def cc_valid(c):
    """Is this emission C at all? No -Wall, no -Werror: only a hard error says no."""
    r = subprocess.run(["cc", "-ansi", "-I", "src", "-c", "-x", "c", "-", "-o", "/dev/null"],
                       input=c, capture_output=True, text=True, cwd=ROOT)
    return r.returncode == 0


def observe(src, tmp_o, tmp_p, args):
    """Run both sides and record WHAT HAPPENED. No judgement here on purpose —
    triage is a separate step so its verdicts rest on evidence rather than on
    whatever the classifier happened to notice first (Z4)."""
    so, eo, co, ko, wo = run(ORACLE, tmp_o, tmp_o + ".c", args.budget, args.rss)
    sp, ep, cp, kp, wp = run(PORT, tmp_p, tmp_p + ".c", args.budget, args.rss)
    return {
        "src": src, "oracle_path": tmp_o,
        "oracle_status": so, "port_status": sp,
        "oracle_diag": strip_pos(eo, tmp_o), "port_diag": strip_pos(ep, tmp_p),
        "oracle_c": co, "port_c": cp,
        "oracle_kind": ko, "port_kind": kp,
        "oracle_warn": wo, "port_warn": wp,
    }


def classify(ev, args):
    """(kind, signature) or (None, None). Signature drives the shrinker (Z5).

    A registered divergence disqualifies F1 and F1 ONLY (3.3): F2/F3/F4 are
    properties of one side, so they stay live.
    """
    ko, kp = ev["oracle_kind"], ev["port_kind"]
    if ko in ("timeout", "rss") or kp in ("timeout", "rss"):
        side = "oracle" if ko else "port"
        return "F4", f"F4:{side}:{ko or kp}"
    if ko == "ice" or kp == "ice":
        side = "oracle" if ko == "ice" else "port"
        msg = ev["oracle_diag"] if ko == "ice" else ev["port_diag"]
        return "F2", f"F2:{side}:{msg[:90]}"

    blocked = registered_divergence(ev)
    so, sp = ev["oracle_status"], ev["port_status"]
    if not blocked:
        if so != sp:
            return "F1", f"F1:status:{so}vs{sp}"
        if ev["oracle_diag"] != ev["port_diag"]:
            # Positions are NORMALISED out of the signature and kept as a
            # relation. They were in it verbatim, and the shrinker rejects any
            # reduction whose signature changed (Z5) — so deleting a line above
            # the error moved the line number, changed the signature, and was
            # refused. A shrinker that cannot delete anything before the defect
            # is not a shrinker; measured, one finding came back 34 -> 32 lines.
            rel = "samepos" if diag_pos(ev["oracle_diag"]) == diag_pos(ev["port_diag"]) else "diffpos"
            return "F1", (f"F1:diag:{rel}:oracle[{msg_only(ev['oracle_diag'])[:60]}]"
                          f"port[{msg_only(ev['port_diag'])[:60]}]")
        if so == 0 and ev["oracle_c"] is not None and ev["port_c"] is not None \
                and ev["oracle_c"] != ev["port_c"]:
            return "F1", "F1:emitted-c"
    if sp == 0 and ev["port_c"] is not None and args.cc:
        key = cc_check(ev["port_c"])
        if key:
            return "F3", f"F3:{key}"
    return None, None


def triage(kind, sig, ev):
    """Three buckets, assigned by MECHANISM.

    "The port differs" is an observation. Each verdict below is a narrowing
    measurement that ends in one variable: WHICH SIDE misbehaved, or WHICH
    registered mechanism explains the difference. Where no measurement decides,
    the answer is B? — an honest absence, never a guess wearing a bucket's name.
    """
    reg = registered_divergence(ev)

    # F2/F4 are properties of ONE side, so the side IS the one variable.
    if kind in ("F2", "F4"):
        side = "oracle" if sig.split(":")[1] == "oracle" else "port"
        if side == "oracle":
            return "B3", "the FROZEN reference crashed or hung; it cannot be fixed, only registered"
        return "B1", "the port crashed or hung where the reference completed"

    # F3 needs no divergence, so the one variable is whether the two agree.
    if kind == "F3":
        if ev["oracle_c"] is not None and ev["oracle_c"] == ev["port_c"]:
            return "B3", "both emit the same C and it fails -Werror — the defect is the reference's, and it is frozen"
        if reg:
            if ev["oracle_c"] is not None and sig[len("F3:"):] in cc_errors(ev["oracle_c"]):
                return "B3", (f"the port's C fails -Werror on an error the reference's C has too, {reg} aside"
                              " - the defect is the reference's, and it is frozen")
            return "B2", f"emissions differ only by {reg}; the failing side is the port's improvement"
        return "B1", "the port's emission alone fails -Werror"

    # F1: the one variable is whether a registered mechanism explains it.
    if reg:
        return "B2", f"explained by {reg}, recognised from observed behaviour"
    return "B1", "the reference defines the behaviour and the port does not reproduce it"


def write_tmp(d, name, src):
    path = os.path.join(d, name)
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(src)
    return path


def shrink(src, sig, tmpdir, args, rounds=200):
    """Line-wise minimisation that preserves the SIGNATURE, not just the predicate.

    Z5: a reduction that still fails but fails DIFFERENTLY is rejected, because a
    shrinker without a signature hands back a fixture for someone else's defect.
    """
    best = src
    changed = True
    guard = 0
    while changed and guard < rounds:
        changed = False
        lines = best.split("\n")
        i = 0
        while i < len(lines):
            guard += 1
            if guard >= rounds:
                break
            cand = "\n".join(lines[:i] + lines[i + 1:])
            if not cand.strip():
                i += 1
                continue
            o = write_tmp(tmpdir, "shrink_o.exl", cand)
            p = write_tmp(tmpdir, "shrink_p.exl", cand)
            k, s = classify(observe(cand, o, p, args), args)
            if s == sig:
                best = cand
                lines = cand.split("\n")
                changed = True
            else:
                i += 1
    return best



def selftest(args):
    """Recogniser floors, both directions.

    A filter's false POSITIVE eats budget in silence; its false NEGATIVE drowns
    real findings in noise. The first version shipped one of each, so the cases below
    assert what MUST be recognised AND what must NOT be.
    """
    cases_path = os.path.join(ROOT, "tests/fuzzfilter/CASES")
    if not os.path.exists(cases_path):
        print("fuzz-filters: MISSING tests/fuzzfilter/CASES", file=sys.stderr)
        return 2
    tmp = os.path.join(ROOT, "_build/out/fuzz")
    os.makedirs(tmp, exist_ok=True)
    rows, bad = 0, 0
    for line in read(cases_path).split("\n"):
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        name, want = [x.strip() for x in line.split("|")]
        fx = os.path.join(ROOT, "tests/fuzzfilter", name + ".exl")
        if not os.path.exists(fx):
            print(f"fuzz-filters: case '{name}' has no fixture {fx}")
            return 1
        rows += 1
        src = read(fx)
        o = write_tmp(tmp, "sel_o.exl", src)
        pp = write_tmp(tmp, "sel_p.exl", src)
        got = registered_divergence(observe(src, o, pp, args)) or "none"
        if got != want:
            bad += 1
            direction = ("FALSE POSITIVE — filtered something that must stay live"
                         if want == "none" else
                         "FALSE NEGATIVE — did not recognise a registered divergence"
                         if got == "none" else "WRONG recogniser")
            print(f"fuzz-filters: {name}: wanted {want}, got {got}  ({direction})")
    for fx in sorted(os.listdir(os.path.join(ROOT, "tests/fuzzfilter"))):
        if fx.endswith(".exl") and f"\n{fx[:-4]}|" not in "\n" + read(cases_path):
            print(f"fuzz-filters: tests/fuzzfilter/{fx} has NO row in CASES")
            return 1
    if bad:
        return 1
    print(f"fuzz-filters: clean ({rows} recogniser cases, both directions: "
          f"every registered shape recognised, every non-shape left live)")
    return 0


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--seed", type=int, required=True)
    ap.add_argument("-n", type=int, default=200, help="inputs to generate")
    ap.add_argument("--wraps", type=int, default=2)
    ap.add_argument("--graft-rate", type=float, default=0.25,
                    help="fixed graft share, used only with --no-steer")
    ap.add_argument("--no-steer", action="store_true",
                    help="disable Z2 steering and use the fixed --graft-rate mix "
                         "(reproduces the earlier stream)")
    ap.add_argument("--budget", type=float, default=10.0, help="seconds per compile (F4)")
    ap.add_argument("--rss", type=int, default=2048, help="MB per compile (F4)")
    ap.add_argument("--cc", action="store_true", help="enable the F3 class")
    ap.add_argument("--out", default=None, help="directory for findings")
    ap.add_argument("--shrink", action="store_true")
    ap.add_argument("--quiet", action="store_true")
    ap.add_argument("--selftest", action="store_true",
                    help="run the recogniser floors instead of fuzzing")
    args = ap.parse_args()

    if args.selftest:
        for b in (ORACLE, PORT):
            if not os.path.exists(b):
                print(f"fuzz: MISSING {b}", file=sys.stderr)
                return 2
        return selftest(args)

    for b in (ORACLE, PORT):
        if not os.path.exists(b):
            print(f"fuzz: MISSING {b} — build both sides first", file=sys.stderr)
            return 2

    seeds = []
    for sub in ("examples", "tests"):
        for dirpath, _dirs, files in os.walk(os.path.join(ROOT, sub)):
            for f in files:
                if f.endswith(".exl"):
                    seeds.append(os.path.join(dirpath, f))
    seeds.sort()
    if not seeds:
        print("fuzz: no corpus seeds found", file=sys.stderr)
        return 2

    pool = harvest(seeds)
    constructs = harvest_constructs(seeds)
    rng = random.Random(args.seed)
    tmpdir = args.out or os.path.join(ROOT, "_build/out/fuzz")
    os.makedirs(tmpdir, exist_ok=True)

    steer = not args.no_steer
    mixer = Mixer(["wrap", "graft", "implant"]) if steer else None
    weights, demoted = (seed_weights(seeds, args.budget) if steer else (None, 0))

    stages = {"gen-fail": 0, "parse": 0, "typecheck": 0,
              "codegen": 0, "ok": 0, "budget": 0}
    filtered = {}
    findings = []
    seen_sigs = set()
    t0 = time.time()

    for i in range(args.n):
        got = generate(seeds, rng, args.wraps, pool, args.graft_rate,
                       constructs, mixer, weights)
        if got is None:
            stages["gen-fail"] += 1
            continue
        src, base, notes, ops = got

        o = write_tmp(tmpdir, "cand_o.exl", src)
        p = write_tmp(tmpdir, "cand_p.exl", src)
        ev = observe(src, o, p, args)
        # Per-CLASS, never per-input: a registered divergence blocks F1 and
        # leaves F2/F3/F4 live. Counted, never silent (I-F4).
        skip = registered_divergence(ev)
        if skip:
            filtered[skip] = filtered.get(skip, 0) + 1
        kind, sig = classify(ev, args)

        # death-per-stage (Z2), asked of the compiler's own phases
        stage = death_stage(ev, p, args.budget)
        stages[stage] += 1
        novel = bool(sig) and sig not in seen_sigs
        if sig:
            seen_sigs.add(sig)
        if mixer is not None:
            mixer.credit(ops, stage, novel)

        if kind:
            body = shrink(src, sig, tmpdir, args) if args.shrink else src
            bucket, why = triage(kind, sig, ev)
            findings.append((kind, bucket, sig, base, notes, body, why))
            if not args.quiet:
                print(f"fuzz: {kind} [{bucket}] {sig}  (from {base}, {'+'.join(notes)})")
                print(f"fuzz:      mechanism: {why}")

    dt = time.time() - t0
    total = sum(stages.values())
    reached = total - stages["gen-fail"]
    print(f"fuzz: pools graft={len(pool)} statements, implant={len(constructs)} "
          f"constructs from {len(set(c[1] for c in constructs))} files")
    if steer:
        print(f"fuzz: steering ON (Z2); bases demoted (port cannot parse them "
              f"unmutated) {demoted}/{len(seeds)}")
    else:
        print(f"fuzz: steering OFF; fixed graft-rate={args.graft_rate}")
    print(f"fuzz: seed={args.seed} inputs={args.n} compiled={total} "
          f"time={dt:.1f}s budget={args.budget}s/{args.rss}MB")
    print("fuzz: death-per-stage " + " ".join(f"{k}={v}" for k, v in stages.items()))
    if reached:
        print(f"fuzz: survival-to-codegen {stages['ok']}/{reached} "
              f"({100.0 * stages['ok'] / reached:.1f}% of compiled inputs)")
    if mixer is not None:
        print("fuzz: operator mix (weight earned from the stage its inputs reached)")
        print(mixer.report())
    if filtered:
        print("fuzz: filtered (registered divergences) " +
              " ".join(f"{k}={v}" for k, v in sorted(filtered.items())))
    else:
        print("fuzz: filtered (registered divergences) none")
    # Distinct SIGNATURES, not raw findings: a stream that reports one divergence
    # forty times has found one thing, and counting the reports would rank it
    # above a stream that found four. The shrinker already keys on the signature
    # (Z5); this is the same key, used as the coverage measure.
    sigs = sorted(set(f[2] for f in findings))
    print(f"fuzz: findings={len(findings)} distinct-signatures={len(sigs)}")

    buckets = {}
    for f in findings:
        buckets[f[1]] = buckets.get(f[1], 0) + 1
    if findings:
        print("fuzz: buckets " + " ".join(f"{k}={v}" for k, v in sorted(buckets.items())))
    for idx, (kind, bucket, sig, base, notes, body, why) in enumerate(findings):
        path = os.path.join(tmpdir, f"finding_{args.seed}_{idx}_{kind}.exl")
        with open(path, "w", encoding="utf-8") as fh:
            fh.write(f"// fuzz finding: {kind} [{bucket}] {sig}\n"
                     f"// bucket by mechanism: {why}\n"
                     f"// seed {args.seed}, from {base}, wraps {'+'.join(notes)}\n"
                     f"// The expected side is CAPTURED from whichever\n"
                     f"// implementation triage judges correct — never authored here.\n"
                     f"{body}")
        print(f"fuzz: wrote {os.path.relpath(path, ROOT)}")

    return 1 if findings else 0


if __name__ == "__main__":
    sys.exit(main())
