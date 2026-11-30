#!/usr/bin/env python3
"""The differential fuzzer's STATED limits, as ACCEPT contracts.

A limit is a boundary the tool STATES, not one it enforces, and the way this
project keeps the two apart is to make each limit a fixture that must keep
behaving as claimed. A limit nobody measures drifts into folklore; one measured
here goes red the day a future round closes it, forcing that to be a decision
rather than a side effect.

One limit is deliberately NOT pinned, and saying so beats padding the table:
a new IR node dropped by a catch-all walker cannot be fixtured, because the
fixture would have to contain a node the grammar does not yet have. That is the
limit describing itself.
"""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fuzz


class A:
    budget = 10.0
    rss = 2048
    cc = True


def observe(path):
    tmp = os.path.join(fuzz.ROOT, "_build/out/fuzz")
    os.makedirs(tmp, exist_ok=True)
    src = fuzz.read(path)
    o = fuzz.write_tmp(tmp, "lim_o.exl", src)
    p = fuzz.write_tmp(tmp, "lim_p.exl", src)
    return fuzz.observe(src, o, p, A())


def main():
    fails = []
    base = os.path.join(fuzz.ROOT, "tests/fuzzlimits")
    if not fuzz.PARTNER or not os.path.exists(fuzz.PARTNER):
        print("fuzz-limits: MISSING partner %s - name it in FUZZ_ORACLE" % (fuzz.PARTNER or "(none)"), file=sys.stderr)
        return 2
    need = ["agreement_is_silence.exl"]
    for n in need:
        if not os.path.exists(os.path.join(base, n)):
            print(f"fuzz-limits: MISSING tests/fuzzlimits/{n}", file=sys.stderr)
            return 2

    # L2 - RETIRED at the tag. It pinned that a capability input was recognised
    # as register #9 - the reference refused the kernel-era words the port
    # implements, so F1 was blocked there and F2/F3/F4 stayed live. The partner
    # is now a release of the port, which knows those words: nothing blocks F1,
    # every class is live on every input, and a limit over a filter that left
    # with the reference would go on certifying a property no pair has.

    # L3 - RETIRED 2026-09-17 with register #10.  It pinned that the port announces
    # its own border in its own words; the port now prints the reference's list of
    # item kinds instead, so there is no border left to recognise.  A limit whose
    # subject is gone cannot be kept green - it would go on certifying a property
    # of a compiler that no longer has it.  The input itself did not disappear: it
    # is a parity fixture in the rejection corpus, where both sides are compared.

    # L4 / L6 - agreement is silence, whatever the agreement is worth.
    ev = observe(os.path.join(base, "agreement_is_silence.exl"))
    kind, _sig = fuzz.classify(ev, A())
    if kind is not None:
        fails.append(f"a program both sides agree on produced a {kind} finding - the comparator is judging, not comparing")

    # L5 - absence proves nothing, so a zero-finding run may never be quotable
    # without the budget that produced it.
    import subprocess
    out = subprocess.run([sys.executable, os.path.join(fuzz.ROOT, "tools/fuzz/fuzz.py"),
                          "--seed", "3", "-n", "5", "--quiet"],
                         capture_output=True, text=True, cwd=fuzz.ROOT).stdout
    line = next((l for l in out.splitlines() if l.startswith("fuzz: seed=")), "")
    if not ("inputs=" in line and "budget=" in line):
        fails.append("a run reports findings without stating seed / inputs / budget - 'findings=0' would be quotable on its own")

    for f in fails:
        print(f"fuzz-limits: {f}", file=sys.stderr)
    if fails:
        return 1
    print("fuzz-limits: clean (2 limits pinned as contracts: agreement producing silence, "
          "and no zero-finding run quotable without its budget; the new-IR-node limit is NOT "
          "pinnable and says so, the announced-boundary limit was RETIRED with register #10, "
          "and the capability limit with the reference, rather than left green over a "
          "filter no pair has)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
