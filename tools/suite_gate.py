#!/usr/bin/env python3
"""suite_gate.py EXILC [--survey | --pin NAME..] - the cases of the OCaml
reference's own test suite, moved into tests/suite, through a compiler: its answer on each fixture
(tools/suite_answer.sh) against the reference's capture in
tests/golden/suite[-multi], the `werror` line left out - the port's C equal to
the reference's builds as it does.

Two lists in tests/suite name the cases whose answer is not the reference's:
  PINNED  `NAME  why` - a decided divergence: the port's answer is pinned in
          tests/golden/suite-port/NAME.port and must stay so, and must differ
          from the reference's (a pinned case that agrees is taken off);
  OWED    `NAME  #N  why` - a refusal the port owes before the tag: its answer
          must differ from the reference's while listed; a case that agrees
          is taken off by the round that closes #N.
Every other case answers as the reference. Before any compiler runs, each
capture - listed or not - is held to what its fixture says of itself: a
refuse_ capture a refusal (a status, `c none`, one error line), a c_ capture a
compile (exit 0, an md5, a `werror` line), an expect_ / emit_ capture's facts
the fixture's claims, a lint_ capture as many warnings as the fixture has
`// expect:` lines, each holding its text, in order (the suite's check_lint);
and every fixture carries its `// suite:` trailer. --survey prints each
fixture that answers otherwise and exits 0; --pin writes NAME's .port from
the compiler."""
import glob, os, re, shutil, subprocess, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import suite_expect  # noqa: E402

PRELUDE = '''ref() { $REF "$@"; }
m5() { md5sum < "$1" | cut -c1-32; }
cee() { if [ -s "$1" ]; then echo "c `m5 $1`"; else echo "c none"; fi; }
'''

def fixtures():
    top = sorted(glob.glob('tests/suite/*.exl'))
    multi = sorted(f for f in glob.glob('tests/suite/multi/*/*.exl')
                   if os.path.basename(os.path.dirname(f)) == os.path.splitext(os.path.basename(f))[0])
    return [(f, 'tests/golden/suite') for f in top] + [(f, 'tests/golden/suite-multi') for f in multi]

def answer(exilc, fx):
    t = tempfile.mkdtemp(prefix='suitegate-')
    try:
        b = os.path.splitext(os.path.basename(fx))[0]
        env = dict(os.environ, REF=exilc, F=fx, B=b, D=os.path.dirname(fx), T=t)
        r = subprocess.run(['sh', '-c', 'ulimit -v 4000000; ' + PRELUDE + '. tools/suite_answer.sh\n'],
                           stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, env=env, timeout=300)
        return r.stdout.decode('latin-1')
    except subprocess.TimeoutExpired:
        return 'the compiler does not finish in 300 s\n'
    finally:
        shutil.rmtree(t, ignore_errors=True)

# The one fixture naming no text: the suite compares two runs of the dump,
# and the capture's md5 holds one of them.
NAMES_NO_TEXT = {'emit_emit_typed_ir_is_deterministic_across_runs'}

def claims_wrong(f, cap):
    """What a fixture says of itself that its capture does not hold, with no
    compiler: the reasons, or nothing."""
    n = os.path.splitext(os.path.basename(f))[0]
    lines = cap.rstrip('\n').split('\n')
    need = suite_expect.needles(f)
    claims = ['%s %s' % ('has' if k == 'expect' else 'lacks', t) for k, t in need]
    facts = [l for l in lines if l.startswith('has ') or l.startswith('lacks ')]
    bad = []
    if '\n// suite: ' not in open(f, encoding='latin-1').read():
        bad.append('it carries no `// suite:` trailer')
    form = n.split('_')[0]
    if form == 'refuse':
        if lines[0] == 'exit 0' or len(lines) != 3 or lines[1] != 'c none' or ': error: ' not in lines[2]:
            bad.append('a refuse_ capture is not a refusal with one error line')
        if need:
            bad.append('a refuse_ fixture names text')
    elif form == 'c':
        if lines[0] != 'exit 0' or len(lines) != 3 or not re.fullmatch(r'c [0-9a-f]{32}', lines[1]) or lines[2] not in ('werror 0', 'werror 1'):
            bad.append('a c_ capture is not a compile with its md5')
        if need:
            bad.append('a c_ fixture names text')
    elif form in ('expect', 'emit'):
        if lines[0] != 'exit 0':
            bad.append('the reference does not compile it')
        if facts != claims:
            bad.append('its claims %s, the capture %s' % (claims, facts))
        if not need and n not in NAMES_NO_TEXT:
            bad.append('it names no text')
        if need and n in NAMES_NO_TEXT:
            bad.append('it is named as naming no text, and names some')
    elif form == 'lint':
        warns = [l for l in lines if ': warning: ' in l]
        if len(need) != len(warns) or any(k != 'expect' for k, _ in need) \
           or not all(suite_expect.decode(t) in w for (_, t), w in zip(need, warns)):
            bad.append('%d warnings, the fixture names %d of them' % (len(warns), len(need)))
    else:
        bad.append('its name holds no form')
    return bad

def bare(text):
    return '\n'.join(l for l in text.rstrip('\n').split('\n') if not l.startswith('werror ')) + '\n'

def listed(path, owed):
    out = {}
    if not os.path.exists(path):
        return None
    for l in open(path, encoding='utf-8'):
        l = l.rstrip('\n')
        if not l.strip() or l.startswith('#'):
            continue
        parts = l.split()
        if owed and (len(parts) < 3 or not re.fullmatch(r'#\d+', parts[1])):
            raise SystemExit('selfhost-suite: OWED line names no entry: %r' % l)
        if not owed and len(parts) < 2:
            raise SystemExit('selfhost-suite: PINNED line gives no reason: %r' % l)
        out[parts[0]] = parts[1] if owed else ' '.join(parts[1:])
    return out

def main(argv):
    exilc = argv[1]
    mode = argv[2] if len(argv) > 2 else ''
    fx = fixtures()
    names = {os.path.splitext(os.path.basename(f))[0]: (f, d) for f, d in fx}
    if mode == '--pin':
        os.makedirs('tests/golden/suite-port', exist_ok=True)
        for n in argv[3:]:
            f, _ = names[n]
            open('tests/golden/suite-port/%s.port' % n, 'w', encoding='latin-1').write(bare(answer(exilc, f)))
            print('pinned', n)
        return 0
    pinned = listed('tests/suite/PINNED', False)
    owed = listed('tests/suite/OWED', True)
    if mode != '--survey':
        if pinned is None or owed is None:
            print('selfhost-suite: MISSING tests/suite/PINNED or tests/suite/OWED')
            return 1
        for n in list(pinned) + list(owed):
            if n not in names:
                print('selfhost-suite: %s is listed and is no fixture' % n)
                return 1
        both = set(pinned) & set(owed)
        if both:
            print('selfhost-suite: listed twice: %s' % ' '.join(sorted(both)))
            return 1
    pinned, owed = pinned or {}, owed or {}
    if len(fx) < 1:
        print('selfhost-suite: no fixture - the walk is broken')
        return 1
    bad, n_agree, n_pin, n_owed = [], 0, 0, 0
    for f, d in fx:
        n = os.path.splitext(os.path.basename(f))[0]
        cap = os.path.join(d, n + '.reference')
        if not os.path.isfile(cap) or os.path.getsize(cap) == 0:
            bad.append('%s: MISSING/EMPTY %s - the reference\'s answer would go unheld' % (n, cap))
            continue
        captext = open(cap, encoding='latin-1').read()
        wrong = claims_wrong(f, captext)
        if wrong and mode != '--survey':
            bad.append('%s: the capture is not what the fixture says: %s' % (n, '; '.join(wrong)))
            continue
        want = bare(captext)
        got = bare(answer(exilc, f))
        if mode == '--survey':
            if got != want:
                print('DIFFERS %s\n  reference: %s\n  compiler:  %s' % (n, want.strip().replace('\n', ' | ')[:300], got.strip().replace('\n', ' | ')[:300]))
            continue
        if n in pinned:
            pin = 'tests/golden/suite-port/%s.port' % n
            if not os.path.isfile(pin):
                bad.append('%s: pinned, and MISSING %s' % (n, pin))
            elif got == want:
                bad.append('%s: pinned, and answers as the reference now - take it off PINNED' % n)
            elif got != open(pin, encoding='latin-1').read():
                bad.append('%s: pinned, and its answer moved:\n    pinned: %s\n    now:    %s' % (n, open(pin, encoding='latin-1').read().strip().replace('\n', ' | ')[:240], got.strip().replace('\n', ' | ')[:240]))
            else:
                n_pin += 1
        elif n in owed:
            if got == want:
                bad.append('%s: owed under %s, and answers as the reference now - take it off OWED' % (n, owed[n]))
            else:
                n_owed += 1
        elif got != want:
            bad.append('%s: answers otherwise than the reference:\n    reference: %s\n    compiler:  %s' % (n, want.strip().replace('\n', ' | ')[:240], got.strip().replace('\n', ' | ')[:240]))
        else:
            n_agree += 1
    if mode == '--survey':
        return 0
    for b in bad:
        print('selfhost-suite: ' + b)
    if bad:
        return 1
    print('selfhost-suite: clean (%d fixtures, each capture what its fixture says of itself; through %s: %d answer as the reference, %d pinned at the port\'s own answer, %d owed - each still answering otherwise than the reference)'
          % (len(fx), exilc, n_agree, n_pin, n_owed))
    return 0

if __name__ == '__main__':
    sys.exit(main(sys.argv))
