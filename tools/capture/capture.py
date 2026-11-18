#!/usr/bin/env python3
"""capture.py - the reference's half of a gate, captured once beside each fixture.

    capture.py write  SET [NAME...]     run the reference, write each capture and its key
    capture.py verify SET... | all      run the reference, compare it with each capture
    capture.py check  SET... | all      no reference: every capture present and not
                                        empty, and its key naming the files it was
                                        made from as they are now
    capture.py selftest                 no reference: `check` names each defect
                                        planted in a set made for it, and passes
                                        the set as made

A capture is the reference's answer for one fixture, in the file the gate reads
(`.reference`, `.oracle`, a golden dump). Its key, one line per file in the set's
`capture.keys`, is the md5 of every file the answer was made from: the fixture,
every file its `use` items reach, and the C linked into a run the answer reports.
A fixture edited after its capture is stale, and `check` names it.

The reference is `--ref CMD` (default `_build/default/bin/main.exe`), run from the
repository's root.
"""
import fnmatch, glob, hashlib, os, re, shutil, subprocess, sys, tempfile

SYS_HOST = 'runtime/sys_host.c'

def tests(d, kind, **kw):
    return dict(dir='tests/' + d, kind=kind, ext=kw.pop('ext', '.reference'), **kw)

SETS = {
    'viewscope':         tests('viewscope', 'line'),
    'derive-generic':    tests('derivegen', 'line', ext='.oracle'),
    'runename':          tests('runename', 'refuses'),
    'runeelem':          tests('runeelem', 'refuses'),
    'runeinfer':         tests('runeinfer', 'refuses'),
    'runepub':           tests('runepub', 'refuses'),
    'declaredtype':      tests('declaredtype', 'verdict'),
    'typename':          tests('typename', 'verdict', stub='{b}_stub.c'),
    'ckeyword':          tests('ckeyword', 'verdict'),
    'letelse':           tests('letelse', 'verdict'),
    'mainmethod':        tests('mainmethod', 'verdict'),
    'valuecycle':        tests('valuecycle', 'verdict', secs=10),
    'polyrec':           tests('polyrec', 'verdict', secs=10),
    'lambdascope':       tests('lambdascope', 'verdict', secs=10),
    'letview':           tests('letview', 'ledger', stub='ledger_stub.c'),
    'escape-divergence': tests('escape-divergence', 'escdiv'),
    'firstfield':        tests('firstfield', 'pc'),
    'onederef':          tests('onederef', 'pc'),
    'voidvalue':         tests('voidvalue', 'pc'),
    'consteval':         tests('consteval', 'pc'),
    'constsite':         tests('constsite', 'pc'),
    'fieldwrite':        tests('fieldwrite', 'pc', stub='{b}_stub.c', incl=['tests/fieldwrite']),
    'pathwalk':          tests('pathwalk', 'pcv', cc='fixed'),
    'monolimit':         tests('monolimit', 'pcv', cc='fixed', secs=60),
    'declscope':         tests('declscope', 'pcv', cc='line'),
    'heldinst':          tests('heldinst', 'pcv', cc='line', secs=10),
    'derefdot':          tests('derefdot', 'pcv', cc='line', secs=10),
    'owner-divergence':  tests('ownerdiv', 'ownerdiv', balance='tests/ownerdiv/alloc_balance_stub.c'),
    'loopexit':          tests('loopexit', 'loopexit'),
    'port-errors':       dict(dir='src/lex_errors', kind='firstline', ext='.reference', flags=['--emit-tokens']),
    'port-parse-errors': dict(dir='src/parse_errors', kind='firstline', ext='.reference', flags=['--emit-ast']),
    'port-tc-errors':    dict(dir='src/tc_errors', kind='firstline', ext='.reference', flags=['--target', 'c']),
    'port-drop-errors':  dict(dir='src/drop_errors', kind='firstline', ext='.reference',
                              flags=['--emit-typed-ir', '--after-drop', '--user-only']),
    'port-drop-accepts': dict(dir='src/drop_accepts', kind='accepts', ext='.reference',
                              flags=['--emit-typed-ir', '--after-drop', '--user-only']),
    'port-move':         tests('move', 'exitline'),
    'refdefect':         tests('refdefect', 'exitline'),
    'armreturn':         tests('armreturn', 'exitline'),
    'armtail':           tests('armtail', 'exitline'),
    'loopfresh':         tests('loopfresh', 'exitline'),
    'golden-ir':         dict(dir='tests/golden/ir', kind='dump', ext='.ir',
                              flags=['--emit-typed-ir', '--user-only']),
    'golden-ir-drop':    dict(dir='tests/golden/ir-drop', kind='dump', ext='.ir',
                              flags=['--emit-typed-ir', '--after-drop', '--user-only']),
}

# The sets whose answer a script gathers from the reference's outputs: the facts
# its gate asks, one per line. The script runs with REF (the reference), F (the
# fixture), B (its name), D (its directory) and T (a scratch directory); `ref`
# is the reference, stopping the script if a signal killed it and saying so in
# T, past any redirection of the call; `m5` is an md5 and `cee` the md5 line of
# a C file (`c none` where there is none).
SCRIPT_PRELUDE = '''
ref() { $REF "$@"; rc=$?; if [ $rc -ge 128 ]; then echo "the reference was killed by signal $((rc-128))" > $T/killed; exit 3; fi; return $rc; }
m5() { md5sum < "$1" | cut -c1-32; }
cee() { if [ -s "$1" ]; then echo "c `m5 $1`"; else echo "c none"; fi; }
'''
# The status and C of `--target c`, then the program the reference builds for the
# host (with the fixture's stub, if it has one) and its run.
HOSTRUN = '''
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
stub=; [ -f $D/${B}_stub.c ] && stub="--link $D/${B}_stub.c"
ref --target host --c-out $T/h.c $stub -o $T/h $F >/dev/null 2>&1
if [ -x $T/h ]; then echo runs; timeout 60 $T/h 2>&1; [ $? != 124 ] || echo "the run hangs past 60 s"; else echo "host build fails"; fi
'''
# The status and C of `--target c`, then everything it said on stderr.
CERR = '''
ref --target c --c-out $T/o.c $F >/dev/null 2>$T/e; echo "exit $?"; cee $T/o.c; cat $T/e
'''
LINT = '''
ref --target c --c-out $T/o.c $F > $T/raw 2>&1; echo "exit $?"; cee $T/o.c; grep -v '^wrote ' $T/raw || true
'''
def script(src, run, **kw):
    kw.setdefault('dir', src)
    return dict(kind='script', script=run, src=src, **kw)
SETS.update({
    'xprod':              script('tests/xprod', HOSTRUN, ext='.reference', links=['{D}/{b}_stub.c', SYS_HOST]),
    'mono-modules':       script('tests/mono', HOSTRUN, ext='.reference', links=[SYS_HOST]),
    'port-lint':          script('tests/lint', LINT, ext='.lint', exclude='tier_*'),
    'port-lint-examples': script('examples', LINT, dir='tests/golden/lint', ext='.reference', exclude='error_*'),
    'freestanding':       script('examples', '''
ref --target c --freestanding --c-out $T/o.c $F 2>$T/e >/dev/null; echo "exit $?"; cee $T/o.c; head -1 $T/e
''', dir='tests/golden/freestanding', ext='.reference'),
    'fnptr-tags':         script('tests/fnptrtags', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
if cc -ansi -w -c -o /dev/null $T/o.c 2>/dev/null; then echo "builds 1"; else echo "builds 0"; fi
if cc -ansi -w -I $D -c -o /dev/null $T/o.c 2>/dev/null; then echo "builds-with-its-headers 1"; else echo "builds-with-its-headers 0"; fi
if cc -ansi -pedantic -Wall -Werror -I $D -c -o /dev/null $T/o.c 2>/dev/null; then echo "werror 1"; else echo "werror 0"; fi
''', ext='.reference', incl=['tests/fnptrtags'], headers=True),
    'blockdefer':         script('tests/blockdefer', CERR, ext='.reference'),
    'armexit':            script('tests/armexit', CERR, ext='.reference'),
    'noentry-externs':    script('tests/noentry', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
[ -s $T/o.c ] || exit 0
if cc -O2 -ansi -pedantic -Wall -Werror -I src -c -o /dev/null $T/o.c 2>/dev/null; then echo "werror 1"; else echo "werror 0"; fi
echo "externs `grep -c '^extern .*sys_' $T/o.c`"
grep -v '^extern .*sys_' $T/o.c > $T/s; echo "without-externs `m5 $T/s`"
sed '/^extern .*sys_/{ /sys_close/!d; }' $T/o.c > $T/u; echo "with-sys-close-only `m5 $T/u`"
''', ext='.reference'),
    'armsplit':           script('tests/armsplit', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
if ref --target host --c-out $T/h.c --link runtime/sys_host.c -o $T/h $F >/dev/null 2>&1 && [ -x $T/h ]; then
  echo "host-c `m5 $T/h.c`"; EXILE_ALLOC_WITNESS=1 timeout 60 $T/h > $T/w 2>&1
  bal=`grep '^alloc-balance ' $T/w | tail -1`; echo "${bal:-no alloc-balance}"
else echo "host build fails"; fi
''', ext='.reference', links=[SYS_HOST]),
    'tier':               script('tests/lint', '''
ref --target c --profile standard --c-out $T/o.c $F 2>$T/e >/dev/null; echo "exit $?"
echo "instances `grep -c Vec__with_capacity $T/o.c 2>/dev/null`"
grep 'is tier=' $T/e | sort
''', ext='.tier', match='tier_*', keys='capture.tier.keys'),
    'tier-examples':      script('examples', '''
ref --target c --profile standard --c-out $T/o.c $F >/dev/null 2>$T/e; echo "exit $?"
grep "generic fn '" $T/e | sed "s/.*generic fn '\\([^']*\\)'.*/warned \\1/" | sort -u
for fn in `grep "^$B:" tests/lint/tier_exceptions.txt | cut -d: -f2`; do echo "instance $fn `grep -c "${fn}_" $T/o.c`"; done
''', dir='tests/golden/tier', ext='.reference', exclude='error_*', links=['tests/lint/tier_exceptions.txt']),
    # Where the reference's host build fails, `dropped` names the functions its
    # errors declare implicitly and `defined` those of them its C defines: a
    # dropped callee is one dropped and not defined; with none dropped, the
    # build's first two lines say why it failed. Then the C itself, which the
    # gate diffs one way against the port's.
    'refemit':            script('tests/refemit', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
ref --target host --c-out $T/h.c --link runtime/sys_host.c -o $T/h $F >$T/lk 2>&1
if [ -x $T/h ]; then echo "host builds"; else
  echo "host build fails"; if [ -s $T/h.c ]; then echo "host-c `m5 $T/h.c`"; else echo "host-c none"; fi
  dropped=`sed -nE 's/.*implicit declaration of function [^A-Za-z0-9_]*([A-Za-z0-9_]+).*/\\1/p' $T/lk | sort -u | xargs`
  defined=""; for fn in $dropped; do if grep -qE "[ *]$fn\\(.*\\) \\{$" $T/h.c 2>/dev/null; then defined="$defined $fn"; fi; done
  echo "dropped${dropped:+ $dropped}"; echo "defined$defined"
  [ -n "$dropped" ] || head -2 $T/lk | sed "s|$T/||g; s/^/says /"
fi
echo "the C:"; [ ! -f $T/o.c ] || cat $T/o.c
''', ext='.reference', links=[SYS_HOST]),
})

class Refused(Exception):
    pass

def md5(path):
    with open(path, 'rb') as f:
        return hashlib.md5(f.read()).hexdigest()

def fixtures(s):
    if s['kind'] == 'dump':
        return sorted(f for f in glob.glob('examples/*.exl') if not os.path.basename(f).startswith('error_'))
    fx = sorted(glob.glob(os.path.join(s.get('src', s['dir']), '*.exl')))
    if s.get('match'):
        fx = [f for f in fx if fnmatch.fnmatch(os.path.basename(f), s['match'])]
    if s.get('exclude'):
        fx = [f for f in fx if not fnmatch.fnmatch(os.path.basename(f), s['exclude'])]
    return fx

def capture_path(s, fx):
    b = os.path.basename(fx)[:-4]
    return os.path.join(s['dir'], b + s['ext'])

# Every file a `use` item can name, from the fixture's directory: `a::b` is
# `a/b.exl` or `a/b/mod.exl`, and each prefix of the path is tried too, so the
# set may be wider than what the loader reads - never narrower.
USE = re.compile(r'\buse\s+([A-Za-z_]\w*(?:\s*::\s*[A-Za-z_]\w*)*)(\s*::\s*\{([^}]*)\})?')

def uses(path, seen):
    if path in seen:
        return
    seen.add(path)
    src = open(path, encoding='utf-8', errors='replace').read()
    d = os.path.dirname(path)
    for m in USE.finditer(src):
        heads = [p.strip() for p in m.group(1).split('::')]
        tails = [[t.strip()] for t in (m.group(3) or '').split(',') if t.strip()] or [[]]
        for t in tails:
            segs = heads + [x for x in t if x != '*']
            for k in range(1, len(segs) + 1):
                for cand in (os.path.join(d, *segs[:k]) + '.exl', os.path.join(d, *segs[:k], 'mod.exl')):
                    if os.path.isfile(cand):
                        uses(os.path.normpath(cand), seen)

def inputs(fx):
    seen = set()
    uses(os.path.normpath(fx), seen)
    rest = sorted(p for p in seen if p != os.path.normpath(fx))
    return [os.path.normpath(fx)] + rest

def run(cmd, timeout=None, env=None, merged=False):
    try:
        return subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT if merged else subprocess.PIPE,
                              text=True, errors='replace', timeout=timeout, env=env)
    except subprocess.TimeoutExpired:
        return None

# `grep -m1 'error:'` as a line of the capture: nothing when there is none.
def err_line(text):
    line = first_error(text)
    return line + '\n' if line else ''

def first_error(text):
    for line in text.splitlines():
        if 'error:' in line:
            return line
    return ''

def build(tmp, c, links, flags, env=None, incl=(), name='o'):
    exe = os.path.join(tmp, name)
    r = run(['cc'] + flags + ['-I', 'src'] + [x for i in incl for x in ('-I', i)] + ['-o', exe, c] + links, env=env)
    return exe if r is not None and r.returncode == 0 else None, (r.stderr if r is not None else '')

def stub_of(s, b):
    p = os.path.join(s['dir'], s['stub'].format(b=b)) if s.get('stub') else None
    return [p] if p and os.path.isfile(p) else []

# A shell's `$?` for a program: its exit code, or 128 and the signal that ended it.
def shell_rc(r):
    return r.returncode if r.returncode >= 0 else 128 - r.returncode

# A verdict whose class says something past it: `refuses` its line, `runs` its
# output, `cc-fails` cc's line, `hangs` its limit. The md5 of the reference's C
# is not that something. letview's one line, `refuses or does not build`, and
# escape-divergence's `accepts` are whole answers.
CLASSES = ('refuses', 'runs', 'cc-fails', 'hangs')

def says_nothing(s, text):
    lines = text.splitlines()
    if s['kind'] in ('line', 'firstline'):
        return not text.strip()
    if s['kind'] == 'exitline':
        return len(lines) < 2 or not lines[1].strip()
    if not lines or lines[0] not in CLASSES:
        return False
    rest = lines[1:]
    if rest and re.fullmatch(r'c [0-9a-f]{32}', rest[0]):
        rest = rest[1:]
    return not any(l.strip() for l in rest)

# The reference's program run as `prog 2>&1`: its output, both streams in order.
def ran(exe):
    r = run([exe], timeout=60, merged=True)
    if r is None:
        raise Refused('the reference\'s program does not finish in 60 s')
    return r

# The answer for one fixture: the capture's text.
def answer(ref, s, fx, tmp):
    kind, d = s['kind'], s['dir']
    b = os.path.basename(fx)[:-4]
    c = os.path.join(tmp, 'o.c')
    if kind == 'script':
        env = dict(os.environ, REF=' '.join(ref), F=fx, B=b, D=os.path.dirname(fx), T=tmp)
        try:
            r = subprocess.run(['sh', '-c', SCRIPT_PRELUDE + s['script']], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                               text=True, errors='replace', env=env, timeout=600)
        except subprocess.TimeoutExpired:
            raise Refused('the script does not finish in 600 s')
        if os.path.isfile(os.path.join(tmp, 'killed')):
            raise Refused(open(os.path.join(tmp, 'killed')).read().strip())
        if r.returncode != 0:
            raise Refused('the script failed: ' + ((r.stderr.strip().splitlines() or ['exit %d' % r.returncode])[-1]))
        return r.stdout
    if kind == 'dump':
        out = os.path.join(tmp, 'o.dump')
        r = run(ref + s['flags'] + ['-o', out, fx])
        if r is None or r.returncode < 0 or not os.path.isfile(out):
            raise Refused('the reference wrote no dump')
        return open(out, encoding='utf-8', errors='replace').read()
    if kind in ('firstline', 'accepts'):
        # The mode's first line of stderr, as `ref MODE f 2>&1 >/dev/null | head -1`
        # reads it; a C target writes its C into the scratch directory.
        r = run(ref + s['flags'] + (['--c-out', c] if '--target' in s['flags'] else []) + [fx])
        if r is None or r.returncode < 0:
            raise Refused('the reference was killed by a signal' if r is not None else 'the reference does not finish')
        first = (r.stderr.splitlines() or [''])[0]
        if kind == 'accepts':
            return 'accepts\n' if r.returncode == 0 else 'refuses\n' + (first + '\n' if first else '')
        return first + '\n' if first else ''
    r = run(ref + ['--target', 'c', '--c-out', c, fx], timeout=s.get('secs'))
    if r is None:
        return 'hangs\nno verdict in %d s\n' % s['secs']
    if r.returncode < 0:
        raise Refused('the reference was killed by signal %d' % -r.returncode)
    wrote = os.path.isfile(c) and os.path.getsize(c) > 0
    line = first_error(r.stderr)
    if kind == 'exitline':
        # The status and the first line of stderr, what a gate reading
        # `ref --target c f 2>ERR; rc=$?` and `head -1 ERR` asks.
        first = (r.stderr.splitlines() or [''])[0]
        return 'exit %d\n' % r.returncode + (first + '\n' if first else '')
    if kind in ('line', 'refuses'):
        if wrote:
            raise Refused('the reference wrote C for it')
        return ('' if kind == 'line' else 'refuses\n') + err_line(r.stderr)
    if kind == 'verdict':
        if not wrote:
            return 'refuses\n' + err_line(r.stderr)
        links = [os.path.join(d, s['stub'].format(b=b))] if s.get('stub') and os.path.isfile(os.path.join(d, s['stub'].format(b=b))) else []
        env = dict(os.environ, LC_ALL='C')
        exe, err = build(tmp, c, links + [SYS_HOST], ['-ansi', '-pedantic', '-w'], env=env)
        if exe is None:
            return 'cc-fails\n' + re.sub(r'^.*error: ', '', err_line(err))
        return 'runs\n' + ran(exe).stdout
    if kind == 'ledger':
        links = [os.path.join(d, s['stub']), SYS_HOST]
        exe = build(tmp, c, links, ['-ansi', '-pedantic', '-w'], env=dict(os.environ, LC_ALL='C'))[0] if wrote else None
        if exe is None:
            return 'refuses or does not build\n'
        o = ran(exe)
        return 'accepts\n' + o.stdout + 'exit %d\n' % o.returncode
    if kind == 'escdiv':
        if b.startswith('accept_'):
            if wrote:
                raise Refused('the reference accepts it')
            return 'refuses\n' + err_line(r.stderr)
        if not wrote:
            raise Refused('the reference refuses it')
        # Whether the reference's program reads a dead frame: the reason a
        # refusal of the port's has where no reference line is to compare.
        exe, err = build(tmp, c, [SYS_HOST], ['-g', '-fsanitize=address'])
        if exe is None:
            return 'accepts\n'
        o = run([exe], timeout=60, env=dict(os.environ, ASAN_OPTIONS='detect_stack_use_after_return=1'), merged=True)
        text = o.stdout if o is not None else ''
        if 'AddressSanitizer failed to allocate' in text:
            raise Refused('AddressSanitizer cannot map its shadow memory under a virtual-memory limit')
        if 'AddressSanitizer: stack-use-after-return' not in text:
            return 'accepts\n'
        return 'accepts\nasan stack-use-after-return\n'
    if kind == 'pc':
        if not wrote:
            return 'refuses\n' + err_line(r.stderr)
        exe = build(tmp, c, stub_of(s, b) + [SYS_HOST], ['-ansi', '-pedantic', '-w'], incl=s.get('incl', ()))[0]
        if exe is None:
            raise Refused('the reference\'s C does not build')
        return 'runs\nc %s\n' % md5(c) + ran(exe).stdout
    if kind == 'pcv':
        if not wrote:
            return 'refuses\n' + err_line(r.stderr)
        cline = 'c %s\n' % md5(c)
        exe, err = build(tmp, c, stub_of(s, b) + [SYS_HOST], ['-ansi', '-pedantic', '-w'],
                         env=dict(os.environ, LC_ALL='C') if s['cc'] == 'line' else None)
        if exe is None:
            why = re.sub(r'^.*error: ', '', err_line(err)) if s['cc'] == 'line' else 'the reference\'s C does not build\n'
            return 'cc-fails\n' + cline + why
        return 'runs\n' + cline + ran(exe).stdout
    if kind == 'ownerdiv':
        if not wrote:
            return 'refuses\n' + err_line(r.stderr)
        # What the gate asks of the reference's program: its exit and the first
        # AddressSanitizer report, under AddressSanitizer with no leak check, and
        # the balance a counting allocator prints at its exit.
        exe = build(tmp, c, [SYS_HOST], ['-g', '-fsanitize=address', '-w'])[0]
        if exe is None:
            raise Refused('the reference\'s C does not build under AddressSanitizer')
        o = run([exe], timeout=60, env=dict(os.environ, ASAN_OPTIONS='detect_leaks=0'), merged=True)
        if o is None:
            raise Refused('the reference\'s program does not finish in 60 s')
        if 'AddressSanitizer failed to allocate' in o.stdout:
            raise Refused('AddressSanitizer cannot map its shadow memory under a virtual-memory limit')
        rep = next((l for l in o.stdout.splitlines() if 'Sanitizer' in l), None)
        m = re.search(r'AddressSanitizer: (.+?) on ', rep or '')
        kind_of = m.group(1) if m else ('other' if rep else 'none')
        ob = build(tmp, c, [s['balance']], ['-w'], name='ob')[0]
        if ob is None:
            raise Refused('the reference\'s C does not build over the counting allocator')
        bo = run([ob], timeout=60)
        bal = [l for l in (bo.stdout if bo else '').splitlines() if l.startswith('alloc-balance ')]
        return 'accepts\nc %s\nexit %d\nsanitizer %s\n%s\n' % (md5(c), shell_rc(o), kind_of, bal[-1] if bal else 'no alloc-balance')
    if kind == 'loopexit':
        if not wrote:
            return 'refuses\n' + err_line(r.stderr)
        # The program the reference builds for the host, run with its allocation
        # witness: the balance it ends at, where it builds.
        h = os.path.join(tmp, 'h')
        hb = run(ref + ['--target', 'host', '--c-out', os.path.join(tmp, 'h.c'), '--link', SYS_HOST, '-o', h, fx])
        if hb is None or hb.returncode != 0 or not os.path.isfile(h):
            return 'accepts\nc %s\nhost build fails\n' % md5(c)
        ho = run([h], timeout=60, env=dict(os.environ, EXILE_ALLOC_WITNESS='1'), merged=True)
        if ho is None:
            raise Refused('the reference\'s program does not finish in 60 s')
        lines = [l for l in ho.stdout.splitlines() if l.startswith('alloc-balance ')]
        return 'accepts\nc %s\n%s\n' % (md5(c), lines[-1] if lines else 'no alloc-balance')
    raise SystemExit('capture: unknown kind ' + kind)

# The headers a build of the fixture's C may read: what `@c_include` names in the
# fixture and the files its `use` items reach, and what `#include "..."` names in
# the stub and in those headers - from every directory cc may find it in (its
# file's, the set's `incl`, `src`), so the set is wider than what cc reads, never
# narrower.
C_INCLUDE = re.compile(r'@c_include\(\s*"([^"]+)"\s*\)')
HASH_INCLUDE = re.compile(r'^\s*#\s*include\s+"([^"]+)"', re.M)

def headers(s, fx, stub):
    found = []
    def reach(name, base):
        for d in [base] + list(s.get('incl', ())) + ['src']:
            p = os.path.normpath(os.path.join(d, name))
            if os.path.isfile(p) and p not in found:
                found.append(p)
                for m in HASH_INCLUDE.finditer(open(p, encoding='utf-8', errors='replace').read()):
                    reach(m.group(1), os.path.dirname(p))
    for f in inputs(fx):
        for m in C_INCLUDE.finditer(open(f, encoding='utf-8', errors='replace').read()):
            reach(m.group(1), os.path.dirname(f))
    for f in stub:
        for m in HASH_INCLUDE.finditer(open(f, encoding='utf-8', errors='replace').read()):
            reach(m.group(1), os.path.dirname(f))
    return sorted(found)

# The C a capture's answer was built from, read off the answer: where it reports
# a build or a run, the set's stub, the headers that build reads and the host
# runtime (and owner-divergence's counting allocator).
def run_links(s, fx, text):
    first = text.split('\n', 1)[0]
    b = os.path.basename(fx)[:-4]
    stub = stub_of(s, b)
    kind = s['kind']
    if kind == 'script':
        named = [p.format(b=b, D=os.path.dirname(fx)) for p in s.get('links', ())]
        named = [p for p in named if os.path.isfile(p)]
        return named + (headers(s, fx, []) if s.get('headers') else [])
    built = (kind in ('verdict', 'pcv') and first in ('runs', 'cc-fails')) or (kind == 'ledger' and first == 'accepts') \
        or (kind == 'pc' and first == 'runs') or (kind == 'escdiv' and b.startswith('refuse_')) \
        or (kind in ('loopexit', 'ownerdiv') and first == 'accepts')
    if not built:
        return []
    return stub + headers(s, fx, stub) + [SYS_HOST] + ([s['balance']] if kind == 'ownerdiv' else [])

# A set's keys, in its directory; a set sharing the directory names its own file.
def keys_path(s):
    return os.path.join(s['dir'], s.get('keys', 'capture.keys'))

def read_keys(s):
    keys = {}
    p = keys_path(s)
    if os.path.isfile(p):
        for ln in open(p):
            f = ln.split()
            if len(f) == 3 and not ln.startswith('#'):
                keys.setdefault(f[0], []).append((f[1], f[2]))
    return keys

def write_keys(s, keys):
    with open(keys_path(s), 'w') as out:
        out.write('# capture.py: each capture, the md5 of a file it was made from, the file\n')
        for name in sorted(keys):
            for m, p in keys[name]:
                out.write('%s %s %s\n' % (name, m, p))

def names_of(s, wanted):
    fx = fixtures(s)
    if wanted:
        fx = [f for f in fx if os.path.basename(f)[:-4] in wanted]
        missing = set(wanted) - {os.path.basename(f)[:-4] for f in fx}
        if missing:
            raise SystemExit('capture: no fixture ' + ' '.join(sorted(missing)))
    return fx

def do_write(ref, name, wanted):
    s = SETS[name]
    keys = read_keys(s)
    bad = 0
    for fx in names_of(s, wanted):
        b = os.path.basename(fx)[:-4]
        tmp = tempfile.mkdtemp(prefix='capture-')
        try:
            text = answer(ref, s, fx, tmp)
        except Refused as e:
            print('capture %s: %s - %s; nothing written' % (name, b, e)); bad += 1; continue
        finally:
            shutil.rmtree(tmp)
        if not text.strip() or says_nothing(s, text):
            print('capture %s: %s - the reference\'s verdict says nothing past its class; nothing written' % (name, b)); bad += 1; continue
        os.makedirs(s['dir'], exist_ok=True)
        with open(capture_path(s, fx), 'w') as out:
            out.write(text)
        keys[b] = [(md5(p), p) for p in inputs(fx) + run_links(s, fx, text)]
    write_keys(s, keys)
    return bad

def do_verify(ref, name):
    s = SETS[name]
    bad = n = 0
    for fx in fixtures(s):
        b = os.path.basename(fx)[:-4]
        cap = capture_path(s, fx)
        n += 1
        tmp = tempfile.mkdtemp(prefix='capture-')
        try:
            text = answer(ref, s, fx, tmp)
        except Refused as e:
            print('capture verify %s: %s - %s' % (name, b, e)); bad += 1; continue
        finally:
            shutil.rmtree(tmp)
        if not os.path.isfile(cap) or open(cap, encoding='utf-8', errors='replace').read() != text:
            print('capture verify %s: %s - the reference answers otherwise than %s' % (name, b, cap)); bad += 1
    return bad, n

def do_check(name):
    s = SETS[name]
    keys = read_keys(s)
    bad = n = 0
    if not os.path.isfile(keys_path(s)):
        print('capture check %s: MISSING %s' % (name, keys_path(s))); return 1, 0
    for fx in fixtures(s):
        b = os.path.basename(fx)[:-4]
        cap = capture_path(s, fx)
        n += 1
        if not os.path.isfile(cap) or os.path.getsize(cap) == 0:
            print('capture check %s: MISSING/EMPTY %s' % (name, cap)); bad += 1; continue
        if b not in keys:
            print('capture check %s: %s has no key - capture it' % (name, b)); bad += 1; continue
        stale = [p for m, p in keys[b] if not os.path.isfile(p) or md5(p) != m]
        text = open(cap, encoding='utf-8', errors='replace').read()
        if says_nothing(s, text):
            print('capture check %s: %s says nothing past its class - %s' % (name, b, cap)); bad += 1; continue
        made = inputs(fx) + run_links(s, fx, text)
        keyed = {q for _, q in keys[b]}
        new = [p for p in made if p not in keyed]
        if stale or new:
            print('capture check %s: %s is stale - %s changed since its capture' % (name, b, ' '.join(stale + new))); bad += 1
        elif keyed - set(made):
            print('capture check %s: %s - its key names %s, which it was not made from' % (name, b, ' '.join(sorted(keyed - set(made))))); bad += 1
    for b in sorted(set(keys) - {os.path.basename(f)[:-4] for f in fixtures(s)}):
        print('capture check %s: a key for %s, which is no fixture' % (name, b)); bad += 1
    return bad, n

# `check` on a set made in a scratch directory: clean as made, and each planted
# defect named - a capture missing or empty, a fixture or a file two `use`s away
# edited, a file a `use` can name created, a fixture with no key, a key with no
# fixture, the C the runs linked edited or missing from a run's key, a file of a
# key gone, a run's stub edited, a verdict that says nothing past its class (a
# `refuses` alone, a `runs` with only its C's md5, a `cc-fails` alone, an empty
# line), a header a build reads edited - the fixture's, the stub's, one a header
# includes, one in the set's `incl`, one only `src` holds, one a module the
# fixture uses includes - and a key naming a file the capture was not made from.
# The set is typename's kind with an `incl`, entered in SETS for the run alone.
def selftest():
    home = os.getcwd()
    s = dict(SETS['typename'], incl=['tests/inc'])
    SETS['_selftest'] = s
    try:
        return selftest_on(home, s)
    finally:
        del SETS['_selftest']

def selftest_on(home, s):
    def drop_keys(keep):
        lines = open(keys_path(s)).readlines()
        open(keys_path(s), 'w').write(''.join(l for l in lines if keep(l)))
    plants = [
        ('a capture missing', lambda: os.remove(os.path.join(s['dir'], 'a.reference')), 'MISSING/EMPTY ' + os.path.join(s['dir'], 'a.reference')),
        ('a capture empty', lambda: open(os.path.join(s['dir'], 'a.reference'), 'w').close(), 'MISSING/EMPTY ' + os.path.join(s['dir'], 'a.reference')),
        ('a fixture edited', lambda: open(os.path.join(s['dir'], 'a.exl'), 'a').write('// edited\n'), 'a is stale'),
        ('a file two uses away edited', lambda: open(os.path.join(s['dir'], 'lib', 'inner.exl'), 'a').write('// edited\n'), 'b is stale'),
        ('a file a use can name created', lambda: (os.makedirs(os.path.join(s['dir'], 'lib', 'inner')), open(os.path.join(s['dir'], 'lib', 'inner', 'mod.exl'), 'w').write('pub fn deep() -> int { return 3; }\n')), 'b is stale'),
        ('a fixture with no key', lambda: drop_keys(lambda l: not l.startswith('a ')), 'a has no key'),
        ('a key with no fixture', lambda: open(keys_path(s), 'a').write('gone 0123456789abcdef0123456789abcdef %s\n' % os.path.join(s['dir'], 'gone.exl')), 'a key for gone'),
        ('the C every run linked edited', lambda: open(SYS_HOST, 'a').write('/* edited */\n'), 'b is stale'),
        ('the C a run linked not in its key', lambda: drop_keys(lambda l: not (l.startswith('a ') and l.rstrip().endswith(SYS_HOST))), 'a is stale'),
        ('a file of a key gone', lambda: os.remove(os.path.join(s['dir'], 'lib', 'inner.exl')), 'b is stale'),
        ('the stub of a run edited', lambda: open(os.path.join(s['dir'], 'a_stub.c'), 'a').write('/* edited */\n'), 'a is stale'),
        ('a verdict that says nothing past its class', lambda: open(os.path.join(s['dir'], 'a.reference'), 'w').write('refuses\n'), 'a says nothing past its class'),
        ('a run that says nothing past its C', lambda: open(os.path.join(s['dir'], 'a.reference'), 'w').write('runs\nc 0123456789abcdef0123456789abcdef\n'), 'a says nothing past its class'),
        ('a cc failure that says nothing', lambda: open(os.path.join(s['dir'], 'a.reference'), 'w').write('cc-fails\n'), 'a says nothing past its class'),
        ('an empty line for an answer', lambda: open(os.path.join(s['dir'], 'a.reference'), 'w').write('refuses\n\n'), 'a says nothing past its class'),
        ('a header the fixture includes edited', lambda: open(os.path.join(s['dir'], 'a.h'), 'a').write('/* edited */\n'), 'a is stale'),
        ('a header the stub includes edited', lambda: open(os.path.join(s['dir'], 's.h'), 'a').write('/* edited */\n'), 'a is stale'),
        ('a key naming a file the capture was not made from', lambda: open(keys_path(s), 'a').write('b %s %s\n' % (md5(os.path.join(s['dir'], 'a.h')), os.path.join(s['dir'], 'a.h'))), 'which it was not made from'),
        ('a header a header includes edited', lambda: open(os.path.join(s['dir'], 'deep.h'), 'a').write('/* edited */\n'), 'a is stale'),
        ('a header in the set\'s incl edited', lambda: open('tests/inc/inc.h', 'a').write('/* edited */\n'), 'a is stale'),
        ('a header only src holds edited', lambda: open('src/srconly.h', 'a').write('/* edited */\n'), 'a is stale'),
        ('a header of a name an earlier directory holds edited', lambda: open('src/inc.h', 'a').write('/* edited */\n'), 'a is stale'),
        ('a header a module the fixture uses includes edited', lambda: open(os.path.join(s['dir'], 'lib', 'lib.h'), 'a').write('/* edited */\n'), 'b is stale'),
    ]
    # `write` with a reference that answers nothing: it writes no capture.
    writes = [
        ('a reference killed by a signal', 'typename', '#!/bin/sh\nkill -SEGV $$\n', 'killed by signal 11'),
        ('a reference that refuses in no words', 'typename', '#!/bin/sh\nexit 1\n', 'says nothing past its class'),
        ('a status with no line', 'port-move', '#!/bin/sh\nexit 1\n', 'says nothing past its class'),
        ('a first line that is none', 'port-errors', '#!/bin/sh\nexit 1\n', 'says nothing past its class'),
        ('a script whose reference a signal killed', 'blockdefer', '#!/bin/sh\nkill -SEGV $$\n', 'killed by signal 11'),
        ('a script that fails', 'blockdefer', '#!/bin/sh\nrm -f "$T/e"\n', 'the script failed'),
    ]
    def make(root):
        d = os.path.join(root, s['dir'])
        os.makedirs(os.path.join(d, 'lib'))
        files = {'a.exl': '@c_include("a.h")\n@c_include("inc.h")\n@c_include("srconly.h")\nfn main() { println(1); }\n',
                 'b.exl': 'use lib::*;\nfn main() { println(two()); }\n',
                 'a.h': '#include "deep.h"\n/* the header a includes */\n', 'deep.h': '/* a header a header includes */\n',
                 's.h': '/* the header the stub includes */\n',
                 'lib/mod.exl': 'use inner::*;\n@c_include("lib.h")\npub fn two() -> int { return deep(); }\n',
                 'lib/lib.h': '/* the header a module includes */\n',
                 'lib/inner.exl': 'pub fn deep() -> int { return 2; }\n',
                 'a_stub.c': '#include "s.h"\n/* the stub of a */\n',
                 'a.reference': 'runs\n1\n', 'b.reference': 'runs\n2\n'}
        for name, text in files.items():
            open(os.path.join(d, name), 'w').write(text)
        os.makedirs('tests/inc')
        open('tests/inc/inc.h', 'w').write('/* a header in the set\'s incl */\n')
        os.makedirs('src')
        open('src/srconly.h', 'w').write('/* a header only src holds */\n')
        open('src/inc.h', 'w').write('/* a name the set\'s incl holds too */\n')
        os.makedirs(os.path.dirname(SYS_HOST))
        open(SYS_HOST, 'w').write('/* the host runtime */\n')
        keys = {}
        for b in ('a', 'b'):
            fx = os.path.join(s['dir'], b + '.exl')
            keys[b] = [(md5(f), f) for f in inputs(fx) + run_links(s, fx, files[b + '.reference'])]
        write_keys(s, keys)
    import io, contextlib
    def checked():
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            bad, n = do_check('_selftest')
        return bad, n, out.getvalue()
    bad = 0
    for name, plant, want in [(None, None, None)] + plants:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            make(root)
            if plant:
                plant()
            nbad, n, text = checked()
        finally:
            os.chdir(home)
            shutil.rmtree(root)
        if plant is None and (nbad or n != 2):
            print('capture selftest: the set as made is not clean: ' + text.strip()); bad += 1
        elif plant is not None and (not nbad or want not in text):
            print('capture selftest: %s is not named (wanted "%s"): %s' % (name, want, text.strip() or 'clean')); bad += 1
        elif plant is not None and want.startswith('a ') and ' b ' in text:
            print('capture selftest: %s names b too, which it does not touch: %s' % (name, text.strip())); bad += 1
    # `check` on a capture of another kind that says nothing.
    others = [('an empty first line', 'port-errors', '\n'), ('a status with no line', 'port-move', 'exit 1\n'),
              ('a status with an empty line', 'port-move', 'exit 1\n\n')]
    for name, setname, text in others:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            w = SETS[setname]
            os.makedirs(w['dir'])
            fx = os.path.join(w['dir'], 'a.exl')
            open(fx, 'w').write('fn main() { println(1); }\n')
            open(os.path.join(w['dir'], 'a.reference'), 'w').write(text)
            write_keys(w, {'a': [(md5(f), f) for f in inputs(fx) + run_links(w, fx, text)]})
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                nbad, n = do_check(setname)
        finally:
            os.chdir(home)
            shutil.rmtree(root)
        if not nbad or 'a says nothing past its class' not in out.getvalue():
            print('capture selftest: %s is not named: %s' % (name, out.getvalue().strip() or 'clean')); bad += 1
    for name, setname, script, want in writes:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            make(root)
            w = SETS[setname]
            if setname != 'typename':
                os.makedirs(w['dir'])
                open(os.path.join(w['dir'], 'a.exl'), 'w').write('fn main() { println(1); }\n')
                open(os.path.join(w['dir'], 'a.reference'), 'w').write('exit 1\nthe line before\n')
            open('ref.sh', 'w').write(script)
            os.chmod('ref.sh', 0o755)
            cap = os.path.join(w['dir'], 'a.reference')
            before = open(cap).read()
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                nbad = do_write([os.path.join(root, 'ref.sh')], setname if setname != 'typename' else '_selftest', ['a'])
            kept = open(cap).read() == before
        finally:
            os.chdir(home)
            shutil.rmtree(root)
        if not nbad or want not in out.getvalue() or not kept:
            print('capture selftest: write with %s is not refused (wanted "%s"%s): %s' % (name, want, '' if kept else ', the capture overwritten', out.getvalue().strip() or 'written')); bad += 1
    if bad:
        return 1
    print('capture selftest: clean (the set as made passes; %d planted defects each named: %s; write refuses %s)' % (
        len(plants), ', '.join(p[0] for p in plants), ' and '.join(w[0] for w in writes)))
    return 0

# `verify`'s control: a set's copy with one capture corrupted on purpose, which
# a verify that reads every capture must name.
def verify_control(ref):
    home = os.getcwd()
    s = SETS['runename']
    ref = [os.path.abspath(ref[0])] + ref[1:]
    root = tempfile.mkdtemp(prefix='capture-control-')
    try:
        shutil.copytree(s['dir'], os.path.join(root, s['dir']))
        os.chdir(root)
        victim = fixtures(s)[-1]
        b = os.path.basename(victim)[:-4]
        open(capture_path(s, victim), 'a').write('corrupted on purpose\n')
        import io, contextlib
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            nbad, n = do_verify(ref, 'runename')
    finally:
        os.chdir(home)
        shutil.rmtree(root)
    if nbad != 1 or (' %s - ' % b) not in out.getvalue():
        print('capture verify: the control is not named - %d of %d failed for one capture corrupted (%s): %s' % (nbad, n, b, out.getvalue().strip()))
        return False
    return True

def main(argv):
    ref = ['_build/default/bin/main.exe']
    if '--ref' in argv:
        i = argv.index('--ref'); ref = argv[i + 1].split(); argv = argv[:i] + argv[i + 2:]
    if argv == ['selftest']:
        return selftest()
    if len(argv) < 2 or argv[0] not in ('write', 'verify', 'check'):
        raise SystemExit(__doc__)
    mode, args = argv[0], argv[1:]
    if mode == 'write':
        if args[0] not in SETS:
            raise SystemExit('capture: no set ' + args[0])
        return 1 if do_write(ref, args[0], args[1:]) else 0
    names = sorted(SETS) if args == ['all'] else args
    for nm in names:
        if nm not in SETS:
            raise SystemExit('capture: no set ' + nm)
    bad = total = 0
    if mode == 'verify' and not verify_control(ref):
        return 1
    for nm in names:
        b, n = do_verify(ref, nm) if mode == 'verify' else do_check(nm)
        bad += b; total += n
        if n == 0 and b == 0:
            print('capture %s %s: no fixture - a set with none checks nothing' % (mode, nm)); bad += 1
    if bad:
        print('capture %s: %d of %d captures fail' % (mode, bad, total))
        return 1
    print('capture %s: clean (%d captures in %d sets%s)' % (mode, total, len(names),
          '; the control, one capture corrupted, named' if mode == 'verify' else ''))
    return 0

if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
