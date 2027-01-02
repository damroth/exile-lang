#!/usr/bin/env python3
"""capture.py - the reference's half of a gate, captured once beside each fixture.

    capture.py write | verify ...       refused: they ran the reference, which left
                                        the tree after the commit AFTER-TAG names
    capture.py check  SET... | all      no reference: every capture present and not
                                        empty, and its key naming the files it was
                                        made from as they are now
    capture.py drop   SET NAME...       after the tag: a capture whose question
                                        changed leaves its set, its key saying so
    capture.py expect SET NAME          after the tag: the port's answer, written
                                        where the gate reads it when its outcome is
                                        the one the fixture's `// answer:` lines
                                        give by hand; its C in _build/expect
    capture.py selftest                 no reference: `check` and `expect` name each
                                        defect planted in a set made for them, and
                                        pass the set as made - before the tag and after

A capture is the reference's answer for one fixture, in the file the gate reads
(`.reference`, `.oracle`, a golden dump). Its key, one line per file in the set's
`capture.keys`, is the md5 of every file the answer was made from: the question -
the fixture and every file its `use` items reach - and the environment - the C
linked into a run the answer reports, the headers that build reads, a table its
script reads. A fixture edited after its capture is stale, and `check` names it.
A fixture is a program, or a file of the questions a gate asks where it has none.

After the tag (`tools/capture/AFTER-TAG` names it) nothing writes a capture
again, and `check` holds the question alone. An edited fixture is stale, and its
capture is dropped explicitly: a gate that walks the examples skips a dropped
one, and a dropped fixture of any other set leaves the set's directory. The
environment is not held: the key records what the capture was made with, and a
change in it is the gate's to judge, by the run it compares. The golden dumps
are the port's to write.

After the tag a new fixture's answer is written by hand, and only its C comes
from the port: `expect` reads the fixture's trailer of `// answer: LINE` lines -
the answer the set's gate reads, line for line, less each `c <md5>` line - runs
the port (EXILC_BIN, default `_build/out/host/exilc`) as the reference was run,
and writes the port's answer only when every line but its `c <md5>` lines is the
trailer's; otherwise it prints both and writes nothing. The key says `hand` and
names the port binary the C came from, and the C is left in
`_build/expect/SET/NAME.c` for the review to read. A set over the examples, which
carry no trailer, reads its hand answer from `NAME.answer` beside the capture,
plain lines, and keys it with the fixture. A golden dump has no trailer:
`expect` writes the port's dump, its key saying `port`. A set whose answer holds
facts other than an outcome, a line and C (a script's, a ledger's, an
escape-divergence's, an owner-divergence's, a loop-exit's) has no hand-written
form yet, and `expect` refuses it in a line of its own (tests/README.md).

The reference left the tree after the commit tools/capture/AFTER-TAG names;
`write` and `verify`, which ran it, and `--ref`, which named it, are refused in
lines of their own. `do_write` stays for the selftest, which holds what a capture
written from a reference that answered nothing would have been refused for.
"""
import contextlib, fnmatch, glob, hashlib, io, os, re, shutil, subprocess, sys, tempfile

SYS_HOST = 'runtime/sys_host.c'

# The commit that removes the reference adds this file, naming the tag.
AFTER_TAG = 'tools/capture/AFTER-TAG'

def after_tag():
    return os.path.isfile(AFTER_TAG)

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
    'chipptr':           tests('chipptr', 'verdict', stub='{b}_stub.c'),
    'enuminst':          tests('enuminst', 'verdict'),
    'ckeyword':          tests('ckeyword', 'verdict'),
    'reserved':          tests('reserved', 'verdict'),
    'armbind':           tests('armbind', 'verdict'),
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
    'boundassoc':        tests('boundassoc', 'pcv', cc='fixed'),
    'assigntarget':      tests('assigntarget', 'pcv', cc='line', stub='{b}_stub.c'),
    'monolimit':         tests('monolimit', 'pcv', cc='fixed', secs=60),
    'declscope':         tests('declscope', 'pcv', cc='line'),
    'heldinst':          tests('heldinst', 'pcv', cc='line', secs=10),
    'derefdot':          tests('derefdot', 'pcv', cc='line', secs=10),
    'shortcircuit':      tests('shortcircuit', 'pcv', cc='fixed'),
    'grouping':          tests('grouping', 'pcv', cc='fixed'),
    'lastturn':          tests('lastturn', 'pcv', cc='fixed'),
    'emptystruct':       tests('emptystruct', 'pcv', cc='fixed'),
    'nearest':          tests('nearest', 'pcv', cc='fixed'),
    'floatlit':          tests('floatlit', 'pcv', cc='fixed'),
    'compoundassign':    tests('compoundassign', 'pcv', cc='fixed'),
    'assignover':        tests('assignover', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'tailif':            tests('tailif', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'letwild':           tests('letwild', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'moditem':           tests('moditem', 'pcv', cc='fixed'),
    'leaving':           tests('leaving', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'blockscope':        tests('blockscope', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'borrowend':         tests('borrowend', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
    'builder':           tests('builder', 'pcv', cc='fixed'),
    'arrayrepeat':       tests('arrayrepeat', 'pcv', cc='fixed'),
    'viewmatrix':        tests('viewmatrix', 'pcv', cc='fixed', stub='../letview/ledger_stub.c'),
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
    # The token and AST goldens, the port's to write after the tag; before it the
    # reference's, written by the Makefile's corpus targets and never keyed.
    'golden-tokens':     dict(dir='tests/golden/tokens', kind='dump', ext='.tokens', flags=['--emit-tokens']),
    'golden-ast':        dict(dir='tests/golden/ast', kind='dump', ext='.ast', flags=['--emit-ast']),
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
stub=; [ -f $D/${B}_stub.c ] && stub="--no-runtime --link $D/${B}_stub.c"
ref --target host --c-out $T/h.c $stub -o $T/h $F >/dev/null 2>&1
if [ -x $T/h ]; then echo runs; timeout 60 $T/h 2>&1; [ $? != 124 ] || echo "the run hangs past 60 s"; else echo "host build fails"; fi
'''
# The status and C of `--target c`, then everything it said on stderr.
CERR = '''
ref --target c --c-out $T/o.c $F >/dev/null 2>$T/e; echo "exit $?"; cee $T/o.c; cat $T/e
'''
# The escape pass's line in what the host build prints, or `escape: ok`.
ESCAPE = '''
ref --target host --c-out $T/h.c -o $T/h $F > $T/o 2>&1; echo "exit $?"
l=`grep -m1 'embeds the address\\|use of borrow' $T/o`; echo "${l:-escape: ok}"
'''
LINT = '''
ref --target c --c-out $T/o.c $F > $T/raw 2>&1; echo "exit $?"; cee $T/o.c; grep -v '^wrote ' $T/raw || true
'''
def script(src, run, **kw):
    kw.setdefault('dir', src)
    return dict(kind='script', script=run, src=src, **kw)
SETS.update({
    'xprod':              script('tests/xprod', HOSTRUN, ext='.reference', links=['{D}/{b}_stub.c', SYS_HOST], hand=True),
    'mono-modules':       script('tests/mono', HOSTRUN, ext='.reference', links=[SYS_HOST], hand=True),
    'port-lint':          script('tests/lint', LINT, ext='.lint', exclude='tier_*'),
    'port-lint-examples': script('examples', LINT, dir='tests/golden/lint', ext='.reference', exclude='error_*',
                                skips_dropped=True, answers='.answer'),
    'freestanding':       script('examples', '''
ref --target c --freestanding --c-out $T/o.c $F 2>$T/e >/dev/null; echo "exit $?"; cee $T/o.c; head -1 $T/e
''', dir='tests/golden/freestanding', ext='.reference', skips_dropped=True, answers='.answer'),
    # What a print and a derived Debug show: hosted, with a 32-bit `long`, and without
    # libc (tools/shown_answer.sh, which the gate runs with the port).
    'shown':              script('tests/shown', 'sh tools/shown_answer.sh "$REF" $F $T\n', ext='.reference', hand=True,
                                 links=['tools/shown_answer.sh', SYS_HOST, 'runtime/freestanding.c', 'runtime/freestanding.h']),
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
''', dir='tests/golden/tier', ext='.reference', exclude='error_*', links=['tests/lint/tier_exceptions.txt'],
       skips_dropped=True, answers='.answer'),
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
    # The fixture is the list of write paths; the program is the gate's own.
    'outdir':             script('tests/outdir', '''
printf 'fn main() { println(1); }\\n' > $T/tiny.exl; echo "program `m5 $T/tiny.exl`"
while IFS= read -r spec; do
  flags=${spec%%:*}; want=${spec##*:}
  ref $flags $T/missing/$want $T/tiny.exl >/dev/null 2>&1; rc=$?
  if [ -f $T/missing/$want ]; then w=1; else w=0; fi
  echo "$spec|exit $rc"; echo "$spec|wrote $w"; rm -rf $T/missing
done < $F
''', question='tests/outdir/write_paths.txt', ext='.reference', links=[SYS_HOST]),
    # Each sample's four dumps and C as md5s, its host build's status and line
    # (the output directory and the binary's name made `<out>/exilc_hX`), its run.
    'exilc-driver':       script('tests/driver', '''
for m in "--emit-tokens" "--emit-ast" "--emit-typed-ir --user-only" "--emit-typed-ir --user-only --after-drop"; do
  rm -f $T/d; ref $m $F -o $T/d >/dev/null 2>&1
  if [ -s $T/d ]; then echo "dump $m|`m5 $T/d`"; else echo "dump $m|none"; fi
done
ref --target c --c-out $T/o.c $F >/dev/null 2>&1; cee $T/o.c
ref --target host --c-out $T/exilc_ho.c -o $T/exilc_ho --link runtime/sys_host.c $F > $T/line 2>/dev/null; echo "host-exit $?"
sed "s#$T/#<out>/#g; s#exilc_h[eo]#exilc_hX#g; s/^/host-line /" $T/line
if [ -x $T/exilc_ho ]; then echo runs; timeout 60 $T/exilc_ho 2>&1; [ $? != 124 ] || echo "the run hangs past 60 s"; fi
''', listed='tests/driver/sample.txt', ext='.reference', links=[SYS_HOST], skips_dropped=True),
    # The fixture is the list of modes asked of an input that does not exist
    # (`OUT` a directory); each answer's path made `<input>`.
    'exilc-driver-missing': script('tests/driver', '''
while IFS= read -r m; do
  args=`echo "$m" | sed "s#OUT#$T#"`
  ref $args $T/no_such_input.exl >/dev/null 2>$T/e; rc=$?
  echo "$m|exit $rc"; echo "$m|stderr `grep -c '' $T/e`"; echo "$m|ice `grep -c 'internal compiler error' $T/e`"
  if [ -s $T/e ]; then echo "$m|first `head -1 $T/e | sed "s#$T/no_such_input.exl#<input>#g"`"; fi
done < $F
''', question='tests/driver/missing_input.txt', ext='.reference', keys='capture.missing.keys'),
    # The fixture's C and stderr, and the C of its twin with the type aliases
    # blanked as the gate blanks them.
    'prelude-boundary':   script('tests/preludeboundary', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>$T/e; echo "exit $?"; cee $T/o.c
sed -E 's/^type [A-Za-z]+(<X>)? = .*;$//' $F > $T/$B.twin.exl; echo "twin `m5 $T/$B.twin.exl`"
ref --target c --c-out $T/t.c $T/$B.twin.exl >/dev/null 2>&1; echo "twin-`cee $T/t.c`"
cat $T/e
''', ext='.reference'),
    'port-escape':        script('tests/escape', ESCAPE, ext='.reference'),
    'port-escape-examples': script('examples', ESCAPE, dir='tests/golden/escape', ext='.reference', exclude='error_*', answers='.answer',
                                  skips_dropped=True),
    # The reference's cost report of each program, from its stderr: the status,
    # the human report from its header on, and the json report's line.
    'perfreport':         script('tests/perfreport', '''
ref --target c --c-out $T/o.c --perf-report $F >/dev/null 2>$T/h; echo "exit $?"; sed -n '/^exile perf-report v1/,$p' $T/h
ref --target c --c-out $T/o.c --perf-report=json $F >/dev/null 2>$T/j; grep '^{"version":' $T/j
''', dir='tests/golden/perfreport', ext='.reference'),
    # The dune suite's cases, moved: the reference's answer on each, by its form
    # (tools/suite_answer.sh, which the port's gate reads too).
    'suite':              script('tests/suite', '. tools/suite_answer.sh\n', dir='tests/golden/suite', ext='.reference'),
    'suite-multi':        script('tests/suite/multi/*', '. tools/suite_answer.sh\n', dir='tests/golden/suite-multi', ext='.reference',
                                 match='*_*'),
    # The reference's answer to a command line, the fixture's `// args:` line with
    # `$F` the fixture itself and `$T` a scratch directory: the status, then each
    # line of stdout and stderr, the scratch directory written `T`.
    'cli':                script('tests/cli', '''
a=`sed -n 's|^// args:||p' $F | head -1`; eval "set -- $a"
ref "$@" >$T/o 2>$T/e; echo "exit $?"; sed "s|$T|T|g; s/^/out /" $T/o; sed "s|$T|T|g; s/^/err /" $T/e
''', ext='.reference'),
    # The reference's `--target amiga` on the examples selfhost-amiga drives:
    # its status, C, message and stderr (tools/amiga_answer.sh, which the gate
    # runs with the port); the m68k binary is the toolchain's, not captured.
    'amiga':              script('examples', 'sh tools/amiga_answer.sh "$REF" $F $T/am\n', dir='tests/amiga', ext='.reference',
                                 listed='tests/amiga/list.txt', links=['{D}/{b}_stub.c', 'runtime/sys_amiga.c', 'tools/amiga_answer.sh']),
    # The reference's C with `--annotate`, from the relative path of the fixture:
    # the status, the md5 of the C and its marker lines in their order.
    'annotate':           script('tests/annotate', '''
ref --target c --annotate --c-out $T/o.c $F >/dev/null 2>&1; echo "exit $?"; cee $T/o.c
grep -E '^ */[*] .+:[0-9]+:[0-9]+ [*]/$' $T/o.c || true
''', ext='.reference', hand=True),
    # The reference's status and C, the number of NUL bytes in its first line of
    # stderr and that line without them: a line no `str` of the port can hold.
    'port-lex-divergence': script('src/lex_divergence', '''
ref --target c --c-out $T/o.c $F >/dev/null 2>$T/e; echo "exit $?"; cee $T/o.c
head -1 $T/e > $T/l; echo "nul `tr -cd '\\\\000' < $T/l | wc -c`"; l=`tr -d '\\\\000' < $T/l`; echo "line${l:+ $l}"
''', ext='.reference'),
})

class Refused(Exception):
    pass

def md5(path):
    with open(path, 'rb') as f:
        return hashlib.md5(f.read()).hexdigest()

def fixtures(s):
    if s['kind'] == 'dump':
        return sorted(f for f in glob.glob('examples/*.exl') if not os.path.basename(f).startswith('error_'))
    if s.get('question'):
        return [s['question']]
    if s.get('listed'):
        if not os.path.isfile(s['listed']):
            return []
        return [l.strip() for l in open(s['listed']) if l.strip() and not l.startswith('#')]
    fx = sorted(glob.glob(os.path.join(s.get('src', s['dir']), '*.exl')))
    if s.get('match'):
        fx = [f for f in fx if fnmatch.fnmatch(os.path.basename(f), s['match'])]
    if s.get('exclude'):
        fx = [f for f in fx if not fnmatch.fnmatch(os.path.basename(f), s['exclude'])]
    return fx

def stem(fx):
    return os.path.splitext(os.path.basename(fx))[0]

def capture_path(s, fx):
    b = stem(fx)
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
    if not fx.endswith('.exl'):
        return [os.path.normpath(fx)]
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
    if s['kind'] == 'script' and s.get('hand'):
        # A set answered by hand (`xprod`, `annotate`): its status, its C, and `runs`
        # with what the run prints, or why it did not build - of an annotated C its
        # marker lines. A run that prints nothing says nothing; another script's
        # answer is whole as its script made it.
        rest = [l for l in lines[1:] if not re.fullmatch(r'c [0-9a-f]{32}', l)]
        return not rest or rest == ['runs']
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
    b = stem(fx)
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
        # `ref --target c f 2>ERR; rc=$?` and `head -1 ERR` asks. A compile
        # that says nothing on stderr is said by its C's md5.
        first = (r.stderr.splitlines() or [''])[0]
        if r.returncode == 0 and not first and wrote:
            first = 'c ' + md5(c)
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
    b = stem(fx)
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

# The marks a key line carries in place of an md5: `hand`, an answer written by
# hand whose C came from the port; `port`, a golden dump the port wrote. Beside
# the mark stands the md5 of that port binary, which is no file.
MARKS = ('hand', 'port')

def filed(entries):
    return [(m, p) for m, p in entries if m not in MARKS]

# The kinds whose answer is an outcome, a line or a run's output, and C - what a
# trailer written by hand can say. A ledger's answer is the outcome, the run's
# output with the ledger's count of live blocks, and its exit status.
HAND_KINDS = ('line', 'refuses', 'verdict', 'pc', 'pcv', 'firstline', 'exitline', 'accepts', 'ledger')
ANSWER = re.compile(r'^// answer:(?: (.*))?$')
C_LINE = re.compile(r'c [0-9a-f]{32}')

def port_bin():
    return os.environ.get('EXILC_BIN', '_build/out/host/exilc')

def do_expect(name, wanted):
    if name not in SETS:
        raise SystemExit('capture: no set ' + name)
    if len(wanted) != 1:
        raise SystemExit('capture expect: one fixture - capture.py expect SET NAME')
    s = SETS[name]
    if not after_tag():
        print('capture expect %s: before the tag the reference answers a fixture (capture.py write %s %s)' % (name, name, wanted[0]))
        return 1
    if s['kind'] not in HAND_KINDS + ('dump',) and not s.get('hand') and not s.get('answers'):
        print('capture expect %s: no hand-written form yet - its answer holds facts other than an outcome, a line and C;'
              ' the round that adds a fixture here writes one (tests/README.md)' % name)
        return 1
    port = port_bin()
    if not os.path.isfile(port) or not os.access(port, os.X_OK):
        print('capture expect %s: MISSING port binary %s - build it, or name it in EXILC_BIN' % (name, port))
        return 1
    fx = names_of(s, wanted)[0]
    b = stem(fx)
    hand = None
    beside = beside_of(s, fx)
    if beside is not None:
        lines = open(beside, encoding='utf-8', errors='replace').read().splitlines() if os.path.isfile(beside) else []
        if not lines:
            print('capture expect %s: MISSING/EMPTY %s - write by hand, line for line, what the gate reads of the program (tests/README.md)' % (name, beside))
            return 1
        hand = ''.join(l + '\n' for l in lines)
    elif s['kind'] != 'dump':
        lines = [m.group(1) or '' for m in (ANSWER.match(l) for l in open(fx, encoding='utf-8', errors='replace').read().splitlines()) if m]
        if not lines:
            print('capture expect %s: %s has no `// answer:` line - write by hand what the program does (tests/README.md)' % (name, b))
            return 1
        hand = ''.join(l + '\n' for l in lines)
    tmp = tempfile.mkdtemp(prefix='capture-expect-')
    kept = None
    try:
        try:
            text = answer([port], s, fx, tmp)
        except Refused as e:
            why = str(e).replace('the reference\'s ', 'its ').replace('the reference ', 'it ')
            print('capture expect %s: %s - the port: %s; nothing written' % (name, b, why))
            return 1
        c = os.path.join(tmp, 'o.c')
        if hand is not None and os.path.isfile(c) and os.path.getsize(c) > 0:
            kept = os.path.join('_build', 'expect', name, b + '.c')
            os.makedirs(os.path.dirname(kept), exist_ok=True)
            shutil.copyfile(c, kept)
    finally:
        shutil.rmtree(tmp)
    if hand is not None:
        got = ''.join(l + '\n' for l in text.splitlines() if not C_LINE.fullmatch(l))
        if got != hand:
            print('capture expect %s: %s - the port answers otherwise than the fixture\'s `// answer:` lines; nothing written' % (name, b))
            print('  by hand:\n' + ''.join('    ' + l + '\n' for l in hand.splitlines()) + '  the port:\n'
                  + ''.join('    ' + l + '\n' for l in got.splitlines()), end='')
            return 1
        if says_nothing(s, text):
            print('capture expect %s: %s - the answer says nothing past its class; nothing written' % (name, b))
            return 1
    os.makedirs(s['dir'], exist_ok=True)
    with open(capture_path(s, fx), 'w') as out:
        out.write(text)
    keys = read_keys(s)
    keys[b] = [(md5(p), p) for p in inputs(fx) + run_links(s, fx, text) + ([beside] if beside else [])] + [('hand' if hand is not None else 'port', md5(port))]
    write_keys(s, keys)
    print('capture expect %s: %s - %s written%s' % (name, b, capture_path(s, fx), ', its C in %s for the review' % kept if kept else ''))
    return 0

def names_of(s, wanted):
    fx = fixtures(s)
    if wanted:
        fx = [f for f in fx if stem(f) in wanted]
        missing = set(wanted) - {stem(f) for f in fx}
        if missing:
            raise SystemExit('capture: no fixture ' + ' '.join(sorted(missing)))
    return fx

def do_write(ref, name, wanted):
    s = SETS[name]
    keys = read_keys(s)
    bad = 0
    for fx in names_of(s, wanted):
        b = stem(fx)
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

# A key's line is the question where it names the fixture or a file a `use`
# reaches; the rest - stubs, headers, the runtime, a table - is the environment.
# A hand answer written beside the capture (a set over the examples) is asked as
# the fixture is: an edit to it, or its removal, makes the capture stale.
def beside_of(s, fx):
    return os.path.normpath(os.path.join(s['dir'], stem(fx) + s['answers'])) if s.get('answers') else None

def is_question(p, fx, s):
    return p == os.path.normpath(fx) or p.endswith('.exl') or p == beside_of(s, fx)

def dropped(keys, b):
    return bool(keys.get(b)) and keys[b][0][0] == 'dropped'

def do_check(name):
    s = SETS[name]
    after = after_tag()
    if after and s['kind'] == 'dump':
        print('capture check %s: after the tag %s holds the port\'s goldens, not the reference\'s answers' % (name, s['dir']))
        return 0, len(fixtures(s))
    keys = read_keys(s)
    bad = n = 0
    drift = {}
    if not os.path.isfile(keys_path(s)):
        print('capture check %s: MISSING %s' % (name, keys_path(s))); return 1, 0
    for fx in fixtures(s):
        b = stem(fx)
        cap = capture_path(s, fx)
        n += 1
        if after and dropped(keys, b):
            if os.path.isfile(cap):
                print('capture check %s: %s was dropped after the tag, but %s is still there' % (name, b, cap)); bad += 1
            elif not s.get('skips_dropped') and os.path.isfile(fx):
                print('capture check %s: %s was dropped after the tag, but %s is still in the set, and its gate walks it - move it out' % (name, b, fx)); bad += 1
            continue
        out = ': answer it by hand (capture.py expect %s %s) or drop it (capture.py drop %s %s)' % (name, b, name, b) if after else ''
        if not os.path.isfile(fx):
            print('capture check %s: %s - its fixture %s is not there%s%s' % (
                name, b, fx, ' (%s lists it)' % s['listed'] if s.get('listed') else '', out)); bad += 1; continue
        if not os.path.isfile(cap) or os.path.getsize(cap) == 0:
            print('capture check %s: MISSING/EMPTY %s%s' % (name, cap, ' - after the tag nothing writes it' + out if after else '')); bad += 1; continue
        if b not in keys:
            print('capture check %s: %s has no key - %s' % (name, b, 'after the tag nothing captures it' + out if after else 'capture it')); bad += 1; continue
        entries = filed(keys[b])
        stale = [p for m, p in entries if not os.path.isfile(p) or md5(p) != m]
        text = open(cap, encoding='utf-8', errors='replace').read()
        if says_nothing(s, text):
            print('capture check %s: %s says nothing past its class - %s' % (name, b, cap)); bad += 1; continue
        if after:
            asked = {q: m for m, q in entries if is_question(q, fx, s)}
            beside = beside_of(s, fx)
            now = inputs(fx) + ([beside] if beside and os.path.isfile(beside) else [])
            changed = [q for q in sorted(asked) if q not in now or md5(q) != asked[q]] \
                + [q for q in now if q not in asked]
            if changed:
                print('capture check %s: %s is stale - %s changed since its capture, and after the tag nothing captures it again: answer it by hand (capture.py expect %s %s) or drop it (capture.py drop %s %s)'
                      % (name, b, ' '.join(changed), name, b, name, b)); bad += 1
            for m, q in entries:
                if not is_question(q, fx, s) and (not os.path.isfile(q) or md5(q) != m):
                    drift[q] = drift.get(q, 0) + 1
            continue
        made = inputs(fx) + run_links(s, fx, text)
        keyed = {q for _, q in entries}
        new = [p for p in made if p not in keyed]
        if stale or new:
            print('capture check %s: %s is stale - %s changed since its capture' % (name, b, ' '.join(stale + new))); bad += 1
        elif keyed - set(made):
            print('capture check %s: %s - its key names %s, which it was not made from' % (name, b, ' '.join(sorted(keyed - set(made))))); bad += 1
    for b in sorted(set(keys) - {stem(f) for f in fixtures(s)}):
        if after and dropped(keys, b):
            continue
        print('capture check %s: a key for %s, which is no fixture%s' % (
            name, b, ' - after the tag nothing removes it: drop it (capture.py drop %s %s)' % (name, b) if after else '')); bad += 1
    for q in sorted(drift):
        print('capture check %s: after the tag the environment is not held - %s changed since %d of its captures were made'
              % (name, q, drift[q]))
    return bad, n

def do_drop(name, wanted):
    s = SETS[name]
    if not after_tag():
        print('capture drop %s: before the tag the reference writes a stale capture again (capture.py write %s %s)'
              % (name, name, ' '.join(wanted)))
        return 1
    if s['kind'] == 'dump':
        print('capture drop %s: after the tag %s holds the port\'s goldens, which the port writes again' % (name, s['dir']))
        return 1
    keys = read_keys(s)
    fx = {stem(f): f for f in fixtures(s)}
    bad = 0
    for b in wanted:
        if b not in fx and b not in keys:
            print('capture drop %s: no capture %s' % (name, b)); bad += 1; continue
        path = os.path.normpath(fx[b] if b in fx else keys[b][0][1])
        cap = os.path.join(s['dir'], b + s['ext'])
        if os.path.isfile(cap):
            os.remove(cap)
        keys[b] = [('dropped', path)]
        print('capture drop %s: %s dropped%s' % (name, b, '' if s.get('skips_dropped') or b not in fx
              else ' - move %s out of the set: its gate walks the set\'s directory' % path))
    write_keys(s, keys)
    return bad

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
    def checked(name='_selftest'):
        out = io.StringIO()
        try:
            with contextlib.redirect_stdout(out):
                bad, n = do_check(name)
        except Exception as e:
            return 1, 0, 'the check raised %s' % type(e).__name__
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
        elif 'capture.py drop' in text:
            print('capture selftest: %s names drop, which is refused before the tag: %s' % (name or 'the set as made', text.strip())); bad += 1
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
    # After the tag: the question held, the environment recorded, a stale capture
    # dropped by name; nothing written or verified again, and the golden dumps the
    # port's.
    def tagged():
        os.makedirs(os.path.dirname(AFTER_TAG), exist_ok=True)
        open(AFTER_TAG, 'w').write('the tag\n')
    def edit(path):
        open(path, 'a').write('// edited\n' if path.endswith('.exl') else '/* edited */\n')
    def drop(b):
        with contextlib.redirect_stdout(io.StringIO()):
            do_drop('_selftest', [b])
    def at(*p):
        return os.path.join(s['dir'], *p)
    afters = [
        ('the set as made', lambda: None, None, None),
        ('the C every run linked edited', lambda: edit(SYS_HOST), None, SYS_HOST + ' changed since 2 of its captures'),
        ('a run\'s stub edited', lambda: edit(at('a_stub.c')), None, 'a_stub.c changed since 1 of its captures'),
        ('a header a header includes edited', lambda: edit(at('deep.h')), None, 'deep.h changed since 1 of its captures'),
        ('a fixture edited', lambda: edit(at('a.exl')), 'a is stale', 'capture.py drop _selftest a'),
        ('a file two uses away edited', lambda: edit(at('lib', 'inner.exl')), 'b is stale', None),
        ('a file a use can name created', lambda: (os.makedirs(at('lib', 'inner')), open(at('lib', 'inner', 'mod.exl'), 'w').write(
            'pub fn deep() -> int { return 3; }\n')), 'b is stale', None),
        ('a capture dropped, its fixture still in the set', lambda: (edit(at('a.exl')), drop('a')), 'a was dropped after the tag, but', 'move it out'),
        ('a capture dropped, its fixture moved out', lambda: (edit(at('a.exl')), drop('a'), os.remove(at('a.exl'))), None, None),
        ('a dropped capture written back', lambda: (drop('a'), open(at('a.reference'), 'w').write('runs\n1\n')), 'is still there', None),
        ('a dropped capture a gate skips', lambda: (s.__setitem__('skips_dropped', True), edit(at('a.exl')), drop('a')), None, None),
        ('a capture missing', lambda: os.remove(at('a.reference')), 'MISSING/EMPTY', 'capture.py drop _selftest a'),
        ('a fixture with no key', lambda: drop_keys(lambda l: not l.startswith('a ')), 'a has no key', 'capture.py drop _selftest a'),
        ('a key with no fixture', lambda: open(keys_path(s), 'a').write('gone 0123456789abcdef0123456789abcdef %s\n' % at('gone.exl')),
         'a key for gone', 'capture.py drop _selftest gone'),
        ('a file a use reached deleted', lambda: os.remove(at('lib', 'inner.exl')), 'b is stale', 'capture.py drop _selftest b'),
    ]
    for name, plant, named, said in afters:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            make(root)
            tagged()
            plant()
            nbad, n, text = checked()
        finally:
            s.pop('skips_dropped', None)
            os.chdir(home)
            shutil.rmtree(root)
        if named and (not nbad or named not in text or (said and said not in text)):
            print('capture selftest: after the tag, %s is not named (wanted "%s"%s): %s' % (name, named, ' and "%s"' % said if said else '', text.strip() or 'clean')); bad += 1
        elif not named and (nbad or (said and said not in text)):
            print('capture selftest: after the tag, %s does not pass%s: %s' % (name, ' saying "%s"' % said if said else '', text.strip() or 'clean')); bad += 1
    # A fixture that is a file of questions, and fixtures a list names: the
    # question held after the tag, a fixture gone named on either side of it, a
    # key saying `dropped` honoured only after it.
    sq = dict(kind='firstline', dir='tests/qset', question='tests/qset/questions.txt', ext='.reference', flags=['--emit-tokens'])
    sl = dict(kind='firstline', dir='tests/lset', listed='tests/lset/list.txt', ext='.reference', flags=['--emit-tokens'], skips_dropped=True)
    def make_ql():
        for w, files in ((sq, {'questions.txt': 'one\ntwo\n', 'questions.reference': 'the answer\n'}),
                         (sl, {'list.txt': 'tests/lset/x.exl\ntests/lset/y.exl\n', 'x.exl': 'fn main() { println(1); }\n',
                               'y.exl': 'fn main() { println(2); }\n', 'x.reference': 'the answer\n', 'y.reference': 'the answer\n'})):
            os.makedirs(w['dir'])
            for f, text in files.items():
                open(os.path.join(w['dir'], f), 'w').write(text)
            write_keys(w, {stem(fx): [(md5(q), q) for q in inputs(fx)] for fx in fixtures(w)})
    def drop_in(setname, b):
        with contextlib.redirect_stdout(io.StringIO()):
            do_drop(setname, [b])
    def key_dropped(w, b, path):
        k = read_keys(w)
        k[b] = [('dropped', path)]
        write_keys(w, k)
    qls = [
        ('the question set as made', False, '_selftest_q', lambda: None, None, None),
        ('the listed set as made', False, '_selftest_l', lambda: None, None, None),
        ('the question set as made after the tag', True, '_selftest_q', lambda: None, None, None),
        ('the listed set as made after the tag', True, '_selftest_l', lambda: None, None, None),
        ('a question file edited after the tag', True, '_selftest_q', lambda: edit('tests/qset/questions.txt'),
         'questions is stale', 'capture.py drop _selftest_q questions'),
        ('a question file gone before the tag', False, '_selftest_q', lambda: os.remove('tests/qset/questions.txt'),
         'its fixture tests/qset/questions.txt is not there', None),
        ('a question file gone after the tag', True, '_selftest_q', lambda: os.remove('tests/qset/questions.txt'),
         'its fixture tests/qset/questions.txt is not there', 'capture.py drop _selftest_q questions'),
        ('a question file gone and dropped', True, '_selftest_q', lambda: (os.remove('tests/qset/questions.txt'), drop_in('_selftest_q', 'questions')),
         None, None),
        ('a listed fixture gone before the tag', False, '_selftest_l', lambda: os.remove('tests/lset/y.exl'),
         'y - its fixture tests/lset/y.exl is not there (tests/lset/list.txt lists it)', None),
        ('a listed fixture gone after the tag', True, '_selftest_l', lambda: os.remove('tests/lset/y.exl'),
         'y - its fixture tests/lset/y.exl is not there', 'capture.py drop _selftest_l y'),
        ('a listed fixture gone and dropped', True, '_selftest_l', lambda: (os.remove('tests/lset/y.exl'), drop_in('_selftest_l', 'y')),
         None, None),
        ('a key saying dropped before the tag, its capture gone', False, '_selftest_l',
         lambda: (key_dropped(sl, 'y', 'tests/lset/y.exl'), os.remove('tests/lset/y.reference')), 'MISSING/EMPTY tests/lset/y.reference', None),
        ('a key saying dropped before the tag, its capture there', False, '_selftest_l',
         lambda: key_dropped(sl, 'y', 'tests/lset/y.exl'), 'y is stale', None),
    ]
    SETS['_selftest_q'], SETS['_selftest_l'] = sq, sl
    try:
        for name, tag, setname, plant, named, said in qls:
            root = tempfile.mkdtemp(prefix='capture-selftest-')
            try:
                os.chdir(root)
                make_ql()
                if tag:
                    tagged()
                plant()
                nbad, n, text = checked(setname)
            finally:
                os.chdir(home)
                shutil.rmtree(root)
            if named and (not nbad or named not in text or (said and said not in text)):
                print('capture selftest: %s is not named (wanted "%s"%s): %s' % (name, named, ' and "%s"' % said if said else '', text.strip() or 'clean')); bad += 1
            elif not named and nbad:
                print('capture selftest: %s does not pass: %s' % (name, text.strip())); bad += 1
            elif not tag and 'capture.py drop' in text:
                print('capture selftest: %s names drop, which is refused before the tag: %s' % (name, text.strip())); bad += 1
    finally:
        del SETS['_selftest_q'], SETS['_selftest_l']
    # The modes a tag closes or opens, each refused on its wrong side.
    modes = [('write after the tag', True, ['write', '_selftest', 'a'], 'nothing writes or verifies'),
             ('verify after the tag', True, ['verify', '_selftest'], 'nothing writes or verifies'),
             ('drop before the tag', False, ['drop', '_selftest', 'a'], 'before the tag the reference writes')]
    for name, tag, argv, want in modes:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            make(root)
            if tag:
                tagged()
            before = open(at('a.reference')).read()
            out = io.StringIO()
            try:
                with contextlib.redirect_stdout(out):
                    rc = main(argv)
            except (Exception, SystemExit) as e:
                rc = 1
                out.write('the call went on and raised %s' % e.__class__.__name__)
            kept = os.path.isfile(at('a.reference')) and open(at('a.reference')).read() == before
        finally:
            os.chdir(home)
            shutil.rmtree(root)
        if not rc or want not in out.getvalue() or not kept:
            print('capture selftest: %s is not refused (wanted "%s"%s): %s' % (name, want, '' if kept else ', the capture touched', out.getvalue().strip() or 'rc 0')); bad += 1
    # A golden dump: stale before the tag, the port's after it, and not dropped.
    g = SETS['golden-ir']
    for name, tag, call, want, named in [
            ('a golden\'s example edited before the tag', False, lambda: do_check('golden-ir'), 'x is stale', True),
            ('a golden\'s example edited after the tag', True, lambda: do_check('golden-ir'), 'holds the port\'s goldens', False),
            ('a golden dropped after the tag', True, lambda: (do_drop('golden-ir', ['x']), 0), 'which the port writes again', True)]:
        root = tempfile.mkdtemp(prefix='capture-selftest-')
        try:
            os.chdir(root)
            os.makedirs('examples')
            os.makedirs(g['dir'])
            open('examples/x.exl', 'w').write('fn main() { println(1); }\n')
            open(os.path.join(g['dir'], 'x.ir'), 'w').write('the golden\n')
            write_keys(g, {'x': [(md5('examples/x.exl'), 'examples/x.exl')]})
            edit('examples/x.exl')
            if tag:
                tagged()
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                r = call()
            nbad = r[0]
        finally:
            os.chdir(home)
            shutil.rmtree(root)
        if bool(nbad) != named or want not in out.getvalue():
            print('capture selftest: %s - wanted %s "%s": %s' % (name, 'a refusal' if named else 'a pass', want, out.getvalue().strip() or 'nothing')); bad += 1
    bad += selftest_expect(home, tagged)
    if bad:
        return 1
    print('capture selftest: clean (the set as made passes; %d planted defects each named: %s; write refuses %s; '
          'after the tag %d plants: %s; a file of questions and a list, %d plants: %s; %s refused; '
          'a golden stale before the tag and the port\'s after it; expect: %s)' % (
        len(plants), ', '.join(p[0] for p in plants), ' and '.join(w[0] for w in writes),
        len(afters), ', '.join(a[0] for a in afters), len(qls), ', '.join(q[0] for q in qls), ', '.join(m[0] for m in modes),
        ', '.join(n for n, _ in EXPECT_PLANTS)))
    return 0

# `expect` on a set made for it: the port's answer written only when it is the
# trailer's and keyed `hand`, a golden written by the port and keyed `port`, and
# each refusal in its own words. Each plant is (name, what it does, what it must
# say); what it does returns its status and whether the capture is there.
EXPECT_SET = dict(kind='refuses', dir='tests/eset', ext='.reference')
# A script set with a hand-written form, as `xprod` has: the script stands in for
# a host run, so the plant needs no compiler.
EXPECT_SCRIPT_SET = dict(kind='script', dir='tests/eset', ext='.sref', keys='script.keys', hand=True,
                         script='echo "exit 0"; echo "c 0123456789abcdef0123456789abcdef"; echo runs; echo 7\n')
# The same set answered beside its fixture, as the sets over the examples are.
EXPECT_BESIDE_SET = dict(EXPECT_SCRIPT_SET, hand=False, keys='beside.keys', answers='.answer')
EXPECT_SCRIPT_TRAILER = '// answer: exit 0\n// answer: runs\n// answer: 7\n'
EXPECT_TRAILER = '// answer: refuses\n// answer: tests/eset/a.exl:1:1: error: refused by the port\n'
EXPECT_PORTS = {
    'port.sh': '#!/bin/sh\nfor a; do f=$a; done\necho "$f:1:1: error: refused by the port" >&2\nexit 1\n',
    'mute.sh': '#!/bin/sh\nexit 1\n',
    'dump.sh': '#!/bin/sh\nwhile [ $# -gt 1 ]; do [ "$1" = -o ] && o=$2; shift; done\necho "the port\'s dump" > "$o"\n',
}

def expect_quiet(name, b):
    with contextlib.redirect_stdout(io.StringIO()):
        return do_expect(name, [b])

def expect_as_made():
    rc = do_expect('_selftest_e', ['a'])
    keyed = ' hand ' in open(keys_path(EXPECT_SET)).read()
    rc = rc or do_check('_selftest_e')[0]
    return (rc if keyed else 1), True

def expect_edited():
    rc = expect_quiet('_selftest_e', 'a')
    open('tests/eset/a.exl', 'a').write('// edited\n')
    return (do_check('_selftest_e')[0] if rc == 0 else 0), True

def expect_golden():
    os.makedirs('examples')
    open('examples/x.exl', 'w').write('fn main() { println(1); }\n')
    os.environ['EXILC_BIN'] = os.path.abspath('dump.sh')
    rc = do_expect('_selftest_g', ['x'])
    g = SETS['_selftest_g']
    ok = rc == 0 and open(os.path.join(g['dir'], 'x.ir')).read() == 'the port\'s dump\n' and ' port ' in open(keys_path(g)).read()
    return (0 if ok else 1), ok

def expect_trailer(trailer):
    open('tests/eset/a.exl', 'w').write('fn main() { println(1); }\n' + trailer)

def expect_script(trailer):
    expect_trailer(trailer)
    rc = do_expect('_selftest_s', ['a'])
    if rc != 0:
        return rc
    keyed = ' hand ' in open(keys_path(EXPECT_SCRIPT_SET)).read()
    return do_check('_selftest_s')[0] if keyed else 1

def expect_beside(answer):
    if answer is not None:
        open('tests/eset/a.answer', 'w').write(answer)
    rc = do_expect('_selftest_b', ['a'])
    if rc != 0:
        return rc
    keyed = ' hand ' in open(keys_path(EXPECT_BESIDE_SET)).read()
    if not keyed:
        return 1
    rc = do_check('_selftest_b')[0]
    open('tests/eset/a.answer', 'a').write('8\n')
    return rc or (0 if do_check('_selftest_b')[0] else 1)

def expect_with(port, trailer):
    expect_trailer(trailer)
    os.environ['EXILC_BIN'] = os.path.abspath(port)
    return do_expect('_selftest_e', ['a'])

# (name, tagged, what it does, its status: 0 a pass, 1 a refusal, the words it
# must say, whether tests/eset/a.reference stands after it)
EXPECT_PLANTS = [
    ('the set as made', (True, expect_as_made, 0, 'tests/eset/a.reference written', True)),
    ('a hand answer whose fixture was edited', (True, expect_edited, 1, 'answer it by hand (capture.py expect _selftest_e a)', True)),
    ('a golden the port writes', (True, expect_golden, 0, 'tests/golden/ir/x.ir written', False)),
    ('a trailer the port answers otherwise', (True, lambda: expect_with('port.sh', EXPECT_TRAILER.replace('by the port', 'by hand')), 1,
                                              'the port answers otherwise', False)),
    ('a fixture with no answer line', (True, lambda: expect_with('port.sh', ''), 1, 'has no `// answer:` line', False)),
    ('a port that refuses in no words', (True, lambda: expect_with('mute.sh', '// answer: refuses\n'), 1, 'says nothing past its class', False)),
    ('expect before the tag', (False, lambda: do_expect('_selftest_e', ['a']), 1, 'before the tag the reference answers', False)),
    ('a set with no hand-written form', (True, lambda: do_expect('blockdefer', ['a']), 1, 'no hand-written form yet', False)),
    ('a script set answered by hand', (True, lambda: expect_script(EXPECT_SCRIPT_TRAILER), 0, 'tests/eset/a.sref written', False)),
    ('a script set the port answers otherwise', (True, lambda: expect_script(EXPECT_SCRIPT_TRAILER.replace('7', '8')), 1,
                                                  'the port answers otherwise', False)),
    ('a script set answered beside its fixture, its answer then edited', (True, lambda: expect_beside('exit 0\nruns\n7\n'), 0,
                                                                            'tests/eset/a.sref written', False)),
    ('a script set answered beside its fixture otherwise', (True, lambda: expect_beside('exit 0\nruns\n8\n'), 1,
                                                             'the port answers otherwise', False)),
    ('a script set with no answer beside its fixture', (True, lambda: expect_beside(None), 1,
                                                         'MISSING/EMPTY tests/eset/a.answer', False)),
    ('the port missing', (True, lambda: (os.environ.__setitem__('EXILC_BIN', 'no-port'), do_expect('_selftest_e', ['a']))[1], 1,
                          'MISSING port binary no-port', False)),
    ('--ref given', (True, lambda: main(['--ref', 'x', 'check', 'all']), 1, '--ref - the reference left the tree', False)),
]

def selftest_expect(home, tagged):
    bad = 0
    saved = os.environ.get('EXILC_BIN')
    SETS['_selftest_e'] = EXPECT_SET
    SETS['_selftest_s'] = EXPECT_SCRIPT_SET
    SETS['_selftest_b'] = EXPECT_BESIDE_SET
    SETS['_selftest_g'] = dict(SETS['golden-ir'])
    try:
        for name, (tag, act, rc_want, want, stands) in EXPECT_PLANTS:
            root = tempfile.mkdtemp(prefix='capture-selftest-')
            out = io.StringIO()
            try:
                os.chdir(root)
                os.makedirs(EXPECT_SET['dir'])
                expect_trailer(EXPECT_TRAILER)
                for n, text in EXPECT_PORTS.items():
                    open(n, 'w').write(text)
                    os.chmod(n, 0o755)
                os.environ['EXILC_BIN'] = os.path.abspath('port.sh')
                if tag:
                    tagged()
                with contextlib.redirect_stdout(out):
                    r = act()
                rc = r[0] if isinstance(r, tuple) else r
                there = os.path.isfile(os.path.join(EXPECT_SET['dir'], 'a.reference'))
                if there != stands:
                    out.write(' [tests/eset/a.reference %s]' % ('written' if there else 'not written'))
                    rc = -1 if rc_want == 0 else 0
            except (Exception, SystemExit) as x:
                rc = -1
                out.write('raised %s: %s' % (x.__class__.__name__, x))
            finally:
                os.chdir(home)
                shutil.rmtree(root)
            if bool(rc) != bool(rc_want) or want not in out.getvalue():
                print('capture selftest: expect - %s: wanted %s "%s": %s' % (
                    name, 'a refusal' if rc_want else 'a pass', want, out.getvalue().strip() or 'nothing')); bad += 1
    finally:
        del SETS['_selftest_e'], SETS['_selftest_s'], SETS['_selftest_b'], SETS['_selftest_g']
        if saved is None:
            os.environ.pop('EXILC_BIN', None)
        else:
            os.environ['EXILC_BIN'] = saved
    return bad

def main(argv):
    if '--ref' in argv:
        print('capture: --ref - the reference left the tree after the commit %s names; nothing runs it' % AFTER_TAG)
        return 1
    if argv == ['selftest']:
        return selftest()
    if len(argv) < 2 or argv[0] not in ('write', 'verify', 'check', 'drop', 'expect'):
        raise SystemExit(__doc__)
    mode, args = argv[0], argv[1:]
    if mode == 'expect':
        return 1 if do_expect(args[0], args[1:]) else 0
    if mode in ('write', 'verify'):
        print('capture %s: the reference left the tree after the commit %s names - nothing writes or verifies a capture'
              ' again; a stale one is answered by hand (capture.py expect SET NAME) or dropped (capture.py drop SET NAME)'
              % (mode, AFTER_TAG))
        return 1
    if mode == 'drop':
        if args[0] not in SETS:
            raise SystemExit('capture: no set ' + args[0])
        return 1 if do_drop(args[0], args[1:]) else 0
    names = sorted(SETS) if args == ['all'] else args
    for nm in names:
        if nm not in SETS:
            raise SystemExit('capture: no set ' + nm)
    bad = total = 0
    for nm in names:
        b, n = do_check(nm)
        bad += b; total += n
        if n == 0 and b == 0:
            print('capture %s %s: no fixture - a set with none checks nothing' % (mode, nm)); bad += 1
    if bad:
        print('capture %s: %d of %d captures fail' % (mode, bad, total))
        return 1
    print('capture %s: clean (%d captures in %d sets)' % (mode, total, len(names)))
    return 0

if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
