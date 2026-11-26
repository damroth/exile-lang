#!/usr/bin/env python3
"""annotate_expect.py FIXTURE CAPTURE - what a tests/annotate fixture says of
the markers `--annotate` writes, read against a capture of them. The capture
holds `exit 0`, the md5 line of the annotated C and its marker lines, each
`/* FILE:LINE:COL */` in the C's order. Each `// expect: [FILE:]LINE:COL` of
the fixture is a marker, the expects in the markers' order - FILE the fixture
itself when not given, `<prelude>` or a path beside the fixture; each `//
absent: LINE:COL` names no marker; each `// count: [FILE:]LINE:COL N` names
exactly N markers; a fixture names at least one expect. Every marker names
`<prelude>` or a file under the fixture's directory as the command line gave
it, so the capture reads the same wherever the tree is. Prints each that
fails and exits 1, or prints nothing."""
import os, re, sys

MARK = re.compile(r'^( *)/\* (.+):(\d+):(\d+) \*/$')

def main(fixture, capture):
    src = open(fixture, encoding='utf-8').read()
    expect = re.findall(r'^// expect: (.*)$', src, re.M)
    absent = re.findall(r'^// absent: (.*)$', src, re.M)
    count = re.findall(r'^// count: (\S+) (\d+)$', src, re.M)
    counts_written = re.findall(r'^// count:.*$', src, re.M)
    lines = open(capture, encoding='utf-8', errors='replace').read().split('\n')
    while lines and lines[-1] == '':
        lines.pop()
    bad = []
    if not expect:
        bad.append('the fixture names no marker: it would hold any capture')
    if not lines or lines[0] != 'exit 0':
        bad.append('the capture does not begin with `exit 0`: %r' % (lines[0] if lines else ''))
    if len(lines) < 2 or not re.fullmatch(r'c [0-9a-f]{32}', lines[1]):
        bad.append('the capture holds no md5 line of the annotated C')
    marks = []
    for l in lines[2:]:
        m = MARK.match(l)
        if not m:
            bad.append('a line of the capture is no marker: %r' % l)
            continue
        marks.append((m.group(2), int(m.group(3)), int(m.group(4))))
    if not marks:
        bad.append('the capture holds no marker')
    here = os.path.dirname(fixture)
    for f, _, _ in marks:
        if f != '<prelude>' and not f.startswith(here + '/'):
            bad.append('a marker names `%s`, not a file under %s as the command line gave it' % (f, here))
            break
    def names(item, mark):
        m = re.fullmatch(r'(?:(.+):)?(\d+):(\d+)', item)
        if not m:
            return None
        f = m.group(1)
        at = (int(m.group(2)), int(m.group(3))) == mark[1:]
        if f is None:
            return at and mark[0] == fixture
        if f == '<prelude>':
            return at and mark[0] == f
        return at and mark[0] == os.path.join(here, f)
    i = 0
    for e in expect:
        if names(e, ('', 0, 0)) is None:
            bad.append('`%s` is no position' % e)
            continue
        while i < len(marks) and not names(e, marks[i]):
            i += 1
        if i == len(marks):
            bad.append('no marker `%s` after the ones named before it' % e)
            break
        i += 1
    for a in absent:
        if names(a, ('', 0, 0)) is None:
            bad.append('`%s` is no position' % a)
        elif any(names(a, mk) for mk in marks):
            bad.append('a marker names `%s`' % a)
    for l in counts_written:
        if not re.fullmatch(r'// count: (\S+) (\d+)', l):
            bad.append('a `// count:` line that is no `POS N`: %r' % l)
    for c, k in count:
        if names(c, ('', 0, 0)) is None:
            bad.append('`%s` is no position' % c)
            continue
        got = sum(1 for mk in marks if names(c, mk))
        if got != int(k):
            bad.append('%d markers name `%s`, the fixture counts %s' % (got, c, k))
    for b in bad:
        print(b)
    return 1 if bad else 0

if __name__ == '__main__':
    sys.exit(main(sys.argv[1], sys.argv[2]))
