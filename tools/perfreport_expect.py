#!/usr/bin/env python3
"""perfreport_expect.py FIXTURE CAPTURE - what a tests/perfreport fixture says
of its report, read against a capture of it. The capture holds `exit 0`, the
human report from its `exile perf-report v1` header, and the json report's
line. Each `// expect: TAIL` of the fixture is the end of a line of the human
report past its `Totals:` line; the `// order: TAIL` lines are the ends of such
lines in this order; each `// absent: TEXT` is in none of those lines; a
fixture names at least one of the three. Prints each that fails and exits 1,
or prints nothing."""
import re, sys

def main(fixture, capture):
    src = open(fixture, encoding='utf-8').read()
    expect = re.findall(r'^// expect: (.*)$', src, re.M)
    absent = re.findall(r'^// absent: (.*)$', src, re.M)
    order = re.findall(r'^// order: (.*)$', src, re.M)
    lines = open(capture, encoding='utf-8', errors='replace').read().split('\n')
    bad = []
    if not expect and not absent and not order:
        bad.append('the fixture names no line: it would hold any report')
    if lines[0] != 'exit 0':
        bad.append('the capture does not begin with `exit 0`: %r' % lines[0])
    if not any(l.startswith('exile perf-report v1') for l in lines):
        bad.append('the capture holds no human report')
    if not any(l.startswith('{"version":1,') for l in lines):
        bad.append('the capture holds no json report')
    start = next((i for i, l in enumerate(lines) if l.startswith('Totals:')), None)
    end = next((i for i, l in enumerate(lines) if l.startswith('{"version":')), len(lines))
    body = [l.rstrip() for l in lines[start:end]] if start is not None else []
    for e in expect:
        if not any(l.endswith(e) for l in body):
            bad.append('no line ends with `%s`' % e)
    i = 0
    for o in order:
        while i < len(body) and not body[i].endswith(o):
            i += 1
        if i == len(body):
            bad.append('no line ends with `%s` after the ones ordered before it' % o)
            break
        i += 1
    for a in absent:
        hit = next((l for l in body if a in l), None)
        if hit is not None:
            bad.append('`%s` is in `%s`' % (a, hit.strip()))
    for b in bad:
        print(b)
    return 1 if bad else 0

if __name__ == '__main__':
    sys.exit(main(sys.argv[1], sys.argv[2]))
