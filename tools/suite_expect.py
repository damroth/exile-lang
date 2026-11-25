#!/usr/bin/env python3
"""suite_expect.py - what a fixture of tests/suite says it looks for, read
from the trailer of comment lines after its program.

  suite_expect.py facts FIXTURE OUTPUT   one line per `// expect: TEXT` and
      `// absent: TEXT` of the fixture, in its order: `has TEXT` when OUTPUT
      holds TEXT, `lacks TEXT` when it does not. TEXT is written with `\\n`
      for a newline, `\\t` for a tab, `\\s` for a space it ends with and
      `\\\\` for a backslash.
  suite_expect.py claims FIXTURE         the same lines as the fixture claims
      them: `has` for each expect, `lacks` for each absent.
  suite_expect.py meta FIXTURE KEY       the value of `// KEY: VALUE`, or
      nothing."""
import re, sys

def lines_of(fixture):
    return open(fixture, encoding='latin-1').read().split('\n')

def decode(t):
    out, i = [], 0
    while i < len(t):
        if t[i] == '\\' and i + 1 < len(t):
            out.append({'n': '\n', '\\': '\\', 't': '\t', 's': ' '}.get(t[i + 1], '\\' + t[i + 1]))
            i += 2
        else:
            out.append(t[i])
            i += 1
    return ''.join(out)

def needles(fixture):
    out = []
    for l in lines_of(fixture):
        m = re.match(r'^// (expect|absent): (.*)$', l)
        if m:
            out.append((m.group(1), m.group(2)))
    return out

def main(argv):
    what = argv[1]
    if what == 'facts':
        text = open(argv[3], encoding='latin-1').read()
        for _, t in needles(argv[2]):
            print('%s %s' % ('has' if decode(t) in text else 'lacks', t))
    elif what == 'claims':
        for k, t in needles(argv[2]):
            print('%s %s' % ('has' if k == 'expect' else 'lacks', t))
    elif what == 'meta':
        for l in lines_of(argv[2]):
            m = re.match(r'^// %s: (.*)$' % re.escape(argv[3]), l)
            if m:
                print(m.group(1))
                break
    else:
        print('suite_expect.py: facts|claims|meta', file=sys.stderr)
        return 2
    return 0

if __name__ == '__main__':
    sys.exit(main(sys.argv))
