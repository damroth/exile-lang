#!/usr/bin/env python3
"""help_flags.py SRC BIN - the port's `--help` against its parser, both ways.

Every flag `parse_cli` in SRC compares an argument with has one line of BIN's
`--help`, and every line names only flags the parser takes (`--help` and `-h`
share one); the usage line, first, names only flags the parser takes. A flag
added to the parser without a line, or a line kept for a flag gone, is named."""
import re, subprocess, sys

src, binp = sys.argv[1:3]
text = open(src).read()
m = re.search(r'\nfn parse_cli\(.*?\n}\n', text, re.S)
if not m:
    sys.exit('help_flags: no fn parse_cli in %s' % src)
parser = re.findall(r'str::eq\(arg, "(-[^"]*)"\)', m.group(0))
if len(parser) < 2:
    sys.exit('help_flags: parse_cli in %s compares %d flags - the walk read nothing' % (src, len(parser)))

r = subprocess.run([binp, '--help'], capture_output=True, text=True)
if r.returncode != 0 or r.stderr:
    sys.exit('help_flags: `%s --help` ended %d, stderr %r' % (binp, r.returncode, r.stderr[:200]))
lines = r.stdout.rstrip('\n').split('\n')
if not lines[0].startswith('usage: exilc '):
    sys.exit('help_flags: the first line of --help is no usage line: %r' % lines[0])

bad = []
helped = []
for l in lines[1:]:
    lm = re.match(r'^  (-[\w-]+)(?:, (-[\w-]+))?(?: \S+)?  +\S', l)
    if not lm:
        bad.append('a line of --help that names no flag: %r' % l)
        continue
    helped += [g for g in lm.groups() if g]
for f in sorted(set(parser)):
    if f not in helped:
        bad.append('the parser takes %s and --help has no line for it' % f)
for f in sorted(set(helped)):
    if f not in parser:
        bad.append('--help has a line for %s, which the parser does not take' % f)
    if helped.count(f) > 1:
        bad.append('--help has %d lines for %s' % (helped.count(f), f))
for f in sorted(set(re.findall(r'(?<![\w-])(--?[a-z][\w-]*)', lines[0]))):
    if f not in parser:
        bad.append('the usage line names %s, which the parser does not take' % f)
if bad:
    print('\n'.join(bad))
    sys.exit(1)
print('help_flags: %d flags, each with its line of --help, and no line beside them' % len(set(parser)))
