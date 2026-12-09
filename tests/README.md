# Writing a test

The gates of `make selfhost-verify` read their fixtures from `tests/`,
`src/*_errors` and `examples/`. This page says how a new one is written.

## The expected answer is written by hand

What a new test expects - the output of its run, or the line its refusal
prints - is written by hand, from what the program is meant to do. It is never
taken from the compiler under test: an expectation copied from the compiler can
only say that the compiler still does what it did.

What may come from the compiler is what it emits: the md5 of its C, and the
dumps under `tests/golden`. The review reads that C or dump before the test is
accepted.

### A fixture of a captured set

Most gates read an answer file beside the fixture (`.reference`, `.oracle`):
the outcome, the md5 of the C, then the run's output or the refusal's line.
The answers already there were the OCaml reference's, captured; it answers
nothing now. A new fixture's answer is made this way:

1. At the end of the fixture, write the answer by hand, line by line as the
   gate reads it, less any `c <md5>` line:

       // answer: runs
       // answer: 3

   or

       // answer: refuses
       // answer: tests/boundassoc/refuse_x.exl:4:12: error: ...

2. `make expect SET=<set> NAME=<fixture>` runs the port and writes the answer
   file only when the port's answer, less its `c <md5>` lines, is the one you
   wrote; otherwise it prints both and writes nothing. The C the port emitted
   is left in `_build/expect/<set>/<fixture>.c` for the review.

The sets are those of `tools/capture/capture.py`. A set whose answer holds facts
other than an outcome, a line and C (a script's) has no hand-written form yet:
`expect` says so, and the change that first adds a fixture there writes one.

### An example

An example's `examples/NAME.expected` is what the program prints, written by
hand. Its golden dumps are the port's: `make expect SET=golden-tokens NAME=...`,
and the same for `golden-ast`, `golden-ir` and `golden-ir-drop`; the review
reads them.

An example carries no trailer, so the four sets that ask other facts of it -
`port-lint-examples`, `freestanding`, `tier-examples`, `port-escape-examples` -
read its hand answer from `NAME.answer` beside the capture, in the set's
directory under `tests/golden`: plain lines, as the gate reads them, less any
`c <md5>` line. `make expect` then writes the capture as for a trailer, and an
edit to the `.answer` makes the capture stale.

## A test must be able to fail

A new test is red on the compiler before the change it pins - the previous
binary, `make floor-binary REF=<commit>` - for the reason it exists. A test
that is green there is a guard, and each guard is red on a one-step change to
the mechanism it holds.

## The captured answers

The reference's captured answers stay as they are: `capture.py check` holds
each to the fixture it was made from. A fixture whose question a change makes
stale is answered by hand again (`make expect`) or dropped
(`capture.py drop SET NAME`), and the change says which.
