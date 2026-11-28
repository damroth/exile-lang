# Fixtures the REFERENCE cannot compile, or compiles where the port refuses

Every other differential gate in this repo runs both compilers and compares them.
These cannot: the reference aborts on them, so there is nothing to compare against
and `tools/probe.sh` would classify the run as a crash rather than a measurement.

A fixture belongs here only when the reference's failure is a MEASURED defect with
a register entry naming its mechanism. The gate then pins two things:

- the reference still ABORTS, recognised by the `internal compiler error` marker
  in its output rather than by its exit status - an assertion failure exits 1 and
  so does an ordinary refusal, so a reference fixed by REFUSING the input instead
  would have left a status-only check green and the register entry alive past its
  subject, which is the one thing this directory promises not to do;
- the port builds it, runs it, and produces exactly its `.expected` output; or,
  for a fixture named `refuse_*`, refuses it in exactly the line its `.expected`
  holds, writing no C - a program with nothing C could be given, where the port's
  line replaces the reference's abort.

The second half is the port's registered divergence made executable. The port does
not copy an abort: an abort replaces the reader's program with a crash, and the
zone rule lets the port do better here provided the difference is registered and
gated behaviourally - which is what this directory is.

A fixture named `refuse_compiled_*` is the other kind: one the reference does NOT
abort on but COMPILES, which the user decided the port refuses all the same - an
extern holding a `c_void` in a tuple or an array, never read, refused at its
declaration where the reference stops only once it is read (the return of B1).
Its capture is the reference's status 0 and its C's md5, and the gate pins that
the reference still compiles it - a reference that stops on it or refuses it
moves it back to the kind above or out of this directory - and that the port
refuses it in its `.expected` line, writing no C.

The kind holds a second family since B4: an inclusive `for` whose end is a
compile-time constant equal to its counter type's maximum - a constant by name
or path, a constant expression, a cast of one, a literal its cast wraps (#415).
The reference refuses only the literal written in the `for` (#380) and builds
the rest, a loop that never ends; the port refuses every end that folds to the
maximum, in #380's line with the folded value.
