# suite_answer.sh - a compiler's answer on one fixture of tests/suite, sourced
# by the capture tool's set `suite` (the reference) and by `tools/suite_gate.py`
# (the port), each with `ref` (the compiler), `cee`, F (the fixture), B (its
# name) and T (a scratch directory) set. The answer: `exit N`, the md5 line of
# the C (or of the dump, for an emit_ fixture), then by the fixture's form -
#   refuse_  the first `error:` line
#   lint_    each `warning:` line
#   expect_  `has TEXT` / `lacks TEXT` for each `// expect:` / `// absent:`
#   emit_    the same, over the `--emit-*` dump the fixture names
#   c_       `werror 1` when cc -ansi -pedantic -Wall -Werror takes the C
# The fixture's `// flags:` and `// profile:` are passed on.
fl=`python3 tools/suite_expect.py meta $F flags`
pr=`python3 tools/suite_expect.py meta $F profile`
[ -n "$pr" ] && fl="$fl --profile $pr"
case $B in
emit_*)
  em=`python3 tools/suite_expect.py meta $F emit`
  ref --emit-$em $fl $F > $T/o.c 2> $T/e; echo "exit $?"; cee $T/o.c
  python3 tools/suite_expect.py facts $F $T/o.c ;;
*)
  ref --target c $fl --c-out $T/o.c $F > /dev/null 2> $T/e; echo "exit $?"; cee $T/o.c
  case $B in
  refuse_*) grep -m1 ': error: ' $T/e || true ;;
  lint_*) grep ': warning: ' $T/e || true ;;
  expect_*) if [ -s $T/o.c ]; then python3 tools/suite_expect.py facts $F $T/o.c; fi ;;
  c_*) if [ -s $T/o.c ] && cc -ansi -pedantic -Wall -Werror -c -o /dev/null $T/o.c 2> /dev/null; then echo "werror 1"; else echo "werror 0"; fi ;;
  esac ;;
esac
