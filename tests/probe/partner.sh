#!/bin/sh
# probe-control's partner for tools/probe.sh: a stand-in for the second compiler
# that gives each class of the instrument on its own control input - the port's
# own answer (EXILC_BIN) where the class is agreement, a fixed departure from it
# where it is not. The classes once came from how the reference differed from
# the port; the reference left the tree, and the instrument's control stays.
for a; do f=$a; done
case `basename "$f" .exl` in
  arm_returns)
    echo "$f:1:1: error: the partner refuses it" >&2; exit 1;;
  const_ptr_field_prints_address)
    echo "internal compiler error: the partner aborts" >&2; exit 2;;
esac
"$EXILC_BIN" "$@"; rc=$?
if [ $rc -eq 0 ] && [ "`basename "$f" .exl`" = exits ]; then
  out=; prev=
  for a; do [ "$prev" = --c-out ] && out=$a; prev=$a; done
  [ -n "$out" ] && echo "/* the partner's own line */" >> "$out"
fi
exit $rc
