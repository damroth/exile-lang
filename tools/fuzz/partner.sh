#!/bin/sh
# partner.sh - the commit the fuzzer compares the port with: the nearest tag
# before HEAD when it is last-ocaml or a release after it, else last-ocaml - the
# last commit that held the reference, whose port its own seed ladder builds.
# Nothing when there is no last-ocaml yet: the caller names one (FUZZ_REF=).
git rev-parse -q --verify 'last-ocaml^{commit}' >/dev/null 2>&1 || exit 0
t=`git describe --tags --abbrev=0 HEAD^ 2>/dev/null`
if [ -n "$t" ] && git merge-base --is-ancestor last-ocaml "$t" 2>/dev/null; then
  echo "$t"
else
  echo last-ocaml
fi
