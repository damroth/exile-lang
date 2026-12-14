#!/bin/sh
# libroot_answer.sh BIN FIXTURE - BIN's answer to the command line a
# tests/libroot fixture names on its `// args:` line, `$F` the fixture itself,
# `$R` the fixtures' roots (tests/libroot/roots) and `$T` the answer's own
# directory: the status, then each line of stdout and of stderr, that
# directory written `T` - as tools/cli_answer.sh answers - and, when the
# command built `$T/p`, the binary's run: `run exit <status>`, then each line
# it printed. Run from the repository's root: a root's path is the working
# directory's. What an earlier fixture left is removed first.
B=$1; F=$2; R=tests/libroot/roots; T=_build/libroot-answer
mkdir -p _build/libroot-answer || exit 2
rm -f _build/libroot-answer/o _build/libroot-answer/e _build/libroot-answer/r _build/libroot-answer/o.c _build/libroot-answer/p
a=`sed -n 's|^// args:||p' "$F" | head -1`
eval "set -- $a"
"$B" "$@" > "$T/o" 2> "$T/e"; echo "exit $?"
sed "s|$T|T|g; s/^/out /" "$T/o"; sed "s|$T|T|g; s/^/err /" "$T/e"
if [ -x "$T/p" ]; then "$T/p" > "$T/r" 2>&1; echo "run exit $?"; sed 's/^/run /' "$T/r"; fi
