#!/bin/sh
# std_answer.sh BIN FIXTURE - a tests/std fixture's answer: BIN builds the
# fixture against the library (`--lib std=lib/std`, `--target host`), then the
# command on its `// run:` line runs, `$P` the binary built and `$T` the
# answer's own directory. The answer is the build's status and each line it
# wrote to stderr, then the run's status and each line of its stdout and its
# stderr, `out (no newline at the end)` / `err (...)` after a stream whose
# last line has none; the repository's root is written `R` and `$T` is
# written `T`. Run from the repository's root. What an earlier fixture left
# is removed first.
B=$1; F=$2; T=_build/std-answer; P=`pwd`/_build/std-answer/p; R=`pwd`
mkdir -p _build/std-answer || exit 2
rm -rf _build/std-answer/o _build/std-answer/e _build/std-answer/b _build/std-answer/o.c _build/std-answer/p _build/std-answer/f _build/std-answer/x _build/std-answer/d
"$B" --target host --lib std=lib/std --link runtime/sys_host.c --c-out "$T/o.c" -o "$T/p" "$F" > /dev/null 2> "$T/b"
echo "build exit $?"
sed "s|$R|R|g; s|$T|T|g; s/^/build /" "$T/b"
test -x "$T/p" || exit 0
c=`sed -n 's|^// run:||p' "$F" | head -1`
( eval "$c" ) > "$T/o" 2> "$T/e"; echo "exit $?"
for s in out err; do
  f=$T/o; test $s = err && f=$T/e
  sed "s|$R|R|g; s|$T|T|g; s/^/$s /" "$f"
  if [ -s "$f" ] && [ "`tail -c 1 "$f" | od -An -tx1 | tr -d ' '`" != 0a ]; then echo; echo "$s (no newline at the end)"; fi
done
