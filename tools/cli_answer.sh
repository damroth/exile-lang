#!/bin/sh
# cli_answer.sh BIN FIXTURE - BIN's answer to the command line a tests/cli
# fixture names on its `// args:` line, `$F` the fixture itself and `$T` a
# scratch directory: the status, then each line of stdout and of stderr, the
# scratch directory written `T` - the form capture.py's `cli` set writes the
# reference's in. A fixture that writes files writes `$T/o.c` and `$T/p`.
B=$1; F=$2
T=`mktemp -d` || exit 2
a=`sed -n 's|^// args:||p' "$F" | head -1`
eval "set -- $a"
"$B" "$@" > "$T/o" 2> "$T/e"; echo "exit $?"
sed "s|$T|T|g; s/^/out /" "$T/o"; sed "s|$T|T|g; s/^/err /" "$T/e"
rm -f "$T/o" "$T/e" "$T/o.c" "$T/p"; rmdir "$T"
