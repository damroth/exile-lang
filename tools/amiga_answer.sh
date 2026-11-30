#!/bin/sh
# amiga_answer.sh BIN FIXTURE OUT - BIN's answer to `--target amiga` on an
# example, the form capture.py's `amiga` set writes the reference's in: the
# status, the md5 of the C (`c none` where it wrote none), each line it says on
# stdout (`says`) and on stderr (`err`), OUT written `O` and the scratch
# directory `T`. The m68k binary stays at OUT for the caller to run; it is the
# toolchain's, and no answer holds it.
B=$1; F=$2; O=$3
T=`mktemp -d` || exit 2
d=`dirname "$F"`; b=`basename "$F" .exl`
stub=; [ -f "$d/${b}_stub.c" ] && stub="--link $d/${b}_stub.c"
"$B" --target amiga --c-out "$T/o.c" --link runtime/sys_amiga.c $stub -o "$O" "$F" > "$T/msg" 2> "$T/err"; echo "exit $?"
if [ -s "$T/o.c" ]; then echo "c `md5sum < "$T/o.c" | cut -c1-32`"; else echo "c none"; fi
sed "s|$O|O|g; s|$T|T|g; s/^/says /" "$T/msg"; sed "s|$O|O|g; s|$T|T|g; s/^/err /" "$T/err"
rm -f "$T/o.c" "$T/msg" "$T/err"; rmdir "$T"
