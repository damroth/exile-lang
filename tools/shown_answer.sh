#!/bin/sh
# shown_answer.sh BIN FIXTURE DIR - a compiler's answer on one fixture of tests/shown,
# asked by the capture tool's set `shown` and by the gate selfhost-shown, in an empty
# directory of its own:
#   exit N, and the C of the hosted build; `runs` and what it prints, built as clean C89
#   at -O2; whether the same C prints the same where a `long` has 32 bits, as the Amiga's;
#   freestanding exit N, and that build's C; whether it prints the same - or, where it is
#   refused, the first line it is refused with.
# A build that asks libc for a symbol, or that cc refuses, says so in a line of its own.
bin=$1; f=$2; t=$3
clean='-ansi -pedantic -Wall -Wno-unused-variable -Wno-unused-but-set-variable -Wno-unused-function -Werror'
c_line() { echo "c `md5sum < "$1" | cut -c1-32`"; }
says() { echo "$1: `grep -m1 error "$2"`"; }
same() { if cmp -s "$t/out" "$2"; then echo "$1: the same"; else echo "$1:"; cat "$2"; fi; }
goes() { timeout 60 "$1" > "$2" 2>&1; rc=$?; [ $rc = 0 ] || echo "exit $rc" >> "$2"; }

"$bin" --target c --c-out "$t/o.c" "$f" > /dev/null 2> "$t/err"; echo "exit $?"
[ -s "$t/o.c" ] || { head -1 "$t/err"; exit 0; }
c_line "$t/o.c"
cc -O2 $clean -I src -o "$t/o" "$t/o.c" runtime/sys_host.c 2> "$t/cc" || { says 'not clean C89' "$t/cc"; exit 0; }
goes "$t/o" "$t/out"; echo runs; cat "$t/out"

narrow='s/\<long\>/int/g; s/%ld/%d/g; s/%lu/%u/g'
sed "$narrow" "$t/o.c" > "$t/n.c"; sed "$narrow" runtime/sys_host.c > "$t/n_host.c"
if grep -q '\<long\>' "$t/n.c" "$t/n_host.c" || ! grep -q '\<int\>' "$t/n.c"; then echo 'with a 32-bit long: it is not one'
elif cc -O2 -w -I src -o "$t/n" "$t/n.c" "$t/n_host.c" 2> "$t/cc"; then goes "$t/n" "$t/n.out"; same 'with a 32-bit long' "$t/n.out"
else says 'with a 32-bit long: cc fails' "$t/cc"; fi

"$bin" --target c --freestanding --c-out "$t/f.c" "$f" > /dev/null 2> "$t/err"; echo "freestanding exit $?"
[ -s "$t/f.c" ] || { head -1 "$t/err"; exit 0; }
c_line "$t/f.c"
cc $clean -ffreestanding -fno-stack-protector -fno-pic -I runtime -c -o "$t/f.o" "$t/f.c" 2> "$t/cc" || { says 'freestanding: not clean C89' "$t/cc"; exit 0; }
leak=`nm -u "$t/f.o" | awk '{print $NF}' | grep -vE '^(__ex_|sys_)' | paste -sd' '`
[ -z "$leak" ] || echo "freestanding: asks libc for $leak"
cc -I runtime -o "$t/f" "$t/f.c" runtime/freestanding.c runtime/sys_host.c 2> "$t/cc" || { says 'freestanding: does not link' "$t/cc"; exit 0; }
goes "$t/f" "$t/f.out"; same freestanding "$t/f.out"
