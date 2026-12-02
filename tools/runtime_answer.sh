#!/bin/sh
# runtime_answer.sh BIN CASE - BIN's answer to one of #447's cases: where the
# driver takes the runtime file that defines the seam a program calls. Run from
# the repository's root (its `runtime/` is the working directory's). The answer:
# the status, each line the driver says on stdout (`out`), its own lines on
# stderr (`err` - the C compiler's and the linker's words are not the driver's
# and are left out), then the binary's run (`runs`, each line `run`); the
# scratch directory written `T`. An `amiga_` case builds with `--target amiga`
# (the cross toolchain as `EXILE_TOOLCHAIN` names it) and runs under vamos.
B=$1; C=$2
case "$B" in /*) ;; *) B=`pwd`/$B ;; esac
T=`mktemp -d` || exit 2
mkdir "$T/empty" "$T/work" "$T/bin" "$T/bin/runtime"
S=tests/runtime
case "$C" in
seam_runs_without_a_link)
  "$B" --target host --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
seam_with_its_runtime_linked)
  "$B" --target host --link runtime/sys_host.c --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
runtime_named_by_a_link)
  "$B" --target host --link $S/dummy/sys_host.c --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
runtime_from_the_variable_first)
  EXILE_RUNTIME=`pwd`/$S/dummy "$B" --target host --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
runtime_variable_without_the_file)
  EXILE_RUNTIME="$T/empty" "$B" --target host --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
no_seam_looks_for_no_runtime)
  EXILE_RUNTIME="$T/empty" "$B" --target host --c-out "$T/o.c" -o "$T/p" $S/noseam.exl ;;
runtime_beside_the_binary)
  cp "$B" "$T/bin/exilc"; cp $S/dummy/sys_host.c "$T/bin/runtime/sys_host.c"; cp $S/seam.exl "$T/work/seam.exl"
  (cd "$T/work" && "$T/bin/exilc" --target host --c-out "$T/o.c" -o "$T/p" seam.exl) ;;
runtime_in_the_working_directory_before_the_binarys)
  cp "$B" "$T/bin/exilc"; cp $S/dummy/sys_host.c "$T/bin/runtime/sys_host.c"
  "$T/bin/exilc" --target host --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
runtime_nowhere_through_the_path)
  cp "$B" "$T/bin/exilc"; cp $S/seam.exl "$T/work/seam.exl"
  (cd "$T/work" && PATH="$T/bin:$PATH" exilc --target host --c-out "$T/o.c" -o "$T/p" seam.exl) ;;
counting_stub_with_no_runtime)
  "$B" --target host --no-runtime --link $S/counted_stub.c --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
counting_stub_beside_the_runtime)
  "$B" --target host --link $S/counted_stub.c --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
amiga_seam_runs_without_a_link)
  "$B" --target amiga --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
amiga_seam_with_its_runtime_linked)
  "$B" --target amiga --link runtime/sys_amiga.c --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
amiga_runtime_variable_without_the_file)
  EXILE_RUNTIME="$T/empty" "$B" --target amiga --c-out "$T/o.c" -o "$T/p" $S/seam.exl ;;
amiga_no_seam_looks_for_no_runtime)
  EXILE_RUNTIME="$T/empty" "$B" --target amiga --c-out "$T/o.c" -o "$T/p" $S/noseam.exl ;;
*) echo "runtime_answer.sh: no case $C" >&2; exit 2 ;;
esac > "$T/o" 2> "$T/e"
echo "exit $?"
sed "s|$T|T|g; s/^/out /" "$T/o"
grep -E '^(runtime file not found at: |set EXILE_RUNTIME |command failed: |exilc: )' "$T/e" | sed "s|$T|T|g; s/^/err /"
if [ -s "$T/p" ]; then
  echo runs
  case "$C" in amiga_*) vamos "$T/p" 2>/dev/null ;; *) "$T/p" 2>&1 ;; esac | sed 's/^/run /'
fi
rm -f "$T/o" "$T/e" "$T/p" "$T/o.c" "$T/work/seam.exl" "$T/bin/exilc" "$T/bin/runtime/sys_host.c"
rmdir "$T/empty" "$T/work" "$T/bin/runtime" "$T/bin" "$T" 2>/dev/null
exit 0
