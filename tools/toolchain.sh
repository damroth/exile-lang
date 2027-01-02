#!/bin/sh
# toolchain.sh AMIGA_GCC_DIR PREFIX - the m68k-amigaos cross toolchain, built into
# PREFIX from the sources tools/toolchain-pins names. `make toolchain` and the CI
# image both build it by this.
#
# It asks amiga-gcc's Makefile for what its own `make min` names, without gprof,
# ixemul, zlib and libpng, which nothing of ours links. The last two stand in the
# way of the rest: into an empty PREFIX that Makefile builds them before the C
# headers they include are there. So they are named as built (`-o`).
here=`dirname "$0"`
[ -n "$1" ] && [ -n "$2" ] || { echo "toolchain: usage: toolchain.sh AMIGA_GCC_DIR PREFIX"; exit 1; }
sh "$here/toolchain_sources.sh" "$1" || exit 1
dir=`cd "$1" && pwd` && mkdir -p "$2" && prefix=`cd "$2" && pwd` || exit 1
lib=$prefix/m68k-amigaos/lib
# Its rule for lha, which unpacks the NDK, clones a branch by name into a directory
# of its own: the branch is one that stands at the pin.
git -C "$dir/projects/lha" branch -q -f pinned || exit 1
for t in binutils gcc libnix libgcc libnix4.library; do
  ${MAKE:-make} -C "$dir" $t PREFIX="$prefix" lha_URL="$dir/projects/lha" lha_BRANCH=pinned \
    -o "$lib/libz.a" -o "$lib/libpng.a" || { echo "toolchain: FAILED at $t"; exit 1; }
done
"$prefix/bin/m68k-amigaos-gcc" --version | sed -n 1p
