#!/bin/sh
# toolchain_sources.sh AMIGA_GCC_DIR [PINS] - each project of tools/toolchain-pins
# present under AMIGA_GCC_DIR/projects at its pinned commit: cloned there when it
# is missing, refused when it stands at another commit. tools/toolchain.sh runs it
# before AMIGA_GCC_DIR's Makefile, which clones the head of a branch for whatever is
# not there.
dir=$1
pins=${2:-`dirname "$0"`/toolchain-pins}
[ -n "$dir" ] && [ -f "$dir/Makefile" ] || { echo "toolchain-sources: no amiga-gcc Makefile under '$dir'"; exit 1; }
[ -s "$pins" ] || { echo "toolchain-sources: MISSING/EMPTY $pins"; exit 1; }
mkdir -p "$dir/projects" || exit 1
n=0
grep -v '^[[:space:]]*#' "$pins" | grep -v '^[[:space:]]*$' > "$dir/projects/.pins.$$"
while read -r name branch since commit url; do
  [ -n "$url" ] || { echo "toolchain-sources: a line of $pins is not 'project branch since commit url': $name"; rm -f "$dir/projects/.pins.$$"; exit 1; }
  p="$dir/projects/$name"
  if [ ! -d "$p/.git" ]; then
    [ ! -e "$p" ] || { echo "toolchain-sources: $p exists and is no git clone - remove it"; rm -f "$dir/projects/.pins.$$"; exit 1; }
    echo "toolchain-sources: $name at $commit"
    git clone -q -b "$branch" --shallow-since="$since" "$url" "$p" \
      || { echo "toolchain-sources: cannot clone $name from $url"; rm -rf "$p" "$dir/projects/.pins.$$"; exit 1; }
    # A server may cut a dated clone short of the commit: then the whole history.
    if ! git -C "$p" cat-file -e "$commit^{commit}" 2>/dev/null; then
      rm -rf "$p"
      git clone -q -b "$branch" "$url" "$p" \
        || { echo "toolchain-sources: cannot clone the history of $name from $url"; rm -rf "$p" "$dir/projects/.pins.$$"; exit 1; }
    fi
    git -C "$p" -c advice.detachedHead=false checkout -q "$commit" \
      || { echo "toolchain-sources: $name has no commit $commit on $branch"; rm -rf "$p" "$dir/projects/.pins.$$"; exit 1; }
  fi
  at=`git -C "$p" rev-parse HEAD 2>/dev/null`
  [ "$at" = "$commit" ] || { echo "toolchain-sources: $name stands at $at, pinned at $commit - remove $p or move the pin"; rm -f "$dir/projects/.pins.$$"; exit 1; }
  n=$((n + 1))
done < "$dir/projects/.pins.$$"
rm -f "$dir/projects/.pins.$$"
[ $n -ge 1 ] || { echo "toolchain-sources: $pins names no project"; exit 1; }
echo "toolchain-sources: $n projects at their pinned commits"
