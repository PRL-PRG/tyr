#!/bin/sh
# tyr --recursive on recmain, which imports recdepb, which imports recdepa:
# the three are local packages (--source ...=local::), nothing is installed
# nor downloaded. Prints tyr's output on recmain, the files of the cache, and
# what a second run finds cached. Usage: recursive.sh TYR PACKAGES_DIR
set -e
tyr=$1; dir=$(cd "$2" && pwd)
cache=$(mktemp -d)
trap 'rm -rf "$cache"' EXIT
run() {
  "$tyr" --recursive --cache "$cache" --jobs 2 \
    --source recdepa=local::"$dir"/recdepa --source recdepb=local::"$dir"/recdepb \
    "$dir"/recmain
}
# The paths of the cache (random) and of the packages: CACHE and PACKAGES.
run 2> "$cache/first.err" | sed "s|$cache|CACHE|g; s|$dir|PACKAGES|g"
echo "===== cache ====="
(cd "$cache/packages" && find . -type f | sort | while read -r f; do echo "--- $f"; grep -v -e '-SHA:' "$f"; done)
echo "===== second run ====="
run 2>&1 >/dev/null | grep "dependencies,"
