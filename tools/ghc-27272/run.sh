#!/usr/bin/env bash
# run.sh [RUNS]: build the reproducer of GHC issue #27272 with the ghc on
# PATH, as that GHC ships, and run it RUNS times (default 20) in each mode.
# A runtime with the bug hangs in most runs; one without finishes them all.
# This is the check to make before deleting cbits/unpack_cstring.cmm.
set -eu
runs=${1:-20}
here=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp "$here/Main.hs" "$here/gen.py" "$work/"
cd "$work"
python3 gen.py 500 40
ghc -v0 -O1 -threaded -rtsopts "-with-rtsopts=-N" -package-env - Main.hs -o repro
bad=0
for mode in own shared; do
    hung=0
    for _ in $(seq "$runs"); do
        ./repro "$mode" >/dev/null 2>&1 || hung=$((hung + 1))
    done
    echo "$(ghc --numeric-version) $mode: $hung of $runs runs hung"
    bad=$((bad + hung))
done
[ "$bad" -eq 0 ]
