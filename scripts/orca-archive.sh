#!/usr/bin/env bash
# Worktree teardown for lantern-wei (wired from the gitignored orca.yaml).
#
# Removes worktree-local build outputs while preserving the shared opam switch
# and the shared Dune cache. It does not delete .notes/ or tracked source.

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

removed=()

remove_dir_if_real() {
    local dir="$1"
    if [ -d "$dir" ] && [ ! -L "$dir" ]; then
        rm -rf "$dir"
        removed+=("$dir")
    fi
}

remove_dir_if_real "_build"
remove_dir_if_real "overlays/wei_camavel/_build"
remove_dir_if_real "overlays/wei_camavel/_opam"

if [ "${#removed[@]}" -gt 0 ]; then
    echo "orca-archive: cleaned ${removed[*]} (preserved the shared opam switch and Dune cache)"
else
    echo "orca-archive: workspace already clean (preserved the shared opam switch and Dune cache)"
fi
