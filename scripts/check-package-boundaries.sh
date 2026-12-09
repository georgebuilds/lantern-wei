#!/usr/bin/env bash
# Fails when a package requires a library that its boundary forbids.
# Run `dune build @install` first: this script reads the installed META files.
set -euo pipefail

cd "$(dirname "$0")/.."
status=0

check() {
  local package=$1 forbidden=$2
  local meta="_build/install/default/lib/$package/META"
  if [[ ! -f $meta ]]; then
    echo "error: $meta is missing; run 'dune build @install' first" >&2
    exit 2
  fi
  local library
  # grep exits with status 1 when a package does not require anything.
  while read -r library; do
    if [[ $library =~ ^($forbidden)([._-].*)?$ ]]; then
      echo "error: $package must not depend on $library" >&2
      status=1
    fi
  done < <({ grep -E '^ *(requires|ppx_runtime_deps)' "$meta" || true; } |
    sed -E 's/^[^"]*"([^"]*)".*$/\1/' | tr -s ' ,' '\n' | sed '/^$/d')
}

# `wei.keystore` is a sublibrary of the `wei` package and requires `wei`; Dune
# rejects a genuine library cycle, so the parent name is not forbidden here.
check wei 'unix|threads|eio|lwt|async|cohttp|httpun|tls|caqti|camavel'
check wei_eio 'lwt|async|camavel'
check wei_ppx 'unix|threads|eio|lwt|async|cohttp|httpun|tls|caqti|camavel'

if ((status == 0)); then
  echo "package boundaries hold"
fi
exit "$status"
