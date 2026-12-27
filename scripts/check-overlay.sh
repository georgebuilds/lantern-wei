#!/usr/bin/env bash
# Builds and tests the Camavel overlay against a built Camavel checkout.
#
# Camavel is not in opam yet, so the overlay cannot resolve it from the switch.
# Set CAMAVEL_ROOT to a Camavel checkout whose `dune build @install` has
# completed. The script does not modify the opam switch.
set -euo pipefail

cd "$(dirname "$0")/.."

: "${CAMAVEL_ROOT:?set CAMAVEL_ROOT to a built Camavel checkout}"
if [[ ! -d $CAMAVEL_ROOT/_build/install/default/lib/camavel ]]; then
  echo "error: $CAMAVEL_ROOT/_build/install/default/lib/camavel is missing" >&2
  echo "run 'dune build @install' in $CAMAVEL_ROOT first" >&2
  exit 2
fi

export OCAMLPATH="$PWD/_build/install/default/lib:$CAMAVEL_ROOT/_build/install/default/lib"
dune build --root overlays/wei_camavel @all @install
dune runtest --root overlays/wei_camavel --force
