#!/usr/bin/env bash
# Run inside an opam switch with the build dependencies and ocamlfind installed.
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
prefix=$(mktemp -d)
trap 'rm -rf "$prefix"' EXIT

cd "$root"
dune build @install
dune install --prefix "$prefix"
export OCAMLPATH="$prefix/lib"
cd "$prefix"
cp "$root"/packages/wei_eio/test/compat/*.ml .
cp "$root"/packages/wei_eio/test/test_provider.ml .

ocamlfind ocamlc -package wei_eio -w +8 -warn-error +8 -c legacy_consumer.ml
echo "Installed legacy exhaustive request match compiled with warning 8 fatal"
if ocamlfind ocamlc -package wei_eio -c pin_at_legacy.ml > rejection.log 2>&1; then
  echo "request_at unexpectedly accepted a hash pin" >&2
  exit 1
fi
if ! grep -Fq 'Rpc.State_block.t' rejection.log ||
   ! grep -Fq 'Block.tag' rejection.log; then
  cat rejection.log >&2
  exit 1
fi
echo "Installed request_at rejected a hash selector with the expected type error"
ocamlfind ocamlopt -package digestif.c,wei_eio,eio.mock,alcotest -linkpkg -open Wei \
  -o test_provider test_provider.ml
./test_provider
ocamlfind ocamlopt -package digestif.c,wei_eio -linkpkg -o replay_geth replay_geth.ml
./replay_geth "$root/packages/wei_eio/test/fixtures/geth/pinned-state.tsv"
"$prefix/bin/wei-bindgen" ocaml "$root/packages/wei_eio/test/contracts/test_token.json" \
  --name test_token --out-dir .
ocamlfind ocamlc -package wei -c test_token.mli test_token.ml
echo "Installed legacy and pinned RPC compatibility checks passed"
