#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname "$0")/../../../.." && pwd)
cd "$root"
dune exec wei-bindgen -- typescript \
  packages/wei_ppx/test/abi/erc20.json \
  --name erc20 \
  --address 1:0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48 \
  --out packages/wei_ppx/test/typescript/generated/erc20.ts \
  --check
cd packages/wei_ppx/test/typescript
./node_modules/.bin/tsc --noEmit
