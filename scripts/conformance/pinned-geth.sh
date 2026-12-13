#!/usr/bin/env bash
# Regenerate the optional retained-orphan RPC transcript with Go 1.25.5.
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
commit=d8087aba2b926c19ef230de0717b6ddae061b7da
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
go mod init pinned-state-bootstrap >&2
geth_dir=$(go mod download -json "github.com/ethereum/go-ethereum@$commit" | jq -er .Dir)
cd "$geth_dir"
go run -mod=readonly "$root/scripts/conformance/pinned-geth.go"
