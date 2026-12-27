#!/usr/bin/env bash
# Rehearse a logical upgrade using two fresh containers and their anonymous volumes.
set -euo pipefail

cd "$(dirname "$0")/.."
work=$(mktemp -d)
source_db=
target_db=

cleanup() {
  local status=$? container
  trap - EXIT
  for container in "$target_db" "$source_db"; do
    if [[ -n "$container" ]]; then
      if (( status != 0 )); then docker logs "$container" >&2 || true; fi
      docker rm -fv "$container" >/dev/null || status=1
    fi
  done
  rm -rf "$work"
  exit "$status"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

start_database() {
  docker run --detach -e POSTGRES_PASSWORD=overlay-fixture -e POSTGRES_DB=wei "$1"
}

sql() {
  local container=$1
  shift
  docker exec -i "$container" psql -X -v ON_ERROR_STOP=1 -U postgres -d wei "$@"
}

check_database() {
  local container=$1 expected=$2 attempt actual
  for ((attempt=0; attempt<60; attempt++)); do
    if docker exec "$container" pg_isready -h 127.0.0.1 -U postgres -d wei >/dev/null 2>&1; then
      actual=$(sql "$container" -Atc "SELECT current_setting('server_version_num')::integer / 10000")
      echo "PostgreSQL $actual, expected $expected"
      test "$actual" = "$expected"
      return
    fi
    [[ $(docker inspect -f '{{.State.Running}}' "$container") == true ]] || return 1
    sleep 1
  done
  return 1
}

source_db=$(start_database postgres:16)
target_db=$(start_database postgres:19)
check_database "$source_db" 16
check_database "$target_db" 19

address=$(printf '0x%040x' 999)
before_hash=$(printf '0x%064x' 100)
after_hash=$(printf '0x%064x' 101)
before_block=4294967296
after_block=4294967297
read_cursor="SELECT concat_ws(':', event_name, contract_address, block_number, block_hash) FROM wei_indexer_cursors"
expected_before="fixture:$address:$before_block:$before_hash"
expected_after="fixture:$address:$after_block:$after_hash"

check_cursor() {
  local actual
  actual=$(sql "$1" -Atc "$read_cursor")
  if [[ "$actual" != "$2" ]]; then
    printf 'Expected cursor %s, got %s\n' "$2" "$actual" >&2
    return 1
  fi
}

sql "$source_db" < overlays/wei_camavel/migrations/0001_create_wei_indexer_cursors.sql
sql "$source_db" -qc "INSERT INTO wei_indexer_cursors VALUES ('fixture', '$address', $before_block, '$before_hash')"
check_cursor "$source_db" "$expected_before"
docker exec "$source_db" pg_dump -U postgres -d wei --format=custom > "$work/cursor.dump"

restore() {
  docker exec -i "$target_db" pg_restore -U postgres -d wei --single-transaction --exit-on-error < "$work/cursor.dump"
}

restore
check_cursor "$target_db" "$expected_before"
if restore > "$work/conflict.log" 2>&1; then
  echo 'Expected the second restore to fail on the existing cursor table' >&2
  exit 1
fi
grep -F 'relation "wei_indexer_cursors" already exists' "$work/conflict.log"
check_cursor "$target_db" "$expected_before"

sql "$target_db" -qc "INSERT INTO wei_indexer_cursors VALUES ('fixture', '$address', $after_block, '$after_hash')
  ON CONFLICT (event_name, contract_address) DO UPDATE SET block_number = excluded.block_number, block_hash = excluded.block_hash"
check_cursor "$target_db" "$expected_after"
check_cursor "$source_db" "$expected_before"
echo 'PostgreSQL 16 to 19 cursor restore and subsequent update passed.'
