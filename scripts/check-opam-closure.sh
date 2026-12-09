#!/usr/bin/env bash
# Fails when the installed dependency closure contains a package that the pure
# `wei` boundary forbids. Run inside a clean switch after installing `wei`.
set -euo pipefail

forbidden='^(eio|eio[-_.].*|lwt|lwt[-_.].*|async|async[-_.].*|camavel|camavel[-_.].*|cohttp|cohttp[-_.].*|tls|tls[-_.].*|caqti|caqti[-_.].*)$'

installed=$(opam list --installed --short)
if printf '%s\n' "$installed" | grep -Eq "$forbidden"; then
  echo "error: the wei dependency closure contains a forbidden package:" >&2
  printf '%s\n' "$installed" | grep -E "$forbidden" >&2
  exit 1
fi

echo "wei dependency closure is clean"
