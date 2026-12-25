#!/usr/bin/env bash
set -euo pipefail

(( $# )) || exit 0
config=.spec/python/pyproject.toml
status=0

ruff check --config "$config" -- "$@" || status=1
ruff format --check --config "$config" -- "$@" || status=1

# Separate applications often share module names such as server.py.
for file in "$@"; do
  mypy --config-file "$config" -- "$file" || status=1
done

exit "$status"
